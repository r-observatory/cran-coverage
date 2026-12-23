# What changed in the coverage of R's own packages between two releases of R, and which files and
# functions are behind it. For a look before a release's shard is published:
#   Rscript scripts/compare_base_r.R <older.db> <newer.db>
# Each database is a base-R run's cran-coverage.db, or its shard on the internal release. Run it from
# the repository root. It prints Markdown.

#' Compare R's own coverage in two releases, as Markdown lines.
#'
#' First a table of the 14 packages: how each ended, its lines, and the shares of them that R's tests
#' and R's examples ran. Then a section for each package whose share moved by `points` or more, that
#' only one release has a share for, or that didn't end ok. It lists up to 15 files and 15 functions
#' with the largest effect on the share by R's tests, says how much the others had, and lists the
#' files that only one release has. The databases hold files and functions for R code and R's tests,
#' not for compiled code or examples.
#'
#' The effect of a file or a function, in points of the package's share, is its change in lines run
#' less the older share of its change in lines, over the package's lines in the newer release. So
#' code that no test runs lowers the share, and the effects of all files and of compiled code add up
#' to the change. The package's lines are the database's, R code and compiled code. Those include lone
#' braces of compiled code, which the share leaves out: 0 to 2.1% of a package's lines in R 4.6.2. An
#' effect is too small by as much. Compiled code gets what the files leave of the change, so also that.
#'
#' A change is taken from the stored shares and rounded once, to the one decimal it is printed with,
#' and that figure decides. So a change that reads as 2.0 is one of 2 points.
#'
#' @param older_db,newer_db Databases that base_r_shard_version() accepts.
base_r_compare <- function(older_db, newer_db, points = 2) {
  most <- 15L
  sides <- lapply(list(older_db, newer_db), .base_r_side)
  release <- vapply(sides, function(x) paste("R", x$version), character(1))
  if (numeric_version(sides[[1]]$version) >= sides[[2]]$version) {
    stop(release[1], " is not older than ", release[2], ": give the older release first", call. = FALSE)
  }
  old <- sides[[1]]$summary
  new <- sides[[2]]$summary
  moved <- function(column) round(new[[column]] - old[[column]], 1)
  tests <- moved("line_pct")
  examples <- moved("coverage_examples_pct")
  ended_ok <- old$covr_status %in% "ok" & new$covr_status %in% "ok"
  one_sided <- function(column) is.na(old[[column]]) != is.na(new[[column]])
  listed <- which(abs(tests) >= points | abs(examples) >= points | one_sided("line_pct") |
                    one_sided("coverage_examples_pct") | !ended_ok)

  package_section <- function(i) {
    package <- old$package[i]
    rows <- list(old[i, ], new[i, ])
    share <- function(what, column, change) {
      figures <- c(old[[column]][i], new[[column]][i])
      if (all(is.na(figures))) return()
      said <- ifelse(is.na(figures), "no figure", .pct(figures))
      sprintf("- %s: %s, then %s%s.", what, said[1], said[2], if (anyNA(figures)) "" else sprintf(" (%s)", .signed(change[i], 1L)))
    }
    ends <- unlist(Map(function(row, r) if (!row$covr_status %in% "ok") {
      sprintf("- %s ended `%s`: %s.", r, row$covr_status, row$fail_reason)
    }, rows, release), use.names = FALSE)
    none <- vapply(rows, function(row) row$covr_status %in% "covr_error" || is.na(row$line_pct), logical(1))
    head <- c("", paste("##", package), "", share("Tests", "line_pct", tests), share("Examples", "coverage_examples_pct", examples), ends)
    if (any(none)) {
      return(c(head, sprintf("- %s %s no figures for %s, so its files and functions can't be compared.",
                             paste(release[none], collapse = " and "), if (all(none)) "have" else "has", package)))
    }
    has_compiled <- sum(old$compiled_lines_total[i], new$compiled_lines_total[i], na.rm = TRUE) > 0
    ran <- function(what, run, total) {
      sprintf("- %s: %s, then %s.", what, .run_of(old[[run]][i], old[[total]][i]), .run_of(new[[run]][i], new[[total]][i]))
    }
    effects <- function(what) .base_r_effects(sides, what, package, old$line_pct[i] / 100, .base_r_lines(new)[i])
    files <- effects("file")
    in_all <- new$line_pct[i] - old$line_pct[i]
    of_files <- sum(files$points)
    both <- !is.na(files$total_old) & !is.na(files$total_new)
    only <- function(r, there, run, total) {
      x <- files[there, ]
      .md_section(paste("Files that only", r, "has"), c("File", "Lines run", "Points"),
                  list(.code(x$file), .run_of(x[[run]], x[[total]]), .signed(x$points, 2L)))
    }
    c(head,
      ran("Lines of R code that R's tests run", "lines_covered", "lines_total"),
      if (has_compiled) ran("Lines of compiled code that they run", "compiled_lines_covered", "compiled_lines_total"),
      paste0(sprintf("- Points by R's tests: %s in all. R code, the files below: %s.", .signed(in_all, 2L), .signed(of_files, 2L)),
             if (has_compiled) sprintf(" Compiled code, which has no files here: %s.", .signed(in_all - of_files, 2L))),
      .largest_effects(files[both, ], "file", release, most),
      only(release[2], is.na(files$total_old), "run_new", "total_new"),
      only(release[1], is.na(files$total_new), "run_old", "total_old"),
      .largest_effects(effects("func"), "function", release, most))
  }

  covr <- lapply(sides, function(x) paste(unique(x$summary$covr_version), collapse = " and "))
  c(sprintf("# R's own coverage: %s and %s", release[1], release[2]), "",
    if (identical(covr[[1]], covr[[2]])) sprintf("covr %s measured both. Each change is from %s to %s, in points.", covr[[1]], release[1], release[2])
    else sprintf("covr %s measured %s and covr %s measured %s. A change can come from covr alone.", covr[[1]], release[1], covr[[2]], release[2]),
    "",
    .md_table(c("Package", paste("Status,", release), paste("Lines,", release), paste("Tests,", release), "Change",
                paste("Examples,", release), "Change"),
              list(old$package, old$covr_status, new$covr_status, .count(.base_r_lines(old)), .count(.base_r_lines(new)),
                   .pct(old$line_pct), .pct(new$line_pct), .signed(tests, 1L),
                   .pct(old$coverage_examples_pct), .pct(new$coverage_examples_pct), .signed(examples, 1L)),
              left = 3L),
    "",
    if (!length(listed)) sprintf("No package changed by %g points or more, and every one ended ok.", points)
    else c("Files and functions below are of R code, with the lines that R's tests run. The databases have none for compiled code or for R's examples.",
           "",
           sprintf(paste("Points are what a file or a function did to its package's share of lines run by R's tests, R code and compiled",
                         "code together: (change in lines run - share in %s x change in lines) / all lines in %s. The functions share out the",
                         "same points as the files. The databases count lone braces of compiled code, which the share leaves out. That makes",
                         "these points too small, by 2%% of themselves at most in R 4.6.2, and what is missing is in the figure for compiled code."),
                   release[1], release[2])),
    unlist(lapply(listed, package_section)))
}

#' One release's coverage: its version, and its rows with the packages in one order.
.base_r_side <- function(path) {
  version <- base_r_shard_version(path)
  con <- DBI::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con))
  rows <- function(table) DBI::dbGetQuery(con, paste("SELECT * FROM", table, "WHERE version = ?"), params = list(version))
  summary <- rows("coverage_summary")
  list(version = version, summary = summary[match(BASE_R_PACKAGES, summary$package), ],
       file = rows("coverage_file"), func = rows("coverage_function"))
}

#' The packages' lines, R code and compiled code: NA where covr has no figures.
.base_r_lines <- function(summary) summary$lines_total + ifelse(is.na(summary$compiled_lines_total), 0L, summary$compiled_lines_total)

#' One package's files, or its functions, in both releases side by side, NA where a release has none
#' of that name, with the change in lines run, `run`, in lines, `total`, and the effect of both on
#' the package's share, `points`. Those with the largest effect come first. `share` is the package's
#' in the older release, and `lines` are all its lines in the newer.
.base_r_effects <- function(sides, what, package, share, lines) {
  by <- if (what == "file") "file" else c("file", "label")
  one <- lapply(sides, function(x) {
    d <- x[[what]]
    d <- d[d$package == package, ]
    data.frame(d[by], run = d$lines_covered, total = d$lines_total, stringsAsFactors = FALSE)
  })
  d <- merge(one[[1]], one[[2]], by = by, all = TRUE, suffixes = c("_old", "_new"))
  or_0 <- function(x) ifelse(is.na(x), 0L, x)
  d$run <- or_0(d$run_new) - or_0(d$run_old)
  d$total <- or_0(d$total_new) - or_0(d$total_old)
  d$points <- 100 * (d$run - share * d$total) / lines
  d[do.call(order, c(list(-abs(d$points)), unname(d[rev(by)]))), ]
}

#' The section on the first `most` files or functions of `d`, from .base_r_effects(), and a line on
#' the other ones that changed.
.largest_effects <- function(d, noun, release, most) {
  d <- d[d$run != 0L | d$total != 0L, ]
  if (!nrow(d)) return(c("", sprintf("No %s changed.", noun)))
  top <- utils::head(d, most)
  rest <- utils::tail(d, -most)
  names <- if (noun == "file") list(File = .code(top$file)) else list(Function = .code(top$label), File = .code(top$file))
  c(.md_section(sprintf("%ss with the largest effect on the share", names(names)[1]), c(names(names), release, "Points"),
                c(unname(names), list(.run_of(top$run_old, top$total_old), .run_of(top$run_new, top$total_new), .signed(top$points, 2L))),
                left = length(names)),
    if (nrow(rest)) c("", sprintf("%d more %s%s changed, %s points together: %s lines, %s lines run.", nrow(rest), noun,
                                  if (nrow(rest) == 1L) "" else "s", .signed(sum(rest$points), 2L), .signed(sum(rest$total)),
                                  .signed(sum(rest$run)))))
}

.count  <- function(x) ifelse(is.na(x), "", trimws(formatC(x, format = "d", big.mark = ",")))
.pct    <- function(x) ifelse(is.na(x), "", sprintf("%.1f%%", x))
.signed <- function(x, digits = 0L) {
  x <- round(x, digits)
  sign <- ifelse(x > 0, "+", ifelse(x < 0, "-", ""))
  ifelse(is.na(x), "", paste0(sign, formatC(abs(x), format = "f", digits = digits, big.mark = ",")))
}
.run_of <- function(run, total) ifelse(is.na(total), "", paste(.count(run), "of", .count(total)))
#' A file's or a function's name as code. A bar would end its cell, as in `|.octmode`.
.code   <- function(x) paste0("`", gsub("|", "\\|", x, fixed = TRUE), "`", recycle0 = TRUE)

#' A Markdown table: its heads, its columns, and how many of them, from the first, are text.
.md_table <- function(heads, columns, left = 1L) {
  c(paste0("| ", paste(heads, collapse = " | "), " |"),
    paste0("|", strrep("---|", left), strrep("---:|", length(heads) - left)),
    paste0("| ", do.call(paste, c(columns, sep = " | ")), " |"))
}

#' A table under a heading, or nothing when it would have no rows.
.md_section <- function(title, heads, columns, left = 1L) {
  if (length(columns[[1]])) c("", paste("###", title), "", .md_table(heads, columns, left))
}

if (identical(sys.nframe(), 0L)) {
  for (s in c("config.R", "base_r.R")) source(file.path("scripts", s))
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 2L) stop("usage: Rscript scripts/compare_base_r.R <older.db> <newer.db>", call. = FALSE)
  writeLines(base_r_compare(args[1L], args[2L]))
}
