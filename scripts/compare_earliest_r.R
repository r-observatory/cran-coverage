# R 0.49 to 2.15.3, release by release, for a look before the rows are published:
#   Rscript scripts/compare_earliest_r.R <rows.db> [was=<shard.db>] [check=<check.db> published=<published.db> [needed]]
# <rows.db> is a run's earliest-r.db, or the shard on the internal release. <shard.db> is that shard as it was before, for
# what changes of the compiled code. <check.db> is the run's check-3.0.0.db, and <published.db> the shard of R 3.0.0. Run it
# from the repository root. It prints Markdown, and ends with code 1 when R 3.0.0 measured this way is too far from its
# published figures, or with `needed` when one of them can't be compared.

EARLIEST_R_CODE_SHARES <- c(Examples = "examples_covered", Tests = "tests_covered", Either = "either_covered")
# How far R 3.0.0's R code may be from covr's figures, in points: all packages together, a package, and methods.
EARLIEST_R_CODE_LIMITS <- c(all = 1, package = 2, methods = 4)

#' The releases in order, as Markdown: the lines in `total` of `d`, the rows of one package or of all, and how much of them
#' each of `shares` has, with the change from the next newer release. `name` is the package, or NULL for all. Changes of
#' `points` points and more are listed by themselves. Only the releases in `shown` are, as the newest one can be the check.
#' `note` gives what the last column says of a release's rows.
.earliest_r_releases <- function(d, name, points, shares, total, shown, note = NULL) {
  d <- d[!d[[total]] %in% c(NA, 0L), ]
  if (!nrow(d)) return(list())
  releases <- unique(d$version)
  releases <- releases[order(numeric_version(sub("-.*$", "", releases)), releases)]
  by <- lapply(releases, function(r) d[d$version == r, ])
  lines <- vapply(by, function(x) sum(x[[total]]), 1)
  share <- matrix(vapply(by, earliest_r_share, numeric(length(shares)), shares = shares, total = total), ncol = length(shares), byrow = TRUE, dimnames = list(NULL, names(shares)))
  change <- round(share - rbind(share[-1, , drop = FALSE], NA), 1)
  shown <- releases %in% shown
  at <- which(!is.na(change) & abs(change) >= points & shown, arr.ind = TRUE)
  at <- at[order(at[, 1]), , drop = FALSE]
  columns <- c(list(releases, .count(lines)), unlist(lapply(names(shares), function(s) list(.pct(share[, s]), .signed(change[, s], 1L))), recursive = FALSE),
               if (!is.null(note)) list(vapply(by, note, "")))
  list(table = if (any(shown)) .md_table(c("Release", "Lines", as.vector(rbind(names(shares), "Change")), if (!is.null(note)) "Ended"), lapply(columns, `[`, shown)),
       changes = if (nrow(at)) sprintf("- %s, R %s: %s %s, and %s in R %s (%s).", if (is.null(name)) "All packages" else name, releases[at[, 1]],
                                       tolower(names(shares))[at[, 2]], .pct(share[at]), .pct(share[cbind(at[, 1] + 1L, at[, 2])]),
                                       releases[at[, 1] + 1L], .signed(change[at], 1L)))
}

#' R 3.0.0's compiled code measured this way, `check`, against its `published` rows, as Markdown. The attribute fault says
#' it when a share of all packages is more than `limit` points off, and when all are `needed` and one has nothing to
#' compare with.
.earliest_r_check_compiled <- function(check, published, needed, limit = 1.5) {
  got <- earliest_r_share(check)
  was <- earliest_r_share(published)
  off <- round(got - was, 1)
  far <- which(abs(off) > limit)
  structure(c("### Compiled code", "",
              sprintf("All packages together, %s lines here and %s in the published rows. Up to %g points apart is fine.",
                      .count(sum(check$compiled_lines_total, na.rm = TRUE)), .count(sum(published$compiled_lines_total, na.rm = TRUE)), limit), "",
              .md_table(c("Run by", "This way", "Published", "Difference"), list(names(off), .pct(got), .pct(was), ifelse(is.na(off), "not compared", .signed(off, 1L)))), ""),
            fault = if (length(far)) {
              sprintf("R 3.0.0 measured this way is more than %g points from its published figures: %s", limit,
                      paste(tolower(names(off)[far]), .signed(off[far], 1L), collapse = ", "))
            } else if (needed && anyNA(off)) {
              paste("R 3.0.0 measured this way has no published figure to compare with for:", paste(tolower(names(off)[is.na(off)]), collapse = ", "))
            })
}

#' R 3.0.0's R code measured this way, `code`, against `by_covr`, what covr counted in the run whose rows are `published`.
#' The attribute fault says it when one of EARLIEST_R_CODE_LIMITS is passed, when a package is in one of the two alone,
#' and when covr's counts aren't those of the published rows.
.earliest_r_check_code <- function(code, by_covr, published, needed) {
  if (is.null(by_covr)) return(structure(character(), fault = if (needed) "R 3.0.0's R code measured this way has no figures of covr to compare with"))
  packages <- sort(union(code$package, by_covr$package))
  total <- "lines_total"
  shares <- EARLIEST_R_CODE_SHARES
  both <- function(of) cbind(got = earliest_r_share(code[of(code$package), ], shares, total), was = earliest_r_share(by_covr[of(by_covr$package), ], shares, total))
  each <- c(list(both(function(p) rep(TRUE, length(p)))), lapply(packages, function(one) both(function(p) p == one)))
  apart <- function(s) vapply(each, function(x) x[s, 1] - x[s, 2], 1)
  limit <- c(EARLIEST_R_CODE_LIMITS[["all"]], ifelse(packages == "methods", EARLIEST_R_CODE_LIMITS[["methods"]], EARLIEST_R_CODE_LIMITS[["package"]]))
  name <- c("All packages", packages)
  lines <- function(d) c(sum(d[[total]]), d[[total]][match(packages, d$package)])
  column <- function(s, i) .pct(vapply(each, function(x) x[s, i], 1))
  far <- lapply(c("Examples", "Tests"), function(s) {
    at <- which(abs(apart(s)) > limit)
    if (length(at)) sprintf("%s by %s %s", name[at], tolower(s), .signed(apart(s)[at], 1L))
  })
  rows <- published[match(by_covr$package, published$package), ]
  other <- by_covr$package[!(rows$lines_total == by_covr$lines_total & rows$lines_covered == by_covr$tests_covered) %in% TRUE]
  alone <- c(setdiff(code$package, by_covr$package), setdiff(by_covr$package, code$package))
  fault <- c(
    if (length(unlist(far))) paste("R 3.0.0's R code measured this way is too far from covr's figures:", paste(unlist(far), collapse = ", ")),
    if (length(alone)) paste("R 3.0.0 has R code measured by covr or this way alone:", paste(alone, collapse = ", ")),
    if (length(other)) paste("covr's counts of R 3.0.0's R code are not those of its published rows:", paste(other, collapse = ", ")))
  structure(c("### R code", "",
              sprintf("At most %g point apart is fine for all packages together, %g for one, and %g for methods: covr puts its counters in after R is built, and doesn't see the functions run that methods copied while it was built, such as the default of `initialize`.",
                      EARLIEST_R_CODE_LIMITS[["all"]], EARLIEST_R_CODE_LIMITS[["package"]], EARLIEST_R_CODE_LIMITS[["methods"]]), "",
              .md_table(c("Package", "Lines, this way", "covr", "Examples, this way", "covr", "Difference", "Tests, this way", "covr", "Difference", "Either, this way", "covr", "Difference"),
                        c(list(name, .count(lines(code)), .count(lines(by_covr))),
                          unlist(lapply(names(shares), function(s) list(column(s, 1), column(s, 2), .signed(apart(s), 1L))), recursive = FALSE))), ""),
            fault = if (length(fault)) paste(fault, collapse = "; "))
}

#' The compiled code of the releases before EARLIEST_R_KEPT, as published in the rows `was` and as measured now in `rows`:
#' all packages together, and each package. Nothing when these are the same.
.earliest_r_was_and_now <- function(was, rows) {
  old <- was[!is.na(was$compiled_lines_total) & was$version %in% rows$version & earliest_r_number(was$version) < EARLIEST_R_KEPT, ]
  new <- rows[!is.na(rows$compiled_lines_total) & rows$version %in% old$version, ]
  releases <- unique(new$version)
  releases <- releases[order(earliest_r_number(releases), releases)]
  key <- expand.grid(package = c("all", sort(unique(new$package))), version = releases, stringsAsFactors = FALSE)
  one <- function(d) t(vapply(seq_len(nrow(key)), function(i) {
    of <- d[d$version == key$version[i] & (key$package[i] == "all" | d$package == key$package[i]), ]
    if (nrow(of)) earliest_r_share(of) else rep(NA_real_, length(EARLIEST_R_SHARES))
  }, numeric(length(EARLIEST_R_SHARES))))
  before <- one(old)
  after <- one(new)
  table <- function(at, first) {
    .md_table(c(names(first), unlist(lapply(names(EARLIEST_R_SHARES), function(s) c(paste(s, "published"), "now", "Change")))),
              c(unname(first), unlist(lapply(seq_along(EARLIEST_R_SHARES), function(s) list(.pct(before[at, s]), .pct(after[at, s]), .signed(after[at, s] - before[at, s], 1L))),
                                      recursive = FALSE)), left = length(first))
  }
  all <- key$package == "all"
  some <- !all & rowSums(!is.na(after)) > 0L
  if (identical(before, after)) return()
  c(sprintf("## Compiled code before %s, as published and as measured now", EARLIEST_R_KEPT), "", table(all, list(Release = key$version[all])), "",
    table(some, list(Release = key$version[some], Package = key$package[some])), "")
}

#' The tests that ended before their last line with exit code 0, as Markdown: those that a run `measured`, and of its releases
#' those that EARLIEST_R_CUT_SHORT has, with the reason.
.earliest_r_cut_short <- function(measured) {
  known <- EARLIEST_R_CUT_SHORT[EARLIEST_R_CUT_SHORT$release %in% measured$version, ]
  found <- strsplit(ifelse(is.na(measured$cut_short), "", measured$cut_short), ", ", fixed = TRUE)
  found <- data.frame(release = rep(measured$version, lengths(found)), test = as.character(unlist(found)), stringsAsFactors = FALSE)
  key <- function(d) paste(d$release, d$test)
  d <- rbind(found, known[!key(known) %in% key(found), names(found)])
  if (!nrow(d)) return("None.")
  d <- d[order(earliest_r_number(d$release), d$release), ]
  why <- known$why[match(key(d), key(known))]
  sprintf("- R %s, %s: %s.", d$release, d$test, ifelse(is.na(why), "not known before. Look at it", ifelse(key(d) %in% key(found), why, paste("not in this run, though known:", why))))
}

#' A run, for a look before it is published, as Markdown lines: what must be accepted, R 3.0.0 measured this way, each
#' change of `points_all` points between two releases, or `points_package` for a package, the tests that fail only with
#' counters, those that end too early, the tables of all releases and of each package, and the compiled code that was
#' measured again.
#'
#' `run` and `check` are lists as .earliest_r_read() gives them, `published` the rows of R 3.0.0's shard, and `was` those of
#' the shard of these releases before this run. The attribute fault says why the run must not be published.
earliest_r_compare <- function(run, check = NULL, published = NULL, was = NULL, needed = FALSE, points_all = 3, points_package = 8) {
  rows <- run$rows
  shown <- unique(rows$version)
  note <- function(all) function(x) {
    d <- x[!x$covr_status %in% "ok", ]
    n <- if (nrow(d)) paste0(if (all) paste0(d$package, ": "), sub("^R's (.*) failed for [^,]*", "\\1", d$fail_reason),
                             ifelse(is.na(d$example_pages), "", sprintf(", %s of %s pages ended well", d$example_pages_ok, d$example_pages)))
    tests <- if (all) run$measured$failed_tests[match(x$version[1], run$measured$version)]
    if (!tests %in% c(NA, "") && length(tests)) n <- c(n, sprintf("failed: %s", tests))
    if (length(n)) paste(n, collapse = "; ") else "ok"
  }
  table <- function(compiled, package = NULL) {
    d <- if (compiled) rbind(rows, check$rows) else rbind(run$code, check$code)
    if (!is.null(package)) d <- d[d$package == package, ]
    .earliest_r_releases(d, package, if (is.null(package)) points_all else points_package, if (compiled) EARLIEST_R_SHARES else EARLIEST_R_CODE_SHARES,
                         if (compiled) "compiled_lines_total" else "lines_total", shown, if (compiled) note(is.null(package)))
  }
  packages <- stats::setNames(nm = sort(unique(rows$package)))
  code <- c(list(table(FALSE)), lapply(packages, table, compiled = FALSE))
  compiled <- c(list(table(TRUE)), lapply(packages, table, compiled = TRUE))
  changes <- function(tables) {
    said <- unlist(lapply(tables, `[[`, "changes"), use.names = FALSE)
    c(if (length(said)) said else sprintf("None of %g points or more for all packages, or of %g or more for one.", points_all, points_package), "")
  }
  moved <- if (!is.null(was)) earliest_r_moved(was, rows)
  only <- run$measured[!run$measured$failed_with_counters %in% c(NA, ""), ]
  only <- only[order(earliest_r_number(only$version), only$version), ]
  checks <- if (!is.null(check) && !is.null(published)) {
    list(.earliest_r_check_compiled(check$rows, published, needed), .earliest_r_check_code(check$code, check$by_covr, published, needed))
  }
  md <- c("# R before 3.0.0", "",
          sprintf("%d releases: the share of the lines that R's examples, R's tests and either of them ran. A change is from the next newer release here to this one, in points.", length(shown)), "",
          if (NROW(moved)) c("## To accept before they are published", "",
                               "The published compiled code of these releases changes by 2 points or more, or at all from R 1.2.0 on:", "",
                               sprintf("- R %s: %s.", moved$version, moved$how), "",
                               sprintf("They are published only with `-f accept_changes=\"%s\"`. It accepts these shares, by tests where nothing is said, and no others.", paste(moved$accept, collapse = " ")), ""),
          if (length(checks)) c("## R 3.0.0 measured this way", "", checks[[2]], checks[[1]]),
          "## Changes to explain", "", "### R code", "", changes(code), "### Compiled code", "", changes(compiled),
          "## What fails only with counters in the R code", "",
          if (nrow(only)) sprintf("- R %s: %s.", only$version, only$failed_with_counters) else "Nothing.", "",
          "## Tests that ended before their last line, with exit code 0", "", .earliest_r_cut_short(run$measured), "",
          "## All packages together", "", "### R code", "", code[[1]]$table, "", "### Compiled code", "", compiled[[1]]$table, "",
          if (!is.null(was)) .earliest_r_was_and_now(was, rows),
          "## Each package", "",
          unlist(lapply(names(packages), function(p) {
            one <- function(kind, x) if (!is.null(x$table)) c(sprintf("%s:", kind), "", x$table, "")
            c(paste("###", p), "", one("R code", code[[p]]), one("Compiled code", compiled[[p]]))
          })))
  fault <- unlist(lapply(checks, attr, "fault"))
  structure(md, fault = if (length(fault)) paste(fault, collapse = "; "))
}

#' What earliest_r_compare() reads of a database: the rows, the counts of the R code, what the run noted, and covr's counts.
.earliest_r_read <- function(path) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con))
  list(rows = DBI::dbGetQuery(con, "SELECT * FROM coverage_summary"), code = earliest_r_table(con, "earliest_r_code"),
       measured = earliest_r_table(con, "earliest_r_measured"), by_covr = if (DBI::dbExistsTable(con, "by_covr")) DBI::dbReadTable(con, "by_covr"))
}

if (identical(sys.nframe(), 0L)) {
  for (s in c("config.R", "compare_base_r.R", "earliest_r.R")) source(file.path("scripts", s))
  args <- commandArgs(trailingOnly = TRUE)
  needed <- "needed" %in% args[-1]
  given <- args[-1][args[-1] != "needed"]
  files <- stats::setNames(sub("^[a-z]*=", "", given), sub("=.*$", "", given))
  if (!length(args) || !all(names(files) %in% c("was", "check", "published")) || anyDuplicated(names(files)) ||
      ("check" %in% names(files)) != ("published" %in% names(files)) || (needed && !"check" %in% names(files))) {
    stop("usage: Rscript scripts/compare_earliest_r.R <rows.db> [was=<shard.db>] [check=<check.db> published=<published.db> [needed]]", call. = FALSE)
  }
  of <- function(name) if (name %in% names(files)) .earliest_r_read(files[[name]])
  md <- earliest_r_compare(.earliest_r_read(args[1]), of("check"), of("published")$rows, of("was")$rows, needed)
  writeLines(md)
  if (!is.null(attr(md, "fault"))) stop(attr(md, "fault"), call. = FALSE)
}
