# The compiled code of R 0.49 to 2.15.3, release by release, for a look before the rows are published:
#   Rscript scripts/compare_earliest_r.R <rows.db> [<check.db> <published.db> [needed]]
# <rows.db> is a run's earliest-r.db, or the shard on the internal release. <check.db> is the run's check-3.0.0.db, and
# <published.db> the shard of R 3.0.0. Run it from the repository root. It prints Markdown, and ends with code 1 when
# R 3.0.0 measured this way is too far from its published figures, or with `needed` when one of them can't be compared.

EARLIEST_R_SHARES <- c(Examples = "compiled_examples_covered", Tests = "compiled_lines_covered", Either = "compiled_either_covered")

#' The releases in order as Markdown lines: lines of compiled code and the shares that R's examples, R's tests and either
#' ran, for all packages together and for each, with the change from the next newer release in `rows` or `check`. Changes
#' of `points_all` points, or `points_package` for a package, are listed. Then `check`, R 3.0.0 measured this way,
#' against its `published` rows. The attribute fault says it when a share of all packages is more than `limit` points off,
#' and when all are `needed` and one has nothing to compare with. `failed` names the tests that failed, by release: R's own
#' tests are no package's, so no row has them.
earliest_r_compare <- function(rows, check = NULL, published = NULL, failed = character(), needed = FALSE,
                               points_all = 3, points_package = 8, limit = 1.5) {
  columns <- c("package", "version", "covr_status", "fail_reason", "compiled_lines_total", EARLIEST_R_SHARES, "example_pages", "example_pages_ok")
  newer <- rbind(rows[columns], check[columns])
  note <- function(d) {
    d <- d[!d$covr_status %in% "ok", ]
    if (!nrow(d)) return("ok")
    what <- sub("^R's (.*) failed for .*$", "\\1", d$fail_reason)
    paste0(what, ifelse(is.na(d$example_pages), "", sprintf(", %s of %s pages ended well", d$example_pages_ok, d$example_pages)))
  }
  one <- function(d, name, points) {
    d <- d[d$compiled_lines_total > 0L, ]
    releases <- unique(d$version)
    releases <- releases[order(numeric_version(sub("-.*$", "", releases)), releases)]
    by <- lapply(releases, function(r) d[d$version == r, ])
    lines <- vapply(by, function(x) sum(x$compiled_lines_total), 1)
    share <- vapply(EARLIEST_R_SHARES, function(s) vapply(by, function(x) 100 * sum(x[[s]]) / sum(x$compiled_lines_total), 1), numeric(length(by)))
    share <- matrix(share, nrow = length(by), dimnames = list(NULL, names(EARLIEST_R_SHARES)))
    change <- round(share - rbind(share[-1, , drop = FALSE], NA), 1)
    notes <- vapply(by, function(x) {
      n <- note(x)
      if (is.null(name)) {
        tests <- failed[x$version[1]]
        if (!identical(n, "ok")) n <- paste0(x$package[!x$covr_status %in% "ok"], ": ", n)
        if (tests %in% c(NA, "")) tests <- NULL else if (identical(n, "ok")) n <- NULL
        n <- c(n, sprintf("failed: %s", tests))
      }
      paste(n, collapse = "; ")
    }, "")
    shown <- releases %in% rows$version
    at <- which(!is.na(change) & abs(change) >= points & shown, arr.ind = TRUE)
    at <- at[order(at[, 1]), , drop = FALSE]
    list(table = .md_table(c("Release", "Lines", as.vector(rbind(names(EARLIEST_R_SHARES), "Change")), "Ended"),
                           lapply(c(list(releases, .count(lines)), unlist(lapply(names(EARLIEST_R_SHARES), function(s)
                             list(.pct(share[, s]), .signed(change[, s], 1L))), recursive = FALSE), list(notes)), `[`, shown)),
         changes = if (nrow(at)) sprintf("- %s, R %s: %s %s, and %s in R %s (%s).", if (is.null(name)) "All packages" else name, releases[at[, 1]],
                                         tolower(names(EARLIEST_R_SHARES))[at[, 2]], .pct(share[at]), .pct(share[cbind(at[, 1] + 1L, at[, 2])]),
                                         releases[at[, 1] + 1L], .signed(change[at], 1L)))
  }
  all <- one(newer, NULL, points_all)
  packages <- lapply(stats::setNames(nm = sort(unique(rows$package))), function(p) one(newer[newer$package == p, ], p, points_package))
  changes <- c(all$changes, unlist(lapply(packages, `[[`, "changes"), use.names = FALSE))
  fault <- NULL
  against <- if (!is.null(check) && !is.null(published)) {
    share <- function(d) vapply(EARLIEST_R_SHARES, function(s) if (is.null(d[[s]])) NA_real_ else 100 * sum(d[[s]]) / sum(d$compiled_lines_total), 1)
    got <- share(check)
    was <- share(published)
    off <- round(got - was, 1)
    far <- which(abs(off) > limit)
    if (length(far)) {
      fault <- sprintf("R 3.0.0 measured this way is more than %g points from its published figures: %s", limit,
                       paste(tolower(names(off)[far]), .signed(off[far], 1L), collapse = ", "))
    } else if (needed && anyNA(off)) {
      fault <- paste("R 3.0.0 measured this way has no published figure to compare with for:", paste(tolower(names(off)[is.na(off)]), collapse = ", "))
    }
    c("## R 3.0.0 measured this way", "",
      sprintf("All packages together, %s lines here and %s in the published rows. Up to %g points apart is fine.",
              .count(sum(check$compiled_lines_total)), .count(sum(published$compiled_lines_total)), limit), "",
      .md_table(c("Run by", "This way", "Published", "Difference"), list(names(off), .pct(got), .pct(was), ifelse(is.na(off), "not compared", .signed(off, 1L)))), "")
  }
  md <- c("# The compiled code of R before 3.0.0", "",
          sprintf("%d releases. A change is from the next newer release here to this one, in points.", length(unique(rows$version))), "",
          against,
          "## Changes to explain", "",
          if (length(changes)) changes else "None of 3 points or more for all packages, or of 8 or more for one.", "",
          "## All packages together", "", all$table, "",
          "## Each package", "",
          unlist(lapply(names(packages), function(p) c(paste("###", p), "", packages[[p]]$table, ""))))
  structure(md, fault = fault)
}

if (identical(sys.nframe(), 0L)) {
  for (s in c("config.R", "compare_base_r.R", "earliest_r.R")) source(file.path("scripts", s))
  args <- commandArgs(trailingOnly = TRUE)
  needed <- length(args) == 4L && args[4] == "needed"
  if (!length(args) %in% c(1L, 3L) && !needed) {
    stop("usage: Rscript scripts/compare_earliest_r.R <rows.db> [<check.db> <published.db> [needed]]", call. = FALSE)
  }
  read <- function(path, what) {
    con <- DBI::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
    on.exit(DBI::dbDisconnect(con))
    what(con)
  }
  measured <- read(args[1], earliest_r_measured)
  md <- do.call(earliest_r_compare, c(
    lapply(args[seq_len(min(length(args), 3L))], read, function(con) DBI::dbGetQuery(con, "SELECT * FROM coverage_summary")),
    list(failed = stats::setNames(measured$failed_tests, measured$version), needed = needed)))
  writeLines(md)
  if (!is.null(attr(md, "fault"))) stop(attr(md, "fault"), call. = FALSE)
}
