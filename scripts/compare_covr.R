# Is a copy measured with a new major version of covr ready to replace the live
# figures, and how do the two differ? Written for the move from covr 3 to covr 4
# and kept for the next. Run it on the live database and on the copy's shards
# merged into one, with the R of the copy's image:
#   Rscript scripts/compare_covr.R <old.db> <new.db> <report.md> <figures.csv>
# Exits 1 when the copy is not ready or fails more packages than it may.

MAX_OK_FALL_PCT <- 2
NEW_RELEASE_DAYS <- 2

#' The current releases the copy works through, with the day CRAN published each.
#'
#' @param measurable default_io()$package_list(): what available.packages()
#'   gives, which leaves out Windows-only packages and those that need a newer
#'   R. So run this script with the R of the copy's image.
#' @param cran tools::CRAN_package_db().
#' @return data.frame(package, version, published); published is NA when the two
#'   lists name different versions.
current_releases <- function(measurable, cran) {
  key <- function(package, version) paste(package, version, sep = "\x1f")
  row <- match(key(measurable$package, measurable$latest_version), key(cran$Package, cran$Version))
  data.frame(package = measurable$package, version = measurable$latest_version,
             published = as.Date(cran$Published[row]), stringsAsFactors = FALSE)
}

#' Compare two sets of coverage measurements.
#'
#' @param old,new coverage_summary rows, measured with covr 3 and covr 4.
#' @param current current_releases().
#' @param today Date to count a release's age from.
#' @return A list. waiting: current releases the copy has still to measure,
#'   leaving out those published in the last NEW_RELEASE_DAYS days. ready: none
#'   is waiting. status: old status by new status, over the package versions in
#'   both, as are ok_old, ok_new and ok_change_pct. stop: ok fell by more than
#'   MAX_OK_FALL_PCT. figures: the line coverage of versions with a figure in
#'   both, with how each run ended. drops: the 25 largest falls.
compare_coverage <- function(old, new, current, today) {
  settled <- is.na(current$published) | current$published < today - NEW_RELEASE_DAYS
  waiting <- select_shard(
    data.frame(package = current$package[settled], latest_version = current$version[settled],
               stringsAsFactors = FALSE),
    new, size = Inf)

  both    <- merge(old, new, by = c("package", "version"), suffixes = c("_old", "_new"))
  ok_old  <- sum(both$covr_status_old %in% "ok")
  ok_new  <- sum(both$covr_status_new %in% "ok")
  change  <- 100 * (ok_new - ok_old) / ok_old

  figures <- data.frame(package = both$package, version = both$version,
                        old = both$line_pct_old, new = both$line_pct_new,
                        diff = both$line_pct_new - both$line_pct_old,
                        status_old = both$covr_status_old, status_new = both$covr_status_new,
                        stringsAsFactors = FALSE)
  figures <- figures[!is.na(figures$diff), , drop = FALSE]
  falls   <- figures[figures$diff < 0, , drop = FALSE]

  list(waiting = waiting, ready = length(waiting) == 0L,
       status = table(old = both$covr_status_old, new = both$covr_status_new),
       ok_old = ok_old, ok_new = ok_new, ok_change_pct = change,
       # Nothing ok to compare with is no reason to go on either.
       stop = is.na(change) || change < -MAX_OK_FALL_PCT,
       figures = figures,
       drops = utils::head(falls[order(falls$diff, falls$package), , drop = FALSE], 25L))
}

#' The comparison as Markdown lines, the verdict first.
coverage_report <- function(cmp) {
  count <- function(x) format(x, big.mark = ",")
  table_md <- function(head, rows) c(
    paste0("| ", paste(head, collapse = " | "), " |"),
    paste0("|", strrep(" --- |", length(head))),
    paste0("| ", do.call(paste, c(rows, sep = " | ")), " |"))

  ok <- sprintf("%s package versions were `ok` under covr 3 and %s are under covr 4 (%+.1f%%).",
                count(cmp$ok_old), count(cmp$ok_new), cmp$ok_change_pct)
  verdict <- if (!cmp$ready) {
    sprintf("**Not ready.** %s current releases are still to be measured, such as %s. %s",
            count(length(cmp$waiting)), paste(utils::head(cmp$waiting, 5L), collapse = ", "), ok)
  } else if (cmp$stop) {
    sprintf("**Stop.** %s A fall of more than %g%% needs a reason first.", ok, MAX_OK_FALL_PCT)
  } else {
    sprintf("**Ready to switch.** %s", ok)
  }

  d    <- cmp$figures$diff
  fell <- function(points) sprintf("%s of %s (%.1f%%) fell by more than %d points",
                                   count(sum(d < -points)), count(length(d)), 100 * mean(d < -points), points)
  status <- as.data.frame(cmp$status, stringsAsFactors = FALSE)
  status <- status[status$Freq > 0, , drop = FALSE]
  status <- status[order(-status$Freq), , drop = FALSE]
  c(verdict, "",
    "## Line coverage", "",
    if (length(d)) sprintf("The median change is %+.2f points. %s and %s.", stats::median(d), fell(5L), fell(20L))
    else "No package version has a figure from both.",
    "", "## How the runs ended", "",
    table_md(c("covr 3", "covr 4", "Package versions"), list(status$old, status$new, count(status$Freq))),
    if (nrow(cmp$drops)) c("", "## Largest falls", "",
      table_md(c("Package", "Version", "covr 3", "covr 4", "Change"),
               with(cmp$drops, list(package, version,
                                    sprintf("%.1f (`%s`)", old, status_old),
                                    sprintf("%.1f (`%s`)", new, status_new),
                                    sprintf("%+.1f", diff))))))
}

if (identical(sys.nframe(), 0L)) {
  for (s in c("config.R", "sources.R", "export.R", "update.R")) source(file.path("scripts", s))
  args <- commandArgs(trailingOnly = TRUE)
  stopifnot(length(args) == 4L)
  rows <- function(path) {
    con <- DBI::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
    on.exit(DBI::dbDisconnect(con))
    DBI::dbGetQuery(con, "SELECT * FROM coverage_summary")
  }
  current <- current_releases(default_io()$package_list(), tools::CRAN_package_db())
  cmp <- compare_coverage(rows(args[1L]), rows(args[2L]), current, Sys.Date())
  report <- coverage_report(cmp)
  writeLines(report, args[3L])
  utils::write.csv(cmp$figures[order(cmp$figures$diff), ], args[4L], row.names = FALSE)
  cat(report[1L], "\n")
  if (!cmp$ready || cmp$stop) quit(status = 1L)
}
