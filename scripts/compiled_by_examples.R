# How much of R's compiled code its examples ran, and how much its examples or its tests, for releases
# whose shard was made before base_r_rows() worked that out. It comes from what their runs kept,
# base-r-raw-<version>.tar.gz on the internal release, so nothing is measured again. For
# .github/workflows/compiled-by-examples.yml, run from the repository root:
#   Rscript scripts/compiled_by_examples.R read <folder of the unpacked raw file> <shard.db> <figures.csv> [<source>]
#   Rscript scripts/compiled_by_examples.R table <folder of figures, one file for each release>
#   Rscript scripts/compiled_by_examples.R fill <figures.csv> <shard.db>
# With <source>, the folder of that release's unpacked source, it is the same for R's R code: how many of its lines the
# examples ran, and how many the examples or the tests. Nothing else works these out from R 3.0.0 on.

COMPILED_BY_EXAMPLES <- c("compiled_examples_covered", "compiled_examples_pct", "compiled_either_covered", "compiled_either_pct")
R_CODE_BY_EXAMPLES <- c("lines_examples_covered", "lines_either_covered")

#' The entries of covr's coverage of R that are compiled code of one of R's packages. base_r_split()
#' needs R's sources for R code only, so these it splits without them.
.compiled_entries <- function(cov) {
  file <- covr:::display_name(cov)
  owner <- base_r_owner(file)
  cov[which(!is.na(owner) & .is_compiled_file(base_r_rename(file, owner)))]
}

#' One row for each of R's packages, from the run's two coverage objects in `raw_dir`: its lines of
#' compiled code, how many R's tests ran, and the figures of COMPILED_BY_EXAMPLES, worked out as
#' base_r_rows() does. Stops when the first two are not exactly what the shard has, since what was kept
#' is then not what the shard was made of. Changes nothing in the shard.
compiled_from_kept <- function(raw_dir, shard) {
  kept <- function(run) base_r_split(.compiled_entries(readRDS(file.path(raw_dir, sprintf("coverage-%s.rds", run)))))$by_package
  examples <- kept("examples")
  tests <- kept("tests")
  figures <- do.call(rbind, lapply(BASE_R_PACKAGES, function(p) {
    data.frame(version = base_r_shard_version(shard), package = p,
               summarise_coverage(tests[[p]])[c("compiled_lines_total", "compiled_lines_covered", "compiled_line_pct")],
               base_r_compiled_by_examples(examples[[p]], tests[[p]], p))
  }))
  # A package that covr did not instrument has no figures, whatever gcov counted of it.
  figures[.shard_rows(shard)$covr_status %in% "covr_error", -(1:2)] <- NA
  .same_counts(figures, shard)
  figures
}

#' One row for each of R's packages, from the same two objects and R's source in `source_dir`: the figures of
#' R_CODE_BY_EXAMPLES, and every other one that base_r_rows() makes of these objects. Stops when one of those isn't what the
#' shard has, since the row would then be of two counts. Changes nothing in the shard.
r_code_from_kept <- function(raw_dir, shard, source_dir) {
  kept <- base_r_kept(raw_dir, source_dir)
  code <- r_code_by_covr(kept = kept)
  figures <- do.call(rbind, lapply(BASE_R_PACKAGES, function(p) {
    examples <- kept$examples[[p]]
    tests <- kept$tests[[p]]
    all <- summarise_coverage(tests)
    of <- match(p, code$package)
    data.frame(version = base_r_shard_version(shard), package = p, all, coverage_tests_pct = all$line_pct, coverage_examples_pct = summarise_coverage(examples)$line_pct,
               base_r_compiled_by_examples(examples, tests, p),
               lines_examples_covered = if (is.na(of)) 0L else code$examples_covered[of], lines_either_covered = if (is.na(of)) 0L else code$either_covered[of])
  }))
  for (n in names(figures)) if (is.double(figures[[n]])) figures[[n]][is.nan(figures[[n]])] <- NA_real_
  figures[.shard_rows(shard)$covr_status %in% "covr_error", -(1:2)] <- NA
  .same_counts(figures, shard)
  figures
}

#' The columns that `figures` are to fill.
.filled_by <- function(figures) if (all(R_CODE_BY_EXAMPLES %in% names(figures))) R_CODE_BY_EXAMPLES else COMPILED_BY_EXAMPLES

#' The shard's rows of R's packages, in the order of BASE_R_PACKAGES. Opens it for reading only.
.shard_rows <- function(shard) {
  con <- DBI::dbConnect(RSQLite::SQLite(), shard, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con))
  rows <- DBI::dbGetQuery(con, "SELECT * FROM coverage_summary")
  rows[match(BASE_R_PACKAGES, rows$package), ]
}

#' Stops unless the shard is of the release of `figures` and has the same lines of compiled code, and as
#' many of them run by R's tests, for every package. With figures of R code, unless it has all that they
#' have besides.
.same_counts <- function(figures, shard) {
  version <- base_r_shard_version(shard)
  if (!identical(unique(figures$version), version)) {
    stop(shard, " is of R ", version, ", and the figures are of R ", paste(unique(figures$version), collapse = " and "), call. = FALSE)
  }
  has <- .shard_rows(shard)
  differs <- function(column) is.na(figures[[column]]) != is.na(has[[column]]) | (abs(figures[[column]] - has[[column]]) > 1e-6) %in% TRUE
  if (identical(.filled_by(figures), R_CODE_BY_EXAMPLES)) {
    other <- unlist(lapply(setdiff(names(figures), c("version", "package", R_CODE_BY_EXAMPLES)), function(column) {
      at <- which(differs(column))
      sprintf("%s %s %s, not %s", has$package[at], column, figures[[column]][at], has[[column]][at])
    }))
    if (length(other)) stop("R ", version, ": what its run kept gives other figures than its shard has: ", paste(other, collapse = "; "), call. = FALSE)
    return(invisible())
  }
  wrong <- which(differs("compiled_lines_total") | differs("compiled_lines_covered"))
  if (length(wrong)) {
    stop("R ", version, ": what its run kept gives other counts of compiled code than its shard has for ",
         paste(sprintf("%s: %s of %s lines run, not %s of %s", has$package[wrong], figures$compiled_lines_covered[wrong],
                       figures$compiled_lines_total[wrong], has$compiled_lines_covered[wrong], has$compiled_lines_total[wrong]),
               collapse = ", "), call. = FALSE)
  }
}

#' Has the shard all of `figures` already? Stops when it has others in the columns that they fill, and names
#' them: they may be of a later run of R than the one that was read.
.has_figures <- function(figures, shard) {
  has <- .shard_rows(shard)
  columns <- .filled_by(figures)
  other <- unlist(lapply(intersect(columns, names(has)), function(column) {
    now <- has[[column]]
    new <- figures[[column]]
    at <- which(!is.na(now) & (is.na(new) | abs(now - new) > 1e-6))
    sprintf("%s %s %s, not %s", has$package[at], column, now[at], new[at])
  }))
  if (length(other)) {
    stop("R ", base_r_shard_version(shard), ": its shard already has other figures: ", paste(other, collapse = "; "), call. = FALSE)
  }
  all(vapply(columns, function(column) column %in% names(has) && !any(is.na(has[[column]]) & !is.na(figures[[column]])), NA))
}

#' Writes the figures of COMPILED_BY_EXAMPLES, or those of R_CODE_BY_EXAMPLES, into the shard, and changes
#' nothing else in it: when another column is not as it was, it keeps nothing of it and stops. The shard
#' may have been made again since they were worked out, so its counts are compared once more, and figures
#' it has already are not replaced by others. A shard that has them all is not opened for writing.
fill_shard <- function(figures, shard) {
  .same_counts(figures, shard)
  if (.has_figures(figures, shard)) return(invisible(shard))
  columns <- .filled_by(figures)
  con <- open_db(shard)
  on.exit(DBI::dbDisconnect(con))
  rows <- function() DBI::dbGetQuery(con, "SELECT * FROM coverage_summary ORDER BY rowid")
  before <- rows()
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, sprintf("UPDATE coverage_summary SET %s WHERE package = ?", paste(columns, "= ?", collapse = ", ")),
                   params = unname(as.list(figures[c(columns, "package")])))
    after <- rows()
    others <- setdiff(names(before), columns)
    changed <- others[!vapply(others, function(n) identical(as.character(before[[n]]), as.character(after[[n]])), NA)]
    if (length(changed)) stop("R ", figures$version[1], ": writing its figures would change ", paste(changed, collapse = ", "), call. = FALSE)
  })
  invisible(shard)
}

#' The figures of several releases as Markdown, the oldest first: all packages together, and then each
#' package that has compiled code, or R code.
compiled_tables <- function(figures) {
  of_r_code <- identical(.filled_by(figures), R_CODE_BY_EXAMPLES)
  counts <- if (of_r_code) c("lines_total", "lines_examples_covered", "lines_covered", "lines_either_covered")
            else c("compiled_lines_total", "compiled_examples_covered", "compiled_lines_covered", "compiled_either_covered")
  figures <- figures[which(figures[[counts[1]]] > 0), c("version", "package", counts)]
  figures <- figures[order(numeric_version(figures$version), figures$package), ]
  shares <- function(d) c(list(.count(d[[counts[1]]])), lapply(counts[-1], function(n) .pct(100 * d[[n]] / d[[counts[1]]])))
  heads <- c("Lines", "Examples", "Tests", "Either")
  all <- stats::aggregate(figures[counts], figures["version"], sum)
  all <- all[match(unique(figures$version), all$version), ]
  c(sprintf("# %s code that R's examples and R's tests ran", if (of_r_code) "R" else "Compiled"), "", "## All packages together", "",
    .md_table(c("R", heads), c(list(all$version), shares(all))), "", "## Each package", "",
    .md_table(c("R", "Package", heads), c(list(figures$version, figures$package), shares(figures)), left = 2L))
}

if (identical(sys.nframe(), 0L)) {
  options(warn = 1)   # each warning beside what caused it, in the log
  for (s in c("config.R", "coverage.R", "export.R", "base_r.R", "compare_base_r.R", "r_code.R")) source(file.path("scripts", s))
  args <- commandArgs(trailingOnly = TRUE)
  what <- paste(args[1], length(args))
  if (what == "read 4") {
    utils::write.csv(compiled_from_kept(args[2], args[3]), args[4], row.names = FALSE)
  } else if (what == "read 5") {
    utils::write.csv(r_code_from_kept(args[2], args[3], args[5]), args[4], row.names = FALSE)
  } else if (what == "table 2") {
    writeLines(compiled_tables(do.call(rbind, lapply(list.files(args[2], "[.]csv$", full.names = TRUE), utils::read.csv))))
  } else if (what == "fill 3") {
    fill_shard(utils::read.csv(args[2]), args[3])
  } else {
    stop("usage: compiled_by_examples.R read <raw folder> <shard.db> <figures.csv> [<source>], table <folder of figures>, ",
         "or fill <figures.csv> <shard.db>", call. = FALSE)
  }
}
