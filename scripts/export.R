# scripts/export.R: SQLite schema and schema-flexible upsert for the coverage stream.

#' Coerce logical columns in a data.frame to 0/1 INTEGER.
#'
#' SQLite has no native boolean type. This helper converts every logical
#' column to integer (TRUE -> 1L, FALSE -> 0L, NA -> NA_integer_) so that
#' downstream reads are stable regardless of driver type inference.
#'
#' @param df A data.frame. Non-logical columns are unchanged.
#' @return A copy of df with all logical columns replaced by integer.
.coerce_logicals <- function(df) {
  for (col in names(df)) {
    if (is.logical(df[[col]])) {
      df[[col]] <- as.integer(df[[col]])
    }
  }
  df
}

# The columns of coverage_summary that only R's own packages have a value in: how much of their
# compiled code R's examples ran, how many help pages were run one by one, and how much of their R
# code R's examples ran. A shard or a public database from before them has none, and a shard of CRAN
# packages never fills them.
R_OWN_COLUMNS <- c(
  compiled_examples_covered = "INTEGER", compiled_examples_pct = "REAL",
  compiled_either_covered = "INTEGER", compiled_either_pct = "REAL",
  example_pages = "INTEGER", example_pages_ok = "INTEGER",
  lines_examples_covered = "INTEGER", lines_either_covered = "INTEGER")

#' Give coverage_summary those of R_OWN_COLUMNS that it lacks, empty in the rows it has.
add_r_own_columns <- function(con) {
  lacking <- setdiff(names(R_OWN_COLUMNS), DBI::dbListFields(con, "coverage_summary"))
  for (col in lacking) {
    DBI::dbExecute(con, sprintf("ALTER TABLE coverage_summary ADD COLUMN %s %s", col, R_OWN_COLUMNS[[col]]))
  }
}

#' Open (or create) the coverage pipeline SQLite database.
#'
#' The two child tables (coverage_file, coverage_function) have fixed
#' schemas and are created here if absent. coverage_summary is created
#' lazily by upsert_coverage the first time data is written, since its
#' schema is schema-flexible (grown via ALTER TABLE as new metric columns
#' appear). One that is there gets the columns of R_OWN_COLUMNS.
#'
#' @param path File path for the SQLite database.
#' @return An open DBI connection. The caller is responsible for calling
#'   DBI::dbDisconnect() when done.
open_db <- function(path) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS coverage_file (
    package TEXT, version TEXT, file TEXT,
    lines_total INTEGER, lines_covered INTEGER, coverage_pct REAL)")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS coverage_function (
    package TEXT, version TEXT, file TEXT, label TEXT,
    lines_total INTEGER, lines_covered INTEGER, coverage_pct REAL)")
  if ("coverage_summary" %in% DBI::dbListTables(con)) add_r_own_columns(con)
  con
}

#' Query the analyzed version per package from the DB.
#'
#' @param con Open DBI connection to the coverage pipeline database.
#' @return Named character vector of version keyed by package. Empty
#'   character vector when coverage_summary does not exist yet or is empty.
analyzed_versions <- function(con) {
  if (!"coverage_summary" %in% DBI::dbListTables(con)) return(character(0))
  df <- DBI::dbGetQuery(con, "SELECT package, version FROM coverage_summary")
  if (nrow(df) == 0L) return(character(0))
  stats::setNames(as.character(df$version), as.character(df$package))
}

#' Analyzed state per package: version, coverage status, and attempt count.
#'
#' Drives resumable shard selection (which packages are done vs. still
#' worth attempting). Tolerant of older databases written before the
#' covr_status or attempts columns existed: a missing status becomes NA and
#' a missing/NULL attempts becomes 0.
#'
#' @param con Open DBI connection to the coverage pipeline database.
#' @return A data.frame with columns package, version, covr_status,
#'   attempts (integer). Zero rows when coverage_summary is absent/empty.
analyzed_state <- function(con) {
  empty <- data.frame(package = character(0), version = character(0),
                      covr_status = character(0), attempts = integer(0),
                      fail_reason = character(0), stringsAsFactors = FALSE)
  if (!"coverage_summary" %in% DBI::dbListTables(con)) return(empty)
  cols <- DBI::dbListFields(con, "coverage_summary")
  sel  <- c("package", "version",
            if ("covr_status" %in% cols) "covr_status",
            if ("attempts" %in% cols) "attempts",
            if ("fail_reason" %in% cols) "fail_reason")
  df <- DBI::dbGetQuery(con, sprintf("SELECT %s FROM coverage_summary",
                                     paste(sel, collapse = ", ")))
  if (nrow(df) == 0L) return(empty)
  if (is.null(df$covr_status)) df$covr_status <- NA_character_
  df$attempts <- if (is.null(df$attempts)) 0L else {
    a <- as.integer(df$attempts); a[is.na(a)] <- 0L; a
  }
  if (is.null(df$fail_reason)) df$fail_reason <- NA_character_
  df[c("package", "version", "covr_status", "attempts", "fail_reason")]
}

#' Number of coverage_summary rows in a database file.
#'
#' Returns 0 for a file that is absent, unreadable, not a SQLite database,
#' or has no coverage_summary table. Used as a publish-time safety guard so
#' a run that started from an empty or corrupt database never clobbers a
#' larger published one.
#'
#' @param path Path to a SQLite database file.
#' @return A non-negative integer row count (0 on any failure).
summary_row_count <- function(path) {
  if (!file.exists(path)) return(0L)
  tryCatch(suppressWarnings({
    con <- DBI::dbConnect(RSQLite::SQLite(), path)
    on.exit(DBI::dbDisconnect(con))
    if (!"coverage_summary" %in% DBI::dbListTables(con)) return(0L)
    as.integer(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM coverage_summary")$n)
  }), error = function(e) 0L)
}

#' Delete prior rows for each (package, version) group in df, then append.
#'
#' Silently no-ops if df is NULL or empty.
.del_and_append <- function(con, tbl, df) {
  if (is.null(df) || nrow(df) == 0L) return(invisible())
  for (pv in split(df, list(df$package, df$version), drop = TRUE)) {
    DBI::dbExecute(con, sprintf("DELETE FROM %s WHERE package=? AND version=?", tbl),
                   params = list(pv$package[1], pv$version[1]))
    DBI::dbAppendTable(con, tbl, pv)
  }
  invisible()
}

#' Upsert one shard's rows into the coverage pipeline database.
#'
#' For each (package, version) present in summary_df, deletes prior rows
#' from coverage_summary and appends the fresh rows. Schema growth for
#' coverage_summary: if summary_df contains columns not yet present in the
#' table, ALTER TABLE ... ADD COLUMN is issued for each before the append.
#' If the table does not exist yet, it is created from summary_df
#' (schema-flexible), with the columns of R_OWN_COLUMNS, and indexed on
#' (package, version).
#'
#' file_df and func_df are upserted the same way (delete matching
#' package/version rows, then append) into coverage_file and
#' coverage_function respectively.
#'
#' Logical columns in all three data.frames are coerced to 0/1 INTEGER.
#'
#' @param con        Open DBI connection from open_db().
#' @param summary_df data.frame; columns package + version required.
#' @param file_df    data.frame; columns package, version, file,
#'   lines_total, lines_covered, coverage_pct. May be NULL.
#' @param func_df    data.frame; columns package, version, file, label,
#'   lines_total, lines_covered, coverage_pct. May be NULL.
#' @return invisible(TRUE)
upsert_coverage <- function(con, summary_df, file_df, func_df) {
  sw <- .coerce_logicals(summary_df)
  if (!"coverage_summary" %in% DBI::dbListTables(con)) {
    DBI::dbWriteTable(con, "coverage_summary", sw)
    DBI::dbExecute(con, "CREATE UNIQUE INDEX idx_cov_pkg_ver
                         ON coverage_summary(package, version)")
    add_r_own_columns(con)
  } else {
    existing <- DBI::dbListFields(con, "coverage_summary")
    for (col in setdiff(names(sw), existing)) {
      type <- if (is.numeric(sw[[col]])) "REAL" else "TEXT"
      DBI::dbExecute(con, sprintf(
        "ALTER TABLE coverage_summary ADD COLUMN \"%s\" %s", col, type))
    }
    for (i in seq_len(nrow(sw))) {
      DBI::dbExecute(con, "DELETE FROM coverage_summary WHERE package=? AND version=?",
                     params = list(sw$package[i], sw$version[i]))
    }
    DBI::dbAppendTable(con, "coverage_summary", sw)
  }

  .del_and_append(con, "coverage_file", .coerce_logicals(file_df))
  .del_and_append(con, "coverage_function", .coerce_logicals(func_df))
  invisible(TRUE)
}

#' Replace every stored row of one package version with a new measurement.
#'
#' Unlike upsert_coverage, file and function rows the new measurement lacks
#' are removed too. Runs in one transaction, so a failed write keeps the old
#' rows.
#'
#' @param con,summary_df,file_df,func_df As in upsert_coverage; summary_df
#'   holds exactly one row.
#' @return invisible(TRUE)
replace_coverage <- function(con, summary_df, file_df, func_df) {
  stopifnot(nrow(summary_df) == 1L)
  DBI::dbWithTransaction(con, {
    for (tbl in c("coverage_file", "coverage_function")) {
      DBI::dbExecute(con, sprintf("DELETE FROM %s WHERE package=? AND version=?", tbl),
                     params = list(summary_df$package, summary_df$version))
    }
    upsert_coverage(con, summary_df, file_df, func_df)
  })
  invisible(TRUE)
}

# Queued re-measurements (data/requeue/requeue.tsv) are logged in the shard
# database: one requeue_log row per attempt and one requeue_runs row of counts
# per run. The merge copies neither into the canonical database.

#' Every queued re-measurement attempt recorded in this database.
#' @return data.frame(run_id, package, version, covr_status, measured).
requeue_log <- function(con) {
  if (!"requeue_log" %in% DBI::dbListTables(con)) {
    return(data.frame(run_id = character(0), package = character(0),
                      version = character(0), covr_status = character(0),
                      measured = integer(0), stringsAsFactors = FALSE))
  }
  d <- DBI::dbGetQuery(con, "SELECT run_id, package, version, covr_status, measured
                             FROM requeue_log")
  d$measured <- as.integer(d$measured)
  d
}

#' Record one queued re-measurement attempt.
#' @param measured TRUE when it replaced the stored rows and wrote a raw object.
log_requeue <- function(con, run_id, package, version, status, measured,
                        reason = NA_character_) {
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS requeue_log (
    run_id TEXT, package TEXT, version TEXT, covr_status TEXT,
    measured INTEGER, fail_reason TEXT, logged_at TEXT)")
  DBI::dbAppendTable(con, "requeue_log", data.frame(
    run_id = run_id, package = package, version = version, covr_status = status,
    measured = as.integer(measured), fail_reason = as.character(reason),
    logged_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    stringsAsFactors = FALSE))
  invisible(TRUE)
}

REQUEUE_COUNTS <- c("queued", "measured", "failed", "left", "capped")

#' Per-run queue counts recorded in this database, oldest first.
requeue_runs <- function(con) {
  if (!"requeue_runs" %in% DBI::dbListTables(con)) return(NULL)
  DBI::dbGetQuery(con, sprintf("SELECT run_id, %s FROM requeue_runs ORDER BY rowid",
                               paste(REQUEUE_COUNTS, collapse = ", ")))
}

#' Store (or replace) one run's queue counts.
#' @param counts list(queued, measured, failed, left, capped).
record_requeue_run <- function(con, run_id, counts) {
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS requeue_runs (
    run_id TEXT, queued INTEGER, measured INTEGER, failed INTEGER,
    left INTEGER, capped INTEGER, updated_at TEXT)")
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "DELETE FROM requeue_runs WHERE run_id=?", params = list(run_id))
    DBI::dbAppendTable(con, "requeue_runs", data.frame(
      run_id = run_id, as.data.frame(lapply(counts[REQUEUE_COUNTS], as.integer)),
      updated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      stringsAsFactors = FALSE))
  })
  invisible(TRUE)
}

#' Queue counts for one run, summed over the shard databases.
#'
#' A shard with no row for the run did no queued work in it; its latest row
#' supplies what is still left there.
#'
#' @param shard_paths Shard database files; missing or unreadable ones are skipped.
#' @param run_id      The run to report.
#' @return list(queued, measured, failed, left, capped), or NULL when no
#'   shard has recorded any.
requeue_totals <- function(shard_paths, run_id) {
  read_runs <- function(p) {
    con <- DBI::dbConnect(RSQLite::SQLite(), p)
    on.exit(DBI::dbDisconnect(con))
    requeue_runs(con)
  }
  tot <- NULL
  for (p in shard_paths) {
    if (!file.exists(p)) next
    runs <- tryCatch(read_runs(p), error = function(e) NULL)
    if (is.null(runs) || nrow(runs) == 0L) next
    r <- if (run_id %in% runs$run_id) runs[runs$run_id == run_id, ][1, ] else {
      last <- runs[nrow(runs), ]
      last$queued <- last$left
      last$measured <- 0L
      last$failed <- 0L
      last
    }
    add <- lapply(r[REQUEUE_COUNTS], as.integer)
    tot <- if (is.null(tot)) add else Map(`+`, tot, add)
  }
  tot
}

# Raw covr object store: the serialized covr coverage object for each
# package/version is kept on disk, partitioned by package first letter, and
# bundled into per-partition tarballs for release publishing.

#' Partition key for a package's raw covr object: its lowercased first
#' letter, or "0" for anything that doesn't start with a-z (digits,
#' punctuation).
#'
#' @param package Package name.
#' @return A single-character partition key.
raw_partition <- function(package) {
  ch <- tolower(substr(package, 1, 1))
  if (grepl("[a-z]", ch)) ch else "0"
}

#' Write one package/version's serialized raw covr object to its partition.
#'
#' No-ops when raw is NULL (statuses that never produced a coverage object,
#' for example no_tests or build_fail).
#'
#' @param dir     Root directory of the raw object store (partitions are
#'   created underneath it).
#' @param package Package name.
#' @param version Package version.
#' @param raw     The raw vector to persist (from serialize(cov, NULL)), or
#'   NULL.
#' @return invisible(NULL).
write_raw_object <- function(dir, package, version, raw) {
  if (is.null(raw)) return(invisible(NULL))
  part <- file.path(dir, raw_partition(package))
  dir.create(part, showWarnings = FALSE, recursive = TRUE)
  saveRDS(raw, file.path(part, sprintf("%s_%s.rds", package, version)),
          compress = "xz")
}

#' Where write_raw_object() puts each package version's raw covr object.
raw_object_path <- function(dir, package, version) {
  file.path(dir, vapply(package, raw_partition, "", USE.NAMES = FALSE),
            sprintf("%s_%s.rds", package, version))
}

#' The release bundle each package's raw covr object belongs in: the shard's
#' covr-raw-s<i>-<partition>.tar.gz, or covr-raw-<partition>.tar.gz unsharded.
raw_bundle_for <- function(package, slice = NULL) {
  prefix <- if (is.null(slice)) "covr-raw-" else
    sprintf("covr-raw-s%d-", as.integer(slice$index))
  sprintf("%s%s.tar.gz", prefix,
          vapply(package, raw_partition, "", USE.NAMES = FALSE))
}

#' Tar each partition directory into its own covr-raw-<partition>.tar.gz,
#' so the whole store can be published and re-seeded as a set of
#' per-partition release assets rather than one growing-forever archive.
#'
#' @param dir     Root directory of the raw object store (one
#'   subdirectory per partition, as populated by write_raw_object()).
#' @param out_dir Directory to write the covr-raw-*.tar.gz files into;
#'   created if absent.
#' @return invisible(NULL).
bundle_partitions <- function(dir, out_dir, prefix = "covr-raw-") {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  for (part in list.dirs(dir, recursive = FALSE)) {
    name <- basename(part)
    tar  <- file.path(out_dir, sprintf("%s%s.tar.gz", prefix, name))
    utils::tar(tar, files = part, compression = "gzip", tar = "internal")
  }
}

# Replacing a raw bundle on the release is destructive (--clobber), so a
# rebuilt bundle may only go up when the prior copy was fetched whole and every
# object it held is still in the rebuilt one, and only when it changed.

#' Raw objects (.rds members) a bundle holds, or NULL when the file is
#' missing, differs from the size the release lists, or does not read as a
#' tarball (a transfer that broke midway leaves a short file behind).
#'
#' @param path Bundle file.
#' @param size Size in bytes the release lists for it, or NA to skip that check.
#' @return Character vector of member paths, or NULL.
bundle_members <- function(path, size = NA_real_) {
  if (!file.exists(path)) return(NULL)
  if (!is.na(size) && !isTRUE(file.size(path) == size)) return(NULL)
  m <- tryCatch(utils::untar(path, list = TRUE, tar = "internal"),
                error = function(e) NULL)
  if (is.null(m)) return(NULL)
  m[grepl("\\.rds$", m)]
}

#' MD5 of each local member file, named by its base name (NA when missing).
member_digests <- function(paths) {
  d <- unname(tools::md5sum(paths))
  stats::setNames(d, basename(paths))
}

#' This shard's raw bundles on the internal release, from a saved
#' `gh release view --json assets` listing.
#'
#' @param path   JSON file holding the listing.
#' @param prefix Bundle name prefix for this shard, e.g. "covr-raw-s1-".
#' @return Named numeric vector: asset name -> size in bytes.
shard_bundle_sizes <- function(path, prefix) {
  a <- jsonlite::fromJSON(path)$assets
  if (!is.data.frame(a) || nrow(a) == 0L) {
    return(stats::setNames(numeric(0), character(0)))
  }
  keep <- startsWith(a$name, prefix) & endsWith(a$name, ".tar.gz")
  stats::setNames(as.numeric(a$size[keep]), a$name[keep])
}

#' Download and extract this shard's prior raw bundles, failing closed.
#'
#' Bundles that do not verify (see bundle_members) are retried up to
#' `attempts` times. Only verified bundles are extracted; the rest are
#' reported as unavailable so their rebuilt copies are not uploaded over the
#' intact ones on the release.
#'
#' @param expected Named numeric vector: asset name -> size on the release.
#' @param dir      Directory to download into.
#' @param download function(names, dir) fetching those assets into dir.
#' @param exdir    Where to extract (members are relative out/raw/... paths).
#' @param attempts Download attempts per bundle.
#' @param pause    function(n) called before retry n.
#' @return list(expected, members = named list of member paths per verified
#'   bundle, digests = member_digests() of each extracted bundle,
#'   unavailable = names never fetched whole).
fetch_prior_bundles <- function(expected, dir, download, exdir = ".",
                                attempts = 3L,
                                pause = function(n) Sys.sleep(30 * n)) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  members <- list()
  pending <- names(expected)
  for (attempt in seq_len(attempts)) {
    if (length(pending) == 0L) break
    if (attempt > 1L) {
      message(sprintf("retrying %d raw bundle(s) (attempt %d of %d): %s",
                      length(pending), attempt, attempts,
                      paste(pending, collapse = " ")))
      pause(attempt - 1L)
    }
    # gh writes straight to the destination, so clear any short leftovers.
    unlink(file.path(dir, pending))
    tryCatch(download(pending, dir), error = function(e)
      message("raw bundle download failed: ", conditionMessage(e)))
    for (n in pending) {
      m <- bundle_members(file.path(dir, n), expected[[n]])
      if (!is.null(m)) members[[n]] <- m
    }
    pending <- setdiff(pending, names(members))
  }
  digests <- list()
  for (n in names(members)) {
    ok <- tryCatch({
      utils::untar(file.path(dir, n), exdir = exdir, tar = "internal")
      all(file.exists(file.path(exdir, members[[n]])))
    }, error = function(e) FALSE)
    if (ok) {
      digests[[n]] <- member_digests(file.path(exdir, members[[n]]))
    } else {
      members[[n]] <- NULL
      pending <- c(pending, n)
    }
  }
  for (n in pending) {
    message(sprintf("prior raw bundle %s could not be downloaded intact", n))
  }
  list(expected = expected, members = members, digests = digests,
       unavailable = pending)
}

#' Decide which rebuilt raw bundles may replace the copies on the release.
#'
#' A bundle is held back when its prior copy is on the release but was not
#' fetched intact, or when it lacks an object the prior copy held for a
#' package that still partitions to this shard. Objects for packages that
#' moved to another shard may be dropped. A bundle holding exactly the
#' objects its intact prior copy held, byte for byte, is skipped: replacing
#' it would only risk losing it. Needs package_partition (update.R).
#'
#' @param bundle_dir  Directory holding the rebuilt bundles.
#' @param prior       Result of fetch_prior_bundles().
#' @param shard_index This runner's partition index.
#' @param shard_count Total number of partitions.
#' @param prefix      Bundle name prefix for this shard.
#' @param exdir       Directory the bundle member paths are relative to.
#' @return data.frame(name, prior, new, dropped, left_shard, upload, held,
#'   reason); a row with neither upload nor held is skipped.
plan_raw_uploads <- function(bundle_dir, prior, shard_index, shard_count, prefix,
                             exdir = ".") {
  files <- list.files(bundle_dir, full.names = TRUE)
  files <- files[startsWith(basename(files), prefix) & endsWith(files, ".tar.gz")]
  rows <- lapply(files, function(f) {
    name <- basename(f)
    row <- function(p, nw, d, l, up, why, held = !up) data.frame(
      name = name, prior = as.integer(p), new = as.integer(nw),
      dropped = as.integer(d), left_shard = as.integer(l), upload = up,
      held = held, reason = why, stringsAsFactors = FALSE)
    new_m <- bundle_members(f)
    if (is.null(new_m)) return(row(NA, NA, NA, NA, FALSE, "rebuilt bundle is unreadable"))
    known <- name %in% names(prior$expected)
    old_m <- prior$members[[name]]
    if (name %in% prior$unavailable || (known && is.null(old_m))) {
      return(row(NA, length(new_m), NA, NA, FALSE,
                 "prior bundle on the release could not be downloaded intact"))
    }
    if (is.null(old_m)) old_m <- character(0)
    dropped <- setdiff(basename(old_m), basename(new_m))
    moved <- package_partition(sub("_.*$", "", dropped), shard_count) != shard_index
    if (any(!moved)) {
      return(row(length(old_m), length(new_m), length(dropped), sum(moved), FALSE,
                 sprintf("would drop %d object(s) for packages still in this shard",
                         sum(!moved))))
    }
    old_d <- prior$digests[[name]]
    if (known && length(dropped) == 0L && length(new_m) == length(old_m) &&
        !is.null(old_d)) {
      new_d <- member_digests(file.path(exdir, new_m))
      if (!anyNA(new_d) && identical(unname(old_d[names(new_d)]), unname(new_d))) {
        return(row(length(old_m), length(new_m), 0L, 0L, FALSE,
                   "unchanged since the prior copy", held = FALSE))
      }
    }
    row(length(old_m), length(new_m), length(dropped), sum(moved), TRUE,
        if (known) "prior objects all kept" else "new bundle")
  })
  if (length(rows) == 0L) {
    return(data.frame(name = character(0), prior = integer(0), new = integer(0),
                      dropped = integer(0), left_shard = integer(0),
                      upload = logical(0), held = logical(0),
                      reason = character(0)))
  }
  do.call(rbind, rows)
}

#' Rebuild this shard's raw bundles and choose which may be uploaded.
#'
#' Prior bundles that were unavailable at the start of the run get one more
#' fetch first; when that works their objects join the local store, so this
#' run's new objects still go up with them. Without a record of the start of
#' run fetch, nothing is uploaded.
#'
#' @param state_path Where the download step saved fetch_prior_bundles().
#' @param raw_dir    Local raw object store.
#' @param bundle_dir Where to write the rebuilt bundles.
#' @param prefix, shard_index, shard_count As in plan_raw_uploads().
#' @param download, exdir, attempts, pause As in fetch_prior_bundles().
#' @return The plan_raw_uploads() data.frame; each row is also logged.
prepare_raw_upload <- function(state_path, raw_dir, bundle_dir, prefix,
                               shard_index, shard_count, download, exdir = ".",
                               attempts = 2L,
                               pause = function(n) Sys.sleep(30 * n)) {
  prior <- if (file.exists(state_path)) readRDS(state_path) else NULL
  if (!is.null(prior) && length(prior$unavailable)) {
    again <- fetch_prior_bundles(prior$expected[prior$unavailable], dirname(state_path),
                                 download, exdir = exdir, attempts = attempts,
                                 pause = pause)
    prior$members <- c(prior$members, again$members)
    prior$digests <- c(prior$digests, again$digests)
    prior$unavailable <- again$unavailable
  }
  dir.create(bundle_dir, showWarnings = FALSE, recursive = TRUE)
  if (dir.exists(raw_dir)) bundle_partitions(raw_dir, bundle_dir, prefix = prefix)
  if (is.null(prior)) {
    message("no record of which prior raw bundles were fetched; uploading none")
    prior <- list(expected = stats::setNames(numeric(0), character(0)),
                  members = list(), unavailable = character(0))
    plan <- plan_raw_uploads(bundle_dir, prior, shard_index, shard_count, prefix,
                             exdir = exdir)
    plan$upload <- FALSE
    plan$held <- TRUE
    plan$reason <- "no record of the prior bundle fetch"
  } else {
    plan <- plan_raw_uploads(bundle_dir, prior, shard_index, shard_count, prefix,
                             exdir = exdir)
  }
  n <- function(x) ifelse(is.na(x), "?", as.character(x))
  for (i in seq_len(nrow(plan))) {
    message(sprintf("%s: prior %s, rebuilt %s, dropped %s (%s left the shard) -> %s (%s)",
                    plan$name[i], n(plan$prior[i]), n(plan$new[i]), n(plan$dropped[i]),
                    n(plan$left_shard[i]),
                    if (plan$upload[i]) "upload" else if (plan$held[i]) "HOLD" else "skip",
                    plan$reason[i]))
  }
  plan
}

#' Downloader for fetch_prior_bundles(): one `gh release download` call for
#' all the named assets of `tag`.
gh_release_downloader <- function(tag) {
  function(names, dir) {
    args <- c("release", "download", tag, "--dir", dir,
              as.vector(rbind("--pattern", names)))
    status <- system2("gh", args)
    if (!identical(as.integer(status), 0L)) stop(sprintf("gh exited %s", status))
    invisible(TRUE)
  }
}

#' Replace every stored row of many package versions at once.
#'
#' The file and function rows go in one statement per table: neither table has
#' an index, so deleting them one package version at a time would read the whole
#' table each time. Call it inside a transaction. A file or function row whose
#' version has no summary row is left out: it would replace the stored rows of a
#' version measured by another covr, under that version's old summary.
#'
#' @param con,summary_df,file_df,func_df As in upsert_coverage.
replace_versions <- function(con, summary_df, file_df, func_df) {
  keys <- unique(summary_df[c("package", "version")])
  key  <- function(d) paste(d$package, d$version, sep = "\x1f")
  own  <- function(d) if (!is.null(d)) d[key(d) %in% key(keys), , drop = FALSE]
  children <- list(coverage_file = own(file_df), coverage_function = own(func_df))
  DBI::dbExecute(con, "CREATE TEMP TABLE IF NOT EXISTS replaced (
    package TEXT, version TEXT, PRIMARY KEY (package, version)) WITHOUT ROWID")
  DBI::dbExecute(con, "DELETE FROM temp.replaced")
  DBI::dbAppendTable(con, "replaced", keys)
  for (tbl in names(children)) {
    DBI::dbExecute(con, sprintf(
      "DELETE FROM %s WHERE (package, version) IN (SELECT package, version FROM temp.replaced)",
      tbl))
    if (!is.null(children[[tbl]])) {
      DBI::dbAppendTable(con, tbl, .coerce_logicals(children[[tbl]]))
    }
  }
  upsert_coverage(con, summary_df, NULL, NULL)
}

#' Empty the counts of compiled code where nothing counted it.
#'
#' Under covr 3 the figures of a failing suite came from the traces of its R code
#' alone, and its row says 0 lines of compiled code whether the package has any or
#' not. covr 4 counts it in those runs too, and R's own packages were never
#' measured with covr 3, so their rows stay as they are. Nothing measures with
#' covr 3 any more: once these rows are changed, this finds none.
#'
#' @param con Open DBI connection.
#' @return The number of rows changed.
empty_uncounted_compiled <- function(con) {
  cols <- DBI::dbListFields(con, "coverage_summary")
  if (!all(c("covr_status", "covr_version", "compiled_lines_total") %in% cols)) return(0L)
  DBI::dbExecute(con, paste(
    "UPDATE coverage_summary SET compiled_lines_total = NULL, compiled_lines_covered = NULL",
    "WHERE covr_status = 'test_error' AND compiled_lines_total = 0",
    # As covr_major() reads them: a row that names no covr is covr 3's.
    "AND (COALESCE(covr_version, '') = '' OR covr_version LIKE '3.%')",
    if ("catalogue" %in% cols) "AND COALESCE(catalogue, '') <> 'r'"))
}

#' Merge per-shard coverage databases into one canonical database.
#'
#' Matrix runners each publish their own cran-coverage-shard-<i>.db so no
#' two writers clobber a single shared asset. A downstream merge job folds
#' them into the canonical cran-coverage.db that consumers read. Every package
#' version a shard holds replaces the canonical's as a whole: its summary, file
#' and function rows together, so a version measured again never keeps a file or
#' function row its new measurement lacks. A package appearing in two shards
#' keeps the last-written rows. Each shard is one transaction, so one that
#' cannot be merged changes nothing. At the end the counts of compiled code that
#' covr 3 never made are emptied (see empty_uncounted_compiled).
#'
#' @param shard_paths Character vector of per-shard database file paths.
#'   Missing or unreadable shards are skipped.
#' @param out_path    File path for the merged database.
#' @return Invisibly, the merged coverage_summary row count.
merge_shards <- function(shard_paths, out_path) {
  con <- open_db(out_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  for (p in shard_paths) {
    if (!file.exists(p) || summary_row_count(p) == 0L) next
    src <- DBI::dbConnect(RSQLite::SQLite(), p)
    tbls <- DBI::dbListTables(src)
    summ <- DBI::dbGetQuery(src, "SELECT * FROM coverage_summary")
    filed <- if ("coverage_file" %in% tbls)
      DBI::dbGetQuery(src, "SELECT * FROM coverage_file") else NULL
    funcd <- if ("coverage_function" %in% tbls)
      DBI::dbGetQuery(src, "SELECT * FROM coverage_function") else NULL
    DBI::dbDisconnect(src)
    DBI::dbWithTransaction(con, replace_versions(con, summ, filed, funcd))
  }
  emptied <- empty_uncounted_compiled(con)
  if (emptied > 0L) {
    message(sprintf("%d rows of covr 3 with a failing test: their compiled code was not counted, so its counts are now empty",
                    emptied))
  }
  invisible(as.integer(
    DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM coverage_summary")$n))
}

#' The condition that keeps R's own rows out of a read of coverage_summary.
#'
#' R's base packages are measured from R's sources and stored with catalogue
#' "r"; every other row is a CRAN release's. A database from before that column
#' holds no such rows, and the condition is then empty.
#'
#' @param con Open DBI connection.
#' @return A WHERE clause, or "".
cran_rows_where <- function(con) {
  has <- "coverage_summary" %in% DBI::dbListTables(con) &&
    "catalogue" %in% DBI::dbListFields(con, "coverage_summary")
  if (has) "WHERE COALESCE(catalogue, '') <> 'r'" else ""
}

#' Write what each table and column means into a finished database.
#'
#' Needs scripts/dictionary.R. A fault in the dictionary is a warning in the
#' run's log and never an error: the database then keeps the descriptions it
#' had, or none.
#'
#' @param db_path        The merged database, before it is hashed and published.
#' @param dictionary_csv The repository's dictionary.csv.
#' @return Invisibly, whether data_dictionary now holds the rows of that file.
describe_database <- function(db_path, dictionary_csv) {
  tryCatch({
    dictionary <- read_dictionary(dictionary_csv)
    con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
    on.exit(DBI::dbDisconnect(con))
    write_dictionary(con, dictionary)
    invisible(TRUE)
  }, error = function(e) {
    cat("::warning::data_dictionary not written: ", conditionMessage(e), "\n", sep = "")
    invisible(FALSE)
  })
}

# --- manifest integrity / completeness core --------------------------------
# Lets a downstream merge content-verify the canonical database it pulls
# (cran-coverage.db) and confirm the expected tables/rows are present.

#' Compute the lowercase hex SHA-256 of a file's exact on-disk bytes.
#'
#' Uses whatever the runner already provides, in preference order:
#'   1. digest  package        (if installed)
#'   2. openssl package        (if installed)
#'   3. sha256sum (coreutils)  - present on the rocker/r2u noble container
#'   4. shasum -a 256 (BSD)    - macOS/local fallback
#' No heavy dependency is declared: the merge job installs only DBI, RSQLite
#' and jsonlite, so on CI the coreutils sha256sum path is used. If a runner
#' also has digest/openssl, that path wins automatically.
#'
#' @param path Path to the file to hash.
#' @return A single lowercase 64-character hex string.
file_sha256 <- function(path) {
  if (requireNamespace("digest", quietly = TRUE)) {
    return(tolower(digest::digest(file = path, algo = "sha256")))
  }
  if (requireNamespace("openssl", quietly = TRUE)) {
    con <- file(path, open = "rb")
    on.exit(close(con), add = TRUE)
    return(tolower(as.character(openssl::sha256(con))))
  }
  sha_tool <- Sys.which("sha256sum")
  if (nzchar(sha_tool)) {
    out <- system2(sha_tool, shQuote(path), stdout = TRUE)
    return(tolower(sub("\\s.*$", "", out[1])))
  }
  shasum_tool <- Sys.which("shasum")
  if (nzchar(shasum_tool)) {
    out <- system2(shasum_tool, c("-a", "256", shQuote(path)), stdout = TRUE)
    return(tolower(sub("\\s.*$", "", out[1])))
  }
  stop("No SHA-256 backend found (need one of: digest, openssl, sha256sum, shasum)")
}

#' Honest completeness of the canonical coverage database.
#'
#' complete = the database holds the full, non-partial dataset: every package
#' in the CRAN universe has been analyzed, so none remain to collect. This
#' pipeline collects incrementally (high-download packages first), so the
#' canonical database is a partial rolling snapshot until `remaining` reaches
#' 0; complete is therefore DERIVED, never hardcoded true. An unavailable
#' universe (`remaining` NA) is treated as not-complete. Freshness is a
#' separate concern, tracked via the manifest generated_at and the db
#' fingerprint (db_sha256), not by this flag.
#'
#' @param remaining Number of packages still to collect (integer, or NA when
#'   the CRAN universe could not be determined this run).
#' @return A single TRUE/FALSE.
coverage_complete <- function(remaining) isTRUE(remaining == 0)

#' Build the integrity / completeness core describing a finalized SQLite file.
#'
#' Returns a named list of TOP-LEVEL manifest fields computed from the exact
#' on-disk bytes of `db_path` (call this only after the file is finalized):
#'   * db_filename - basename of the file
#'   * db_bytes    - byte size of the file as a double. Deliberately NOT cast
#'                   to integer: R's integer range is 32-bit and overflows to
#'                   NA (serialized as the string "NA") for files >= ~2 GiB.
#'   * db_sha256   - lowercase hex sha256 of the file's exact bytes
#'   * tables      - named list mapping each user table to its row count
#'   * complete    - passed through by the caller (see coverage_complete()):
#'                   the db holds the full, non-partial dataset. Freshness is
#'                   tracked separately via generated_at and db_sha256, not by
#'                   this flag.
#'
#' The table enumeration and row counts are read first; the connection is then
#' closed BEFORE db_bytes/db_sha256 read the raw file, so no open handle or
#' journal file skews the size or hash.
#'
#' @param db_path  Path to the finalized SQLite database.
#' @param complete Honest completeness flag (from coverage_complete()).
#' @return Named list of the integrity/completeness core fields.
summary_integrity_core <- function(db_path, complete) {
  stopifnot(file.exists(db_path))

  con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
  tables <- tryCatch({
    tbl_names <- DBI::dbGetQuery(con, "
      SELECT name FROM sqlite_master
       WHERE type = 'table' AND name NOT LIKE 'sqlite_%'
       ORDER BY name")$name

    stats::setNames(
      lapply(tbl_names, function(t) {
        DBI::dbGetQuery(con, sprintf('SELECT count(*) AS n FROM "%s"', t))$n
      }),
      tbl_names
    )
  }, finally = DBI::dbDisconnect(con))

  list(
    db_filename = basename(db_path),
    db_bytes    = file.size(db_path),
    db_sha256   = file_sha256(db_path),
    tables      = tables,
    complete    = complete
  )
}
