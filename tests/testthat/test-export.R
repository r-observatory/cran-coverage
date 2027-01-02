test_that("upsert creates tables, grows schema, and replaces per package-version", {
  db <- tempfile(fileext = ".db"); on.exit(unlink(db))
  con <- open_db(db); on.exit(DBI::dbDisconnect(con), add = TRUE)
  s1 <- data.frame(package = "a", version = "1", line_pct = 50, covr_status = "ok",
                   stringsAsFactors = FALSE)
  f1 <- data.frame(package = "a", version = "1", file = "R/x.R",
                   lines_total = 2, lines_covered = 1, coverage_pct = 50)
  fn1 <- data.frame(package = "a", version = "1", file = "R/x.R", label = "g",
                    lines_total = 2, lines_covered = 1, coverage_pct = 50)
  upsert_coverage(con, s1, f1, fn1)
  expect_equal(DBI::dbGetQuery(con, "SELECT line_pct FROM coverage_summary")$line_pct, 50)

  # new column appears on a later shard
  s2 <- data.frame(package = "b", version = "2", line_pct = 80, covr_status = "ok",
                   expr_pct = 79, stringsAsFactors = FALSE)
  upsert_coverage(con, s2, NULL, NULL)
  expect_true("expr_pct" %in% DBI::dbListFields(con, "coverage_summary"))

  # replace a's row
  s1b <- data.frame(package = "a", version = "1", line_pct = 99, covr_status = "ok")
  upsert_coverage(con, s1b, NULL, NULL)
  got <- DBI::dbGetQuery(con, "SELECT line_pct FROM coverage_summary WHERE package='a'")
  expect_equal(got$line_pct, 99)

  av <- analyzed_versions(con)
  expect_identical(unname(av[["a"]]), "1")
})

test_that("summary_row_count reports rows, and 0 for absent/empty/corrupt files", {
  expect_equal(summary_row_count(tempfile()), 0L)          # no file
  empty <- tempfile(fileext = ".db"); on.exit(unlink(empty), add = TRUE)
  con <- open_db(empty); DBI::dbDisconnect(con)            # child tables only
  expect_equal(summary_row_count(empty), 0L)               # no coverage_summary
  db <- tempfile(fileext = ".db"); on.exit(unlink(db), add = TRUE)
  con <- open_db(db)
  upsert_coverage(con, data.frame(package = c("a", "b"), version = c("1", "1"),
                                  covr_status = "ok", stringsAsFactors = FALSE),
                  NULL, NULL)
  DBI::dbDisconnect(con)
  expect_equal(summary_row_count(db), 2L)
  bogus <- tempfile(fileext = ".db"); on.exit(unlink(bogus), add = TRUE)
  writeLines("not a database", bogus)
  expect_equal(summary_row_count(bogus), 0L)
})

test_that("analyzed_state returns version, status and attempts, defaulting attempts", {
  db <- tempfile(fileext = ".db"); on.exit(unlink(db))
  con <- open_db(db); on.exit(DBI::dbDisconnect(con), add = TRUE)
  # a DB written before the attempts column existed
  upsert_coverage(con, data.frame(package = "old", version = "1",
                                  covr_status = "covr_error", stringsAsFactors = FALSE),
                  NULL, NULL)
  st <- analyzed_state(con)
  expect_equal(st$covr_status[st$package == "old"], "covr_error")
  expect_equal(st$attempts[st$package == "old"], 0L)       # NA/missing -> 0
  # empty DB -> zero-row frame with the expected columns
  db2 <- tempfile(fileext = ".db"); on.exit(unlink(db2), add = TRUE)
  con2 <- open_db(db2); on.exit(DBI::dbDisconnect(con2), add = TRUE)
  st2 <- analyzed_state(con2)
  expect_equal(nrow(st2), 0L)
  expect_true(all(c("package", "version", "covr_status", "attempts") %in% names(st2)))
})

test_that("merge_shards unions per-shard databases into one", {
  mk <- function(pkgs) {
    p <- tempfile(fileext = ".db")
    con <- open_db(p)
    upsert_coverage(con,
      data.frame(package = pkgs, version = "1", covr_status = "ok",
                 line_pct = 50, stringsAsFactors = FALSE),
      data.frame(package = pkgs, version = "1", file = "R/x.R",
                 lines_total = 2, lines_covered = 1, coverage_pct = 50),
      NULL)
    DBI::dbDisconnect(con)
    p
  }
  s1 <- mk(c("a", "b")); s2 <- mk(c("c", "d"))
  on.exit(unlink(c(s1, s2)))
  out <- tempfile(fileext = ".db"); on.exit(unlink(out), add = TRUE)
  merge_shards(c(s1, s2), out)
  con <- open_db(out); on.exit(DBI::dbDisconnect(con), add = TRUE)
  got <- DBI::dbGetQuery(con, "SELECT package FROM coverage_summary ORDER BY package")
  expect_equal(got$package, c("a", "b", "c", "d"))
  expect_equal(summary_row_count(out), 4L)
  fcount <- DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM coverage_file")$n
  expect_equal(fcount, 4L)
})

test_that("merge_shards upserts onto an existing database (monotonic merge)", {
  base <- tempfile(fileext = ".db"); on.exit(unlink(base), add = TRUE)
  con <- open_db(base)
  upsert_coverage(con, data.frame(package = c("stuck", "keep"), version = "1",
                                  covr_status = c("build_fail", "ok"),
                                  line_pct = c(NA, 60), stringsAsFactors = FALSE),
                  NULL, NULL)
  DBI::dbDisconnect(con)
  # a shard that recovers 'stuck' and adds 'new', but does not carry 'keep'
  shard <- tempfile(fileext = ".db"); on.exit(unlink(shard), add = TRUE)
  con <- open_db(shard)
  upsert_coverage(con, data.frame(package = c("stuck", "new"), version = "1",
                                  covr_status = "ok", line_pct = c(90, 70),
                                  stringsAsFactors = FALSE), NULL, NULL)
  DBI::dbDisconnect(con)
  # merge the shard ONTO a copy of the base: recoveries apply, nothing drops
  out <- tempfile(fileext = ".db"); on.exit(unlink(out), add = TRUE)
  file.copy(base, out)
  n <- merge_shards(shard, out)
  con <- open_db(out); on.exit(DBI::dbDisconnect(con), add = TRUE)
  got <- DBI::dbGetQuery(con, "SELECT package, covr_status FROM coverage_summary")
  st  <- stats::setNames(got$covr_status, got$package)
  expect_equal(unname(st[["stuck"]]), "ok")   # recovered (row updated)
  expect_equal(unname(st[["keep"]]),  "ok")   # preserved (shard lacked it)
  expect_true("new" %in% got$package)         # added
  expect_equal(n, 3L)                         # never drops rows below the base
})

test_that("bundle_partitions honours a custom asset-name prefix", {
  root <- tempfile("raw_"); dir.create(file.path(root, "a"), recursive = TRUE)
  saveRDS(1L, file.path(root, "a", "aaa_1.rds"))
  outd <- tempfile("bundle_"); on.exit(unlink(c(root, outd), recursive = TRUE))
  bundle_partitions(root, outd, prefix = "covr-raw-s2-")
  expect_true(file.exists(file.path(outd, "covr-raw-s2-a.tar.gz")))
})

test_that("a version that lost its coverage keeps no old file or function rows", {
  out <- cov_db("a", "2", "3.6.5", files = c("R/x.R", "R/y.R"))
  merge_shards(cov_db("a", "1", "3.6.5", files = "R/x.R"), out)
  merge_shards(cov_db("a", "2", "4.1.0", status = "timeout"), out)
  expect_equal(child_rows(out, "a", "2"), c(0L, 0L))
  expect_equal(child_rows(out, "a", "1"), c(1L, 1L))   # the older release keeps its rows
  expect_equal(summary_row_count(out), 2L)
})

test_that("file and function rows a shard holds without their summary are not merged", {
  out <- cov_db("a", "1", "3.6.5", files = "R/old.R")
  shard <- cov_db(c("a", "b"), c("1", "1"), "4.1.0", files = "R/new.R")
  con <- open_db(shard)
  DBI::dbExecute(con, "DELETE FROM coverage_summary WHERE package = 'a'")
  DBI::dbDisconnect(con)
  merge_shards(shard, out)
  con <- open_db(out); on.exit(DBI::dbDisconnect(con))
  for (tbl in c("coverage_file", "coverage_function")) {
    expect_equal(DBI::dbGetQuery(con, sprintf("SELECT file FROM %s WHERE package = 'a'", tbl))$file, "R/old.R")
  }
  expect_equal(DBI::dbGetQuery(con, "SELECT covr_version FROM coverage_summary WHERE package = 'a'")$covr_version, "3.6.5")
  expect_equal(summary_row_count(out), 2L)
})

test_that("a shard that cannot be merged leaves the database as it was", {
  out <- cov_db("a", "1", "3.6.5", files = "R/x.R")
  bad <- cov_db("a", "1", "4.1.0", files = "R/x.R")
  con <- open_db(bad)
  DBI::dbExecute(con, "ALTER TABLE coverage_function ADD COLUMN surprise TEXT")
  DBI::dbDisconnect(con)
  expect_error(merge_shards(bad, out))
  expect_equal(child_rows(out, "a", "1"), c(1L, 1L))
  con <- open_db(out); on.exit(DBI::dbDisconnect(con))
  expect_equal(DBI::dbGetQuery(con, "SELECT covr_version FROM coverage_summary")$covr_version, "3.6.5")
})

test_that("CRAN shards with no catalogue column and the base shard merge in either order", {
  cran <- shard_with(data.frame(package = "aa", version = "1.0", line_pct = 50))
  base <- shard_with(data.frame(package = "stats", version = "4.6.2", line_pct = 70, catalogue = "r",
                                functions_not_measured = 2L))
  for (order in list(c(cran, base), c(base, cran))) {
    out <- withr::local_tempfile(fileext = ".db")
    expect_identical(merge_shards(order, out), 2L)
    con <- open_db(out)
    expect_identical(DBI::dbGetQuery(con, sprintf("SELECT package FROM coverage_summary %s", cran_rows_where(con)))$package, "aa")
    DBI::dbDisconnect(con)
  }
})

test_that("with no catalogue column every row is CRAN's", {
  con <- open_db(shard_with(data.frame(package = "aa", version = "1.0")))
  on.exit(DBI::dbDisconnect(con))
  expect_identical(cran_rows_where(con), "")
})

# covr 3 gave the coverage of a failing suite from the traces of its R code alone.
.failing_suites <- function() {
  data.frame(
    package = c("failed", "unnamed", "passed", "compiled", "failed4", "stats"), version = "1.0",
    covr_status = c("test_error", "test_error", "ok", "ok", "test_error", "test_error"),
    covr_version = c("3.6.5", NA, "3.6.5", "3.6.5", "4.1.0", "3.6.5"), line_pct = 40, lines_total = 10L,
    compiled_line_pct = c(NA, NA, NA, 50, NA, NA), compiled_lines_total = c(0L, 0L, 0L, 8L, 0L, 0L),
    compiled_lines_covered = c(0L, 0L, 0L, 4L, 0L, 0L), catalogue = c(NA, NA, NA, NA, NA, "r"))
}

test_that("the merge empties the counts of compiled code that covr 3 did not count, and nothing else", {
  out <- shard_with(.failing_suites())
  expect_message(n <- merge_shards(cov_db("new", "1.0", "4.1.0"), out), "2 rows of covr 3")
  expect_identical(n, 7L)
  want <- .failing_suites()
  want[1:2, c("compiled_lines_total", "compiled_lines_covered")] <- NA
  got <- function() from_db(out, "SELECT * FROM coverage_summary WHERE package <> 'new'")[names(want)]
  expect_equal(got(), want)

  # Once is enough: the next merge finds none.
  expect_no_message(merge_shards(cov_db("new", "1.0", "4.1.0"), out))
  expect_equal(got(), want)
})

# What only R's own packages have: how much of their compiled code and of their R code R's examples ran.
.r_columns <- c(compiled_examples_covered = "INTEGER", compiled_examples_pct = "REAL", compiled_either_covered = "INTEGER",
                compiled_either_pct = "REAL", example_pages = "INTEGER", example_pages_ok = "INTEGER",
                lines_examples_covered = "INTEGER", lines_either_covered = "INTEGER")

#' The types of those columns in the coverage_summary at `path`, by name.
r_columns_of <- function(path) {
  columns <- from_db(path, "PRAGMA table_info(coverage_summary)")
  stats::setNames(columns$type, columns$name)[names(.r_columns)]
}

#' A coverage database with the rows `df`, from before those columns.
db_before <- function(df, envir = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".db", .local_envir = envir)
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbWriteTable(con, "coverage_summary", df)
  path
}

test_that("a new table has the columns of R's own packages, and they are empty for a CRAN package", {
  path <- shard_with(data.frame(package = "aa", version = "1.0", line_pct = 50))
  expect_identical(r_columns_of(path), .r_columns)
  expect_true(all(is.na(from_db(path, "SELECT * FROM coverage_summary")[names(.r_columns)])))
})

test_that("a public database and shards from before those columns go on, with the columns empty", {
  cran <- data.frame(package = "aa", version = "1.0", line_pct = 50, compiled_lines_total = 8L, catalogue = NA_character_)
  stats <- function(version) data.frame(package = "stats", version = version, line_pct = 70, compiled_lines_total = 10L, catalogue = "r")
  out <- db_before(rbind(cran, stats("4.5.3")))
  given <- data.frame(stats("4.6.2"), compiled_examples_covered = 6L, compiled_examples_pct = 60, compiled_either_covered = 9L,
                      compiled_either_pct = 90, example_pages = 3L, example_pages_ok = 2L, lines_examples_covered = 4L, lines_either_covered = 7L)
  expect_identical(merge_shards(c(db_before(stats("4.5.2")), shard_with(given)), out), 4L)
  expect_identical(r_columns_of(out), .r_columns)
  got <- from_db(out, "SELECT * FROM coverage_summary ORDER BY package, version")
  expect_equal(got[names(cran)], rbind(cran, stats("4.5.2"), stats("4.5.3"), stats("4.6.2")))
  expect_true(all(is.na(got[1:3, names(.r_columns)])))
  expect_equal(as.list(got[4, names(given)]), as.list(given))
})

test_that("a public database gets those columns also when no shard has a row", {
  out <- db_before(data.frame(package = "aa", version = "1.0", line_pct = 50))
  expect_identical(merge_shards(character(), out), 1L)
  expect_identical(r_columns_of(out), .r_columns)
})
