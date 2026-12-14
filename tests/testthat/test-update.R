test_that("run_shard upserts a fake unit result", {
  db_dir <- tempfile("run_"); dir.create(db_dir)
  io <- list(
    package_list = function() data.frame(package = "a", latest_version = "1",
                                         stringsAsFactors = FALSE),
    run = function(package, version, workdir) list(
      summary = data.frame(package = package, version = version,
                           line_pct = 42, covr_status = "ok", stringsAsFactors = FALSE),
      file = NULL, func = NULL, raw = serialize(1L, NULL))
  )
  man <- suppressMessages(run_shard(io, db_dir, shard_size = 10L))
  con <- open_db(file.path(db_dir, DB_FILENAME))
  on.exit(DBI::dbDisconnect(con))
  expect_equal(DBI::dbGetQuery(con, "SELECT line_pct FROM coverage_summary")$line_pct, 42)
  expect_equal(man$processed, 1L)
})

test_that("run_shard logs per-package progress with status and coverage", {
  db_dir <- tempfile("log_"); dir.create(db_dir)
  io <- list(
    package_list = function() data.frame(package = "ggplot2", latest_version = "3.5.0",
                                         stringsAsFactors = FALSE),
    run = function(package, version, workdir) list(
      summary = data.frame(package = package, version = version, line_pct = 88.5,
                           covr_status = "ok", stringsAsFactors = FALSE),
      file = NULL, func = NULL, raw = NULL)
  )
  msgs <- testthat::capture_messages(run_shard(io, db_dir, shard_size = 10L))
  expect_true(any(grepl("ggplot2", msgs)))   # names the package it is working on
  expect_true(any(grepl("ok", msgs)))        # reports the outcome
  expect_true(any(grepl("88.5", msgs)))       # and the coverage number
})

test_that("run_shard retries a transient failure up to the attempt cap then stops", {
  db_dir <- tempfile("retry_"); dir.create(db_dir)
  io <- list(
    package_list = function() data.frame(package = "flaky", latest_version = "1",
                                         stringsAsFactors = FALSE),
    run = function(package, version, workdir) list(
      summary = data.frame(package = package, version = version,
                           line_pct = NA_real_, covr_status = "covr_error",
                           stringsAsFactors = FALSE),
      file = NULL, func = NULL, raw = NULL)
  )
  attempts_seen <- integer(0)
  for (i in seq_len(MAX_ATTEMPTS + 2L)) {
    man <- suppressMessages(run_shard(io, db_dir, shard_size = 10L))
    con <- open_db(file.path(db_dir, DB_FILENAME))
    a <- DBI::dbGetQuery(con, "SELECT attempts FROM coverage_summary WHERE package='flaky'")$attempts
    DBI::dbDisconnect(con)
    attempts_seen <- c(attempts_seen, a)
  }
  # attempts climb 1,2,...,MAX_ATTEMPTS and then the package is no longer selected
  expect_equal(max(attempts_seen), MAX_ATTEMPTS)
  expect_equal(tail(attempts_seen, 1L), MAX_ATTEMPTS)   # capped, not still climbing
})

test_that("run_shard counts attempts on the LATEST version, not an old-version row", {
  # Regression for the attempts-inheritance bug: a package with an old
  # terminal row already recorded, whose latest version keeps failing. The
  # attempt counter must be read from the (package, latest-version) row so it
  # climbs 1,2,...,MAX_ATTEMPTS and then the package is retired. Keying the
  # prior-attempts lookup on the package NAME reads the old row's attempts (0)
  # every pass, freezing the new version's counter at 1 so it never caps and
  # the shard loop re-runs it forever.
  db_dir <- tempfile("newver_"); dir.create(db_dir)
  # Seed an old-version terminal row (ok, attempts 0), as if a prior run
  # measured version 1 before CRAN published version 2.
  con <- open_db(file.path(db_dir, DB_FILENAME))
  upsert_coverage(con, data.frame(package = "p", version = "1",
                                  covr_status = "ok", attempts = 0L,
                                  fail_reason = NA_character_,
                                  stringsAsFactors = FALSE), NULL, NULL)
  DBI::dbDisconnect(con)

  io <- list(
    package_list = function() data.frame(package = "p", latest_version = "2",
                                         stringsAsFactors = FALSE),
    run = function(package, version, workdir) list(
      summary = data.frame(package = package, version = version,
                           line_pct = NA_real_, covr_status = "build_fail",
                           fail_reason = "compilation failed for package 'p'",
                           stringsAsFactors = FALSE),
      file = NULL, func = NULL, raw = NULL)
  )
  attempts_seen <- integer(0)
  for (i in seq_len(MAX_ATTEMPTS + 2L)) {
    suppressMessages(run_shard(io, db_dir, shard_size = 10L))
    con <- open_db(file.path(db_dir, DB_FILENAME))
    a <- DBI::dbGetQuery(con,
      "SELECT attempts FROM coverage_summary WHERE package='p' AND version='2'")$attempts
    DBI::dbDisconnect(con)
    attempts_seen <- c(attempts_seen, if (length(a)) a else 0L)
  }
  # The version-2 row climbs to the cap and then the package stops being run.
  expect_equal(max(attempts_seen), MAX_ATTEMPTS)
  expect_equal(tail(attempts_seen, 1L), MAX_ATTEMPTS)
})

test_that("select_shard retries a transient 'not available' build_fail past the cap", {
  universe <- data.frame(package = c("recoverable", "genuine", "done"),
                         latest_version = "1", stringsAsFactors = FALSE)
  state <- data.frame(
    package     = c("recoverable", "genuine", "done"),
    version     = "1",
    covr_status = c("build_fail", "build_fail", "ok"),
    attempts    = c(MAX_ATTEMPTS, MAX_ATTEMPTS, 0L),   # both failures at the cap
    fail_reason = c("ERROR: dependency 'Rcpp' is not available for package 'recoverable'",
                    "compilation failed for package 'genuine'", NA_character_),
    stringsAsFactors = FALSE)
  sel <- select_shard(universe, state, 10L)
  expect_true("recoverable" %in% sel)   # transient dep-resolution -> retried past the cap
  expect_false("genuine" %in% sel)      # genuine compile failure -> stays capped
  expect_false("done" %in% sel)         # terminal ok -> never
})

test_that("select_shard still works when state carries no fail_reason column", {
  universe <- data.frame(package = "capped", latest_version = "1",
                         stringsAsFactors = FALSE)
  state <- data.frame(package = "capped", version = "1",
                      covr_status = "build_fail", attempts = MAX_ATTEMPTS,
                      stringsAsFactors = FALSE)
  expect_false("capped" %in% select_shard(universe, state, 10L))  # no reason -> capped
})

test_that("analyzed_state carries fail_reason", {
  db <- tempfile(fileext = ".db"); on.exit(unlink(db))
  con <- open_db(db); on.exit(DBI::dbDisconnect(con), add = TRUE)
  upsert_coverage(con, data.frame(package = "p", version = "1",
                                  covr_status = "build_fail",
                                  fail_reason = "dependency 'x' is not available",
                                  stringsAsFactors = FALSE), NULL, NULL)
  st <- analyzed_state(con)
  expect_true("fail_reason" %in% names(st))
  expect_match(st$fail_reason[st$package == "p"], "not available")
})

test_that("select_shard ignores a stale old-version row when the latest version is done", {
  # Reproduces the cycling bug: a package with BOTH an old and the latest
  # version recorded must not be re-selected when the latest version is terminal.
  universe <- data.frame(package = "coin", latest_version = "1.4-5",
                         stringsAsFactors = FALSE)
  state <- data.frame(
    package     = c("coin", "coin"),
    version     = c("1.4-4", "1.4-5"),   # stale old row first, latest second
    covr_status = c("ok", "ok"),
    attempts    = c(0L, 0L),
    fail_reason = NA_character_,
    stringsAsFactors = FALSE)
  expect_false("coin" %in% select_shard(universe, state, 10L))
})

test_that("select_shard still selects a package whose latest version is not yet recorded", {
  universe <- data.frame(package = "coin", latest_version = "1.4-5",
                         stringsAsFactors = FALSE)
  # only the OLD version is recorded -> the latest is still due
  state <- data.frame(package = "coin", version = "1.4-4", covr_status = "ok",
                      attempts = 0L, fail_reason = NA_character_,
                      stringsAsFactors = FALSE)
  expect_true("coin" %in% select_shard(universe, state, 10L))
})

test_that("select_shard retries when the LATEST version's row is a capped-eligible failure", {
  universe <- data.frame(package = "p", latest_version = "2",
                         stringsAsFactors = FALSE)
  state <- data.frame(package = c("p", "p"), version = c("1", "2"),
                      covr_status = c("ok", "timeout"), attempts = c(0L, 1L),
                      fail_reason = NA_character_, stringsAsFactors = FALSE)
  expect_true("p" %in% select_shard(universe, state, 10L))   # latest=timeout, under cap
})

test_that("select_shard caps transient 'not available' retries at TRANSIENT_MAX_ATTEMPTS", {
  # A dependency that lives only on Bioconductor is never in CRAN/PPM, so a
  # transient retry must not cycle it forever -- it caps at TRANSIENT_MAX.
  universe <- data.frame(package = "stuck", latest_version = "1",
                         stringsAsFactors = FALSE)
  at_cap <- data.frame(package = "stuck", version = "1", covr_status = "build_fail",
                       attempts = TRANSIENT_MAX_ATTEMPTS,
                       fail_reason = "dependency 'RBGL' is not available",
                       stringsAsFactors = FALSE)
  expect_false("stuck" %in% select_shard(universe, at_cap, 10L))
  under_cap <- transform(at_cap, attempts = TRANSIENT_MAX_ATTEMPTS - 1L)
  expect_true("stuck" %in% select_shard(universe, under_cap, 10L))
})

test_that("a crashed measurement still names its covr and R", {
  io <- list(
    package_list = function() data.frame(package = "boom", latest_version = "1",
                                         stringsAsFactors = FALSE),
    run = function(...) stop("boom"))
  out <- tempfile("out_"); on.exit(unlink(out, recursive = TRUE))
  suppressMessages(run_shard(io, out))
  con <- open_db(file.path(out, DB_FILENAME))
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  got <- DBI::dbGetQuery(con, "SELECT covr_status, covr_version, r_version FROM coverage_summary")
  expect_identical(got$covr_status, "covr_error")
  expect_identical(got$covr_version, as.character(packageVersion("covr")))
  expect_identical(got$r_version, as.character(getRversion()))
})
