make_fixture_pkg <- function() {
  d <- tempfile("cov_"); dir.create(file.path(d, "R"), recursive = TRUE)
  dir.create(file.path(d, "tests", "testthat"), recursive = TRUE)
  writeLines(c("Package: covfix","Version: 1.0","Title: t","Description: t.",
               "License: MIT","Suggests: testthat"), file.path(d, "DESCRIPTION"))
  writeLines(c("export(add)","export(untested)"), file.path(d, "NAMESPACE"))
  writeLines(c("add <- function(a, b) a + b",
               "untested <- function(x) if (x > 0) \"pos\" else \"neg\""),
             file.path(d, "R", "f.R"))
  writeLines("library(testthat); library(covfix); test_check(\"covfix\")",
             file.path(d, "tests", "testthat.R"))
  writeLines("test_that(\"add\", { expect_equal(add(1,2), 3) })",
             file.path(d, "tests", "testthat", "test-add.R"))
  d
}

#' A package whose test suite fails: add() returns a+b, but the test asserts
#' the wrong value. Used to check that a failing test run is classified
#' honestly (covr_status "test_error", tests_passed FALSE) instead of "ok".
make_failing_pkg <- function() {
  d <- tempfile("covfail_"); dir.create(file.path(d, "R"), recursive = TRUE)
  dir.create(file.path(d, "tests", "testthat"), recursive = TRUE)
  writeLines(c("Package: covfail","Version: 1.0","Title: t","Description: t.",
               "License: MIT","Suggests: testthat"), file.path(d, "DESCRIPTION"))
  writeLines("export(add)", file.path(d, "NAMESPACE"))
  writeLines("add <- function(a, b) a + b", file.path(d, "R", "f.R"))
  writeLines("library(testthat); library(covfail); test_check(\"covfail\")",
             file.path(d, "tests", "testthat.R"))
  writeLines("test_that(\"add\", { expect_equal(add(1,2), 999) })",
             file.path(d, "tests", "testthat", "test-add.R"))
  d
}

#' A package that fails to INSTALL: its R source has a syntax error, so
#' `R CMD INSTALL` (and covr's instrumented install) fails during parse/
#' lazy-load. Used to check that a build failure carries the real install
#' error rather than covr's generic "Package installation did not succeed."
make_broken_pkg <- function() {
  d <- tempfile("covbroken_"); dir.create(file.path(d, "R"), recursive = TRUE)
  writeLines(c("Package: covbroken", "Version: 1.0", "Title: t", "Description: t.",
               "License: MIT"), file.path(d, "DESCRIPTION"))
  writeLines("export(add)", file.path(d, "NAMESPACE"))
  writeLines("add <- function(a, b) { a + b", file.path(d, "R", "f.R"))  # unbalanced brace
  d
}

#' A package whose test never returns (it sleeps far longer than any
#' per-unit timeout used in tests, and could not be interrupted by a
#' cooperative R-evaluator timeout like R.utils::withTimeout, since covr
#' runs it via system()/system2()). Used to check that a hung unit is
#' recorded as covr_status "timeout", killed near the timeout deadline,
#' rather than blocking the runner until the sleep itself finishes.
make_hanging_pkg <- function() {
  d <- tempfile("covhang_"); dir.create(file.path(d, "R"), recursive = TRUE)
  dir.create(file.path(d, "tests", "testthat"), recursive = TRUE)
  writeLines(c("Package: covhang","Version: 1.0","Title: t","Description: t.",
               "License: MIT","Suggests: testthat"), file.path(d, "DESCRIPTION"))
  writeLines("export(add)", file.path(d, "NAMESPACE"))
  writeLines("add <- function(a, b) a + b", file.path(d, "R", "f.R"))
  writeLines("library(testthat); library(covhang); test_check(\"covhang\")",
             file.path(d, "tests", "testthat.R"))
  writeLines(c("test_that(\"hangs\", {", "  Sys.sleep(120)",
               "  expect_equal(add(1, 2), 3)", "})"),
             file.path(d, "tests", "testthat", "test-add.R"))
  d
}

#' A package with two functions on one line, only one of them tested. covr 4
#' tallies a line once for each function on it but counts it once in its own
#' percentages, so the line counts must too.
make_shared_line_pkg <- function() {
  d <- tempfile("covshare_"); dir.create(file.path(d, "R"), recursive = TRUE)
  dir.create(file.path(d, "tests", "testthat"), recursive = TRUE)
  writeLines(c("Package: covshare","Version: 1.0","Title: t","Description: t.",
               "License: MIT","Suggests: testthat"), file.path(d, "DESCRIPTION"))
  writeLines(c("export(add)", "export(two)"), file.path(d, "NAMESPACE"))
  writeLines("add <- function(a, b) a + b; two <- function(x) x + 1",
             file.path(d, "R", "f.R"))
  writeLines("library(testthat); library(covshare); test_check(\"covshare\")",
             file.path(d, "tests", "testthat.R"))
  writeLines("test_that(\"add\", { expect_equal(add(1,2), 3) })",
             file.path(d, "tests", "testthat", "test-add.R"))
  d
}

#' A coverage database of package versions and the covr that measured each. The
#' first one gets a file row and a function row for each of `files`.
cov_db <- function(package, version, covr, status = "ok", files = character(0)) {
  p <- tempfile(fileext = ".db"); con <- open_db(p); on.exit(DBI::dbDisconnect(con))
  rows <- if (length(files)) {
    data.frame(package = package[1], version = version[1], file = files,
               lines_total = 2, lines_covered = 1, coverage_pct = 50)
  }
  upsert_coverage(con,
    data.frame(package = package, version = version, covr_status = status,
               covr_version = covr, stringsAsFactors = FALSE),
    rows, if (length(files)) cbind(rows, label = "f"))
  p
}

#' File and function rows a database holds for one package version.
child_rows <- function(path, package, version) {
  con <- open_db(path); on.exit(DBI::dbDisconnect(con))
  vapply(c("coverage_file", "coverage_function"), function(t) as.integer(DBI::dbGetQuery(con,
    sprintf("SELECT COUNT(*) n FROM %s WHERE package=? AND version=?", t),
    params = list(package, version))$n), 1L, USE.NAMES = FALSE)
}

# A package whose .onLoad fails in the test process, so no R line of it runs
# there; with `compiled`, loading it (at install and in the tests) runs a C line.
make_onload_fail_pkg <- function(compiled = FALSE) {
  d <- tempfile("covload_"); dir.create(file.path(d, "R"), recursive = TRUE)
  dir.create(file.path(d, "tests"))
  writeLines(c("Package: covload", "Version: 1.0", "Title: t", "Description: t.",
               "License: MIT"), file.path(d, "DESCRIPTION"))
  writeLines(c(if (compiled) "useDynLib(covload)", "export(add)"), file.path(d, "NAMESPACE"))
  writeLines(c("add <- function(a, b) a + b",
               ".onLoad <- function(lib, pkg) if (nzchar(Sys.getenv('COVLOAD_FAIL'))) stop('boom')"),
             file.path(d, "R", "f.R"))
  if (compiled) {
    dir.create(file.path(d, "src"))
    writeLines(c("#include <R_ext/Rdynload.h>", "void R_init_covload(DllInfo *dll) {",
                 "  R_useDynamicSymbols(dll, TRUE);", "}"), file.path(d, "src", "init.c"))
  }
  writeLines(c("Sys.setenv(COVLOAD_FAIL = '1')", "library(covload)", "add(1, 2)"),
             file.path(d, "tests", "run.R"))
  d
}

#' A package whose only test runs its code, then is killed before R exits, so
#' covr never gets the coverage.
make_killed_pkg <- function(compiled = FALSE) {
  d <- tempfile("covkill_"); dir.create(file.path(d, "R"), recursive = TRUE)
  dir.create(file.path(d, "tests"))
  writeLines(c("Package: covkill", "Version: 1.0", "Title: t", "Description: t.",
               "License: MIT"), file.path(d, "DESCRIPTION"))
  writeLines("export(add)", file.path(d, "NAMESPACE"))
  writeLines("add <- function(a, b) a + b", file.path(d, "R", "f.R"))
  if (compiled) {     # installing it loads it, which runs the C line below
    dir.create(file.path(d, "src"))
    writeLines("useDynLib(covkill)", file.path(d, "NAMESPACE"))
    cat("export(add)\n", file = file.path(d, "NAMESPACE"), append = TRUE)
    writeLines(c("#include <R_ext/Rdynload.h>", "void R_init_covkill(DllInfo *dll) {",
                 "  R_useDynamicSymbols(dll, TRUE);", "}"), file.path(d, "src", "init.c"))
  }
  writeLines("library(covkill); add(1, 2); tools::pskill(Sys.getpid(), 9L)",
             file.path(d, "tests", "run.R"))
  d
}

#' A package whose tests run its code, print a byte that is not valid UTF-8
#' (as rcmdcheck 1.4.0 does) and then fail.
make_bad_byte_pkg <- function() {
  d <- tempfile("covbyte_"); dir.create(file.path(d, "R"), recursive = TRUE)
  dir.create(file.path(d, "tests"))
  writeLines(c("Package: covbyte","Version: 1.0","Title: t","Description: t.",
               "License: MIT"), file.path(d, "DESCRIPTION"))
  writeLines("export(add)", file.path(d, "NAMESPACE"))
  writeLines("add <- function(a, b) a + b", file.path(d, "R", "f.R"))
  writeLines(c("library(covbyte); stopifnot(add(1, 2) == 3)",
               "cat(rawToChar(as.raw(c(0x63, 0x61, 0x66, 0xe9))), \"\\n\")",
               "stop(\"failed\")"),
             file.path(d, "tests", "byte.R"))
  d
}

#' A coverage database holding the frame's rows, written by upsert_coverage(), at a temp path
#' that is removed when the calling test ends.
shard_with <- function(df) {
  path <- withr::local_tempfile(fileext = ".db", .local_envir = parent.frame())
  con <- open_db(path)
  on.exit(DBI::dbDisconnect(con))
  upsert_coverage(con, df, NULL, NULL)
  path
}
