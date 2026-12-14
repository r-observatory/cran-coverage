# Branch coverage, which covr 4 records when covr.branch_coverage is set, and
# the check that setting it moves no line figure (scripts/branch_check.R).

test_that("branches are counted, and no branches means no percentage", {
  skip_if(covr_major() < 4L)
  withr::local_envvar(BRANCH_COVERAGE = "true")
  pkg <- make_fixture_pkg()
  writeLines("test_that(\"u\", { expect_equal(untested(1), \"pos\") })",
             file.path(pkg, "tests", "testthat", "test-add.R"))
  s <- run_unit_dir("covfix", "1.0", pkg)$summary
  expect_equal(c(s$branch_pct, s$branches_total, s$branches_covered), c(50, 2, 1))
  f <- run_unit_dir("covfail", "1.0", make_failing_pkg())$summary
  expect_equal(f$branches_total, 0)
  expect_true(is.na(f$branch_pct))
})

test_that("a condition's error call still names the package's own function", {
  # With branches recorded covr evaluates each condition inside covr:::branch(),
  # so an error raised there names that as its caller. rlang 1.3.0's tests fail.
  pkg <- make_fixture_pkg()
  cat("check <- function(x) stop(simpleError('bad', sys.call(-1)))",
      "outer <- function(x) if (check(x)) 1 else 2", "",
      file = file.path(pkg, "R", "check.R"), sep = "\n")
  writeLines(c("test_that(\"call\", {",
               "  e <- tryCatch(covfix:::outer(1), error = identity)",
               "  expect_identical(conditionCall(e)[[1]], quote(covfix:::outer))",
               "})"), file.path(pkg, "tests", "testthat", "test-call.R"))
  expect_identical(run_unit_dir("covfix", "1.0", pkg)$summary$covr_status, "ok")
})

test_that("no branch columns are written unless branches are recorded", {
  s <- run_unit_dir("covfix", "1.0", make_fixture_pkg())$summary
  expect_false(any(grepl("branch", names(s))))
})

test_that("branch_verdict blames the option only when two runs without it agree", {
  a <- list(line_pct = 50, lines_total = 2, lines_covered = 1)
  b <- list(line_pct = 0, lines_total = 2, lines_covered = 0)
  expect_identical(branch_verdict(a, a, a), "same")
  expect_identical(branch_verdict(a, b, b), "unstable")
  expect_identical(branch_verdict(a, b, a), "differs")
  none <- list(line_pct = NA_real_, lines_total = NULL, lines_covered = NULL)
  expect_identical(branch_verdict(none, none, none), "same")    # fails alike each time
  expect_identical(branch_verdict(a, none, a), "differs")
})

test_that("pick_branch_sample takes popular packages that measured quickly", {
  s <- data.frame(
    package     = c("slow", "quick", "quick", "failed", "unranked", "next"),
    version     = c("1",    "1.9",   "1.10",  "1",      "1",        "1"),
    covr_status = c("ok",   "ok",    "ok",    "test_error", "ok",   "ok"),
    run_seconds = c(500,    200,     20,      10,       10,         120),
    stringsAsFactors = FALSE)
  rank <- c("slow", "quick", "failed", "next")
  expect_identical(pick_branch_sample(s, rank), c("quick", "next"))
  expect_identical(pick_branch_sample(s, rank, n = 1L), "quick")
})
