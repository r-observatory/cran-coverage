test_that("run_unit classifies a package with no tests as no_tests", {
  d <- tempfile("nt_"); dir.create(file.path(d, "R"), recursive = TRUE)
  writeLines(c("Package: notest","Version: 1.0","Title: t","Description: t.",
               "License: MIT"), file.path(d, "DESCRIPTION"))
  writeLines("export(f)", file.path(d, "NAMESPACE"))
  writeLines("f <- function() 1", file.path(d, "R", "f.R"))
  res <- run_unit_dir("notest", "1.0", d)   # run_unit_dir over a local dir; run_unit delegates to it in production
  expect_identical(res$summary$covr_status, "no_tests")
  expect_true(is.na(res$summary$line_pct))
})

test_that("run_unit_dir produces ok coverage on the fixture", {
  skip_if_not_installed("covr"); skip_if_not_installed("testthat")
  pkg <- make_fixture_pkg()               # defined in helper-fixture.R
  res <- run_unit_dir("covfix", "1.0", pkg)
  expect_identical(res$summary$covr_status, "ok")
  expect_equal(res$summary$line_pct, 50)
  expect_true(res$summary$tests_passed)
  expect_true(is.raw(res$raw))
})

test_that("run_unit_dir classifies a failing test suite as test_error, not ok", {
  skip_if_not_installed("covr"); skip_if_not_installed("testthat")
  pkg <- make_failing_pkg()               # defined in helper-fixture.R
  res <- run_unit_dir("covfail", "1.0", pkg)
  expect_identical(res$summary$covr_status, "test_error")
  expect_false(res$summary$tests_passed)
  expect_true(is.character(res$summary$fail_reason))
  expect_true(nzchar(res$summary$fail_reason))
  expect_false(is.na(res$summary$line_pct))
})

test_that("run_unit_dir classifies a hanging test suite as timeout, killed near the deadline, not a deadlock", {
  skip_if_not_installed("covr"); skip_if_not_installed("testthat")
  skip_if_not_installed("callr")
  pkg <- make_hanging_pkg()               # defined in helper-fixture.R; sleeps 120s
  timeout_s <- 5
  elapsed <- system.time(
    res <- run_unit_dir("covhang", "1.0", pkg, timeout_s = timeout_s)
  )[["elapsed"]]
  expect_identical(res$summary$covr_status, "timeout")
  expect_false(res$summary$tests_passed)
  expect_true(is.character(res$summary$fail_reason))
  expect_true(nzchar(res$summary$fail_reason))
  expect_true(is.na(res$summary$line_pct))
  expect_null(res$raw)
  # Proves the subprocess was actually killed near the timeout deadline,
  # not waited out until the fixture's 120s sleep completed: a cooperative
  # timeout (R.utils::withTimeout/setTimeLimit) cannot interrupt covr's
  # shelled-out test run, so this elapsed-time bound is what the prior
  # (broken) fix lacked and could not have passed.
  expect_lt(elapsed, timeout_s + 20)
})

test_that("a failing suite keeps its coverage and says which test failed", {
  res <- run_unit_dir("covfail", "1.0", make_failing_pkg())
  expect_identical(res$summary$covr_status, "test_error")
  expect_equal(res$summary$line_pct, 100)
  expect_true(is.raw(res$raw))
  expect_match(res$summary$fail_reason, "Expected `add(1, 2)` to equal 999", fixed = TRUE)
  expect_false(grepl("covr_lib_", res$summary$fail_reason))
  expect_lte(nchar(res$summary$fail_reason), 300L)
})

test_that("a byte that is not valid UTF-8 in a test's output is kept as its code", {
  # rcmdcheck 1.4.0 prints one, and nchar() stops at it.
  w <- list(file = "/tmp/x/testthat.Rout.fail", output = c("caf\xe9 failed", "Execution halted"))
  expect_identical(.failure_reason(w),
                   "Failure in `testthat.Rout.fail`\ncaf<e9> failed\nExecution halted")
  unreadable <- simpleWarning("bad trace caf\xe9")
  expect_identical(.covr_failure(list(unreadable))$fail_reason, "bad trace caf<e9>")
})

test_that("a failing suite that prints a byte that is not valid UTF-8 keeps its coverage", {
  res <- run_unit_dir("covbyte", "1.0", make_bad_byte_pkg())
  expect_identical(res$summary$covr_status, "test_error")
  expect_equal(res$summary$line_pct, 100)
  expect_true(is.raw(res$raw))
  expect_true(validUTF8(res$summary$fail_reason))
  expect_match(res$summary$fail_reason, "caf<e9>", fixed = TRUE)
})

test_that("a failure covr could not report, with no output left to read, is covr's error", {
  e <- simpleError("invalid multibyte string, element 3")
  expect_identical(.covr_failure(.failed_outputs(tempfile("none_"), e)),
                   list(status = "covr_error", fail_reason = "invalid multibyte string, element 3"))
})

test_that("bytes R rejects are kept as codes, even where iconv lets them through", {
  # CopernicusDataspace 0.0.5 prints binary data: a lead byte past U+10FFFF and
  # an encoded surrogate, which iconv passes and trimws() stops at.
  odd <- rawToChar(as.raw(c(0x4c, 0xf7, 0xa4, 0x94, 0x80, 0x20, 0xed, 0xaa, 0xb2, 0x21)))
  w <- list(file = "/tmp/x/testthat.Rout.fail", output = c(odd, "Execution halted"))
  expect_identical(.failure_reason(w),
                   "Failure in `testthat.Rout.fail`\nL<f7><a4><94><80> <ed><aa><b2>!\nExecution halted")
  expect_true(all(validUTF8(.valid_text(c(odd, "caf\u00e9", NA)))))
  expect_identical(.valid_text(c("caf\u00e9", NA)), c("caf\u00e9", NA))
})

test_that(".failure_reason keeps whole lines from the end, within the limit", {
  w <- list(file = "/tmp/covr_lib_1/pkg/pkg-tests/testthat.Rout.fail",
            output = c(strrep("x", 400), "second", "last"))
  expect_identical(.failure_reason(w), "Failure in `testthat.Rout.fail`\nsecond\nlast")
  long <- list(file = "a.Rout.fail", output = strrep("y", 400))
  expect_identical(nchar(.failure_reason(long)), 300L)          # one long line is cut
  expect_match(.failure_reason(long), "y$")
  none <- list(file = "a.Rout.fail", output = character(0))
  expect_identical(.failure_reason(none), "Failure in `a.Rout.fail`")
})

test_that("covr's warnings are sorted into failing tests and covr's own trouble", {
  warn <- function(file, msg = "m") structure(
    list(message = msg, call = NULL, file = file, output = "last line"),
    class = c("covr_warning", "warning", "condition"))
  expect_null(.covr_failure(list()))
  # covr looks for files ending in "fail", so a package named covfail has a
  # second match that is no test's output.
  got <- .covr_failure(list(warn("/lib/covfail/R/covfail"), warn("/lib/covfail-tests/testthat.Rout.fail")))
  expect_identical(got, list(status = "test_error",
                             fail_reason = "Failure in `testthat.Rout.fail`\nlast line"))
  # A trace file covr could not read: nothing says a test failed, and the
  # coverage is incomplete, so it is covr's error and is tried again.
  got <- .covr_failure(list(warn(NULL, "Can't read coverage trace file 'x'.")))
  expect_identical(got, list(status = "covr_error",
                             fail_reason = "Can't read coverage trace file 'x'."))
})

test_that("a trace covr could not read is covr's error, even beside a failing test", {
  warn <- function(file, msg = "m") structure(
    list(message = msg, call = NULL, file = file, output = "last line"),
    class = c("covr_warning", "warning", "condition"))
  # covr says the coverage "will be incomplete", so the failing test's figure
  # would be too low; it is tried again instead.
  got <- .covr_failure(list(warn("/lib/x-tests/testthat.Rout.fail"),
                            warn(NULL, "Can't read coverage trace file 'x'.")))
  expect_identical(got, list(status = "covr_error",
                             fail_reason = "Can't read coverage trace file 'x'."))
})

test_that("a test process that is killed leaves no figure, not a false 0%", {
  skip_if_not_installed("covr"); skip_if_not_installed("callr")
  r <- run_unit_dir("covkill", "1.0", make_killed_pkg())
  expect_equal(r$summary$covr_status, "test_error")
  expect_true(is.null(r$summary$line_pct) || is.na(r$summary$line_pct))
  expect_null(r$file); expect_null(r$func); expect_null(r$raw)
})

test_that("nor does one whose package ran compiled code when it was installed", {
  res <- run_unit_dir("covkill", "1.0", make_killed_pkg(compiled = TRUE))
  expect_identical(res$summary$covr_status, "test_error")
  expect_true(is.na(res$summary$line_pct))
  expect_null(res$raw)
})

test_that("a failing suite whose only run lines are compiled ones loading the package has no figure", {
  res <- run_unit_dir("covload", "1.0", make_onload_fail_pkg(compiled = TRUE))
  expect_identical(res$summary$covr_status, "test_error")
  expect_true(is.na(res$summary$line_pct))
  expect_null(res$raw)
})

test_that("a failing suite that ran no line at all keeps its 0%", {
  res <- run_unit_dir("covload", "1.0", make_onload_fail_pkg())
  expect_identical(res$summary$covr_status, "test_error")
  expect_identical(res$summary$line_pct, 0)
})

test_that("a condition's error call still names the package's own function", {
  # covr can record the branches taken (covr.branch_coverage), and then evaluates
  # each condition inside covr:::branch(), so an error raised there names that as
  # its caller. rlang 1.3.0's tests check the name and fail. So it stays off.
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
