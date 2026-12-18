# Capturing the real reason a package failed to build/install, instead of
# covr's generic "Package installation did not succeed."

test_that(".capture_install_error surfaces the real install error", {
  skip_on_os("windows")
  pkg <- make_broken_pkg()
  msg <- .capture_install_error(pkg, timeout_s = 120L)
  expect_true(is.character(msg) && length(msg) == 1L && nzchar(msg))
  # the actual R CMD INSTALL parse failure, not a generic message
  expect_match(msg, "error|unexpected|covbroken|INSTALL", ignore.case = TRUE)
})

test_that(".is_build_failure feeds the detailed reason (integration)", {
  skip_on_os("windows")
  skip_if_not_installed("covr")
  # A package with tests but broken R source reaches covr and fails to install.
  d <- make_broken_pkg()
  dir.create(file.path(d, "tests", "testthat"), recursive = TRUE)
  writeLines("library(testthat); library(covbroken); test_check(\"covbroken\")",
             file.path(d, "tests", "testthat.R"))
  writeLines("test_that(\"x\", { expect_true(TRUE) })",
             file.path(d, "tests", "testthat", "test-x.R"))
  res <- suppressMessages(run_unit_dir("covbroken", "1.0", d, timeout_s = 180L))
  expect_equal(res$summary$covr_status, "build_fail")
  # the reason is no longer only the generic covr message
  expect_true(nchar(res$summary$fail_reason) > nchar("Package installation did not succeed."))
})

test_that("a build failure's reason ends with the error, under either covr", {
  # covr 3 says only this; the error comes from installing again.
  expect_identical(.build_fail_reason("Package installation did not succeed.",
                                      "ERROR: compilation failed for package 'x'"),
                   "Package installation did not succeed. ERROR: compilation failed for package 'x'")
  # covr 4 adds R CMD INSTALL's whole output, which would fill the 300
  # characters kept before the error is reached.
  log <- paste(c("Can't install fru.", "* installing *source* package 'fru' ...",
                 rep("** using non-staged installation", 12),
                 "The 'cargo' command was not found on the PATH.",
                 "ERROR: configuration failed for package 'fru'"), collapse = "\n")
  expect_identical(.build_fail_reason(log, "ERROR: configuration failed for package 'fru'"),
                   "Can't install fru. ERROR: configuration failed for package 'fru'")
  # When installing again says nothing, the end of covr's own output does.
  got <- .build_fail_reason(log, "")
  expect_match(got, "^Can't install fru\\. ")
  expect_match(got, "ERROR: configuration failed for package 'fru'$")
  expect_lte(nchar(got), 300L)
  # The compiler's own output can carry a byte that is not valid UTF-8.
  odd <- rawToChar(as.raw(c(0x45, 0x52, 0x52, 0xe9)))
  expect_identical(.build_fail_reason("Can't install x.", odd), "Can't install x. ERR<e9>")
})

test_that("a build failure keeps the end of covr's last line when that line alone is too long", {
  log <- paste(c("Can't install x.", "* installing *source* package 'x' ...",
                 paste(strrep("y", 400), "ERROR: compilation failed for package 'x'")),
               collapse = "\n")
  got <- .build_fail_reason(log, "")
  expect_match(got, "^Can't install x\\. ")
  expect_match(got, "ERROR: compilation failed for package 'x'$")
  expect_identical(nchar(got), 300L)
})
