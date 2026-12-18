# The report that decides whether the covr 4 copy may replace the covr 3 figures.

# coverage_summary rows for some package versions, all ok at 80% unless told.
cov_rows <- function(package, version = "1.0", status = "ok", pct = 80, attempts = 1L,
                     reason = NA_character_, covr = "4.1.0") {
  data.frame(package = package, version = version, covr_status = status, line_pct = pct,
             attempts = attempts, fail_reason = reason, covr_version = covr,
             stringsAsFactors = FALSE)
}
today <- as.Date("2026-12-20")
on_cran <- function(package, version = "1.0", days_ago = 30) {
  data.frame(package = package, version = version, published = today - days_ago,
             stringsAsFactors = FALSE)
}

test_that("the copy waits for every release that CRAN published three days ago or more", {
  waiting <- function(days_ago) {
    compare_coverage(cov_rows("a"), cov_rows("a"),
                     rbind(on_cran("a"), on_cran("b", days_ago = days_ago)), today)
  }
  expect_identical(waiting(3)[c("waiting", "ready")], list(waiting = "b", ready = FALSE))
  expect_identical(waiting(2)[c("waiting", "ready")], list(waiting = character(0), ready = TRUE))
  expect_identical(waiting(1)$waiting, character(0))
  expect_identical(waiting(NA)$waiting, "b")      # no known date is no excuse
})

test_that("an older version in the copy does not stand in for the current one", {
  cmp <- compare_coverage(cov_rows("a"), cov_rows("a"), on_cran("a", "1.1"), today)
  expect_identical(cmp$waiting, "a")
})

test_that("a failure that will be tried again is waited for", {
  waiting <- function(attempts) {
    compare_coverage(cov_rows("a"), cov_rows("a", status = "timeout", pct = NA, attempts = attempts),
                     on_cran("a"), today)$waiting
  }
  expect_identical(waiting(1L), "a")
  expect_identical(waiting(3L), character(0))
})

test_that("ok falling by more than 2 in 100 stops the switch", {
  pk <- sprintf("p%03d", 1:100)
  after <- function(n) {
    compare_coverage(cov_rows(pk), cov_rows(pk, status = rep(c("ok", "test_error"), c(n, 100 - n))),
                     on_cran(pk), today)
  }
  expect_identical(after(98)[c("ok_old", "ok_new", "ok_change_pct", "stop")],
                   list(ok_old = 100L, ok_new = 98L, ok_change_pct = -2, stop = FALSE))
  expect_true(after(97)$stop)
  expect_identical(after(98)$status["ok", "test_error"], 2L)
})

test_that("a package version only one of them measured is in no count", {
  cmp <- compare_coverage(cov_rows(c("a", "a", "b"), c("0.9", "1.0", "1.0")),
                          cov_rows(c("a", "c")), on_cran(c("a", "c")), today)
  expect_identical(c(cmp$ok_old, cmp$ok_new, sum(cmp$status)), c(1L, 1L, 1L))
  expect_identical(cmp$figures$package, "a")
})

test_that("nothing in common is not ready, and does not pass for no change", {
  cmp <- compare_coverage(cov_rows("a"), cov_rows("b"), on_cran("b"), today)
  expect_true(cmp$stop)
})

test_that("the largest falls come first, 25 at most", {
  pk <- sprintf("p%02d", 1:40)
  cmp <- compare_coverage(cov_rows(pk, pct = 80), cov_rows(pk, pct = 80 - (1:40)), on_cran(pk), today)
  expect_identical(cmp$drops$package, sprintf("p%02d", 40:16))
  expect_identical(cmp$drops$diff[1:2], c(-40, -39))
  same <- compare_coverage(cov_rows(pk), cov_rows(pk), on_cran(pk), today)
  expect_identical(nrow(same$drops), 0L)        # a rise or no change is not a fall
})

test_that("a package without a figure on one side has no difference", {
  cmp <- compare_coverage(cov_rows(c("a", "b")), cov_rows(c("a", "b"), pct = c(NA, 70)),
                          on_cran(c("a", "b")), today)
  expect_identical(cmp$figures$package, "b")
  expect_identical(cmp$figures$diff, -10)
})

test_that("the report opens with the verdict", {
  pk <- sprintf("p%03d", 1:100)
  opens <- function(...) coverage_report(compare_coverage(...))[1]
  ok <- coverage_report(compare_coverage(cov_rows(pk), cov_rows(pk, pct = 74), on_cran(pk), today))
  expect_match(ok[1], "^\\*\\*Ready to switch\\.\\*\\*")
  expect_true(any(grepl("100 of 100 .* fell by more than 5 points", ok)))
  expect_match(opens(cov_rows(pk), cov_rows(pk[-1]), on_cran(pk), today), "^\\*\\*Not ready\\.\\*\\*")
  expect_match(opens(cov_rows(pk), cov_rows(pk, status = "test_error"), on_cran(pk), today), "^\\*\\*Stop\\.\\*\\*")
})

test_that("only packages the copy can measure are waited for", {
  # What package_list() gives leaves out Windows-only packages and those that
  # need a newer R; CRAN's own list, which has the dates, holds them too.
  measurable <- data.frame(package = c("a", "b"), latest_version = c("1.0", "2.0"),
                           stringsAsFactors = FALSE)
  cran <- data.frame(Package = c("winonly", "b", "a"), Version = c("1.0", "1.9", "1.0"),
                     Published = c("2020-01-01", "2026-12-01", "2026-11-01"),
                     stringsAsFactors = FALSE)
  expect_identical(
    current_releases(measurable, cran),
    data.frame(package = c("a", "b"), version = c("1.0", "2.0"),
               published = as.Date(c("2026-11-01", NA)), stringsAsFactors = FALSE))
})

test_that("each of the largest falls says how both runs ended", {
  cmp <- compare_coverage(cov_rows(c("a", "b")),
                          cov_rows(c("a", "b"), status = c("test_error", "ok"), pct = c(10, 70)),
                          on_cran(c("a", "b")), today)
  expect_identical(cmp$drops$status_old, c("ok", "ok"))
  expect_identical(cmp$drops$status_new, c("test_error", "ok"))
  expect_true("| a | 1.0 | 80.0 (`ok`) | 10.0 (`test_error`) | -70.0 |" %in% coverage_report(cmp))
})
