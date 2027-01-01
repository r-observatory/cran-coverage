# The look at R 0.49 to 2.15.3 before their rows are published (scripts/compare_earliest_r.R).

#' Rows of coverage_summary, one per line of `text`: release, package, lines, and lines run by examples, tests and either.
rows_of <- function(text) {
  d <- utils::read.table(text = text, col.names = c("version", "package", "total", "examples", "tests", "either"),
                         colClasses = c("character", "character", rep("integer", 4)))
  pct <- function(n) round(100 * n / d$total, 4)
  data.frame(package = d$package, version = d$version, covr_status = "ok", fail_reason = NA_character_, compiled_lines_total = d$total,
             compiled_lines_covered = d$tests, compiled_line_pct = pct(d$tests), compiled_examples_covered = d$examples,
             compiled_examples_pct = pct(d$examples), compiled_either_covered = d$either, compiled_either_pct = pct(d$either),
             example_pages = NA_integer_, example_pages_ok = NA_integer_, stringsAsFactors = FALSE)
}
section <- function(md, title) {
  from <- which(md == title)
  stopifnot(length(from) == 1L)
  rest <- md[-seq_len(from)]
  rest[seq_len(which(c(grepl("^#", rest), TRUE))[1] - 1L)]
}
three <- "
  1.10.0 base  1000 500 400 600
  1.10.0 mva    100  50  50  60
  1.9.1  base  1000 530 400 600
  1.9.1  mva    100  50  42  60
  0.61.3 base   500 260  NA 260"

test_that("the releases are in their order, with the packages' lines and shares together", {
  md <- earliest_r_compare(rows_of(three))
  all <- section(md, "## All packages together")
  expect_identical(all[startsWith(all, "| ") & !startsWith(all, "| Release")], c(
    "| 0.61.3 | 500 | 52.0% | -0.7 |  |  | 52.0% | -8.0 | ok |",
    "| 1.9.1 | 1,100 | 52.7% | +2.7 | 40.2% | -0.7 | 60.0% | 0.0 | ok |",
    "| 1.10.0 | 1,100 | 50.0% |  | 40.9% |  | 60.0% |  | ok |"))
  expect_identical(sum(startsWith(section(md, "### mva"), "| 1.")), 2L)
  expect_false(any(grepl("0.61.3", section(md, "### mva"), fixed = TRUE)))
})

test_that("a change of 3 points for all, or of 8 for a package, from the next newer release is listed", {
  md <- earliest_r_compare(rows_of(three))
  expect_identical(grep("^- ", section(md, "## Changes to explain"), value = TRUE), c(
    "- All packages, R 0.61.3: either 52.0%, and 60.0% in R 1.9.1 (-8.0).",
    "- base, R 0.61.3: either 52.0%, and 60.0% in R 1.9.1 (-8.0).",
    "- mva, R 1.9.1: tests 42.0%, and 50.0% in R 1.10.0 (-8.0)."))
  expect_match(section(earliest_r_compare(rows_of("1.3 base 100 50 50 60")), "## Changes to explain"), "^None", all = FALSE)
})

test_that("a package whose examples or tests failed, or whose pages were run one by one, shows it", {
  rows <- rows_of(three)
  rows[3, c("covr_status", "fail_reason")] <- c("test_error", "R's examples failed for base")
  rows[3, c("example_pages", "example_pages_ok")] <- c(301L, 300L)
  md <- earliest_r_compare(rows)
  expect_match(section(md, "## All packages together"), "^[|] 1.9.1 .* base: examples, 300 of 301 pages ended well [|]$", all = FALSE)
  expect_match(section(md, "### base"), "^[|] 1.9.1 .* examples, 300 of 301 pages ended well [|]$", all = FALSE)
})

test_that("a release's tests that failed are named beside all its packages, as no row has them", {
  rows <- rows_of(three)
  rows[3, c("covr_status", "fail_reason")] <- c("test_error", "R's tests failed for base")
  md <- earliest_r_compare(rows, failed = c("1.9.1" = "lm, check of foreign", "1.10.0" = "random", "0.61.3" = ""))
  all <- section(md, "## All packages together")
  expect_match(all, "^[|] 1.9.1 .* base: tests; failed: lm, check of foreign [|]$", all = FALSE)
  expect_match(all, "^[|] 1.10.0 .* failed: random [|]$", all = FALSE)
  expect_match(all, "^[|] 0.61.3 .* ok [|]$", all = FALSE)
  expect_false(any(grepl("random", section(md, "### base"))))
})

test_that("R 3.0.0 measured this way is held against its published figures", {
  check <- rows_of("3.0.0 base 960 600 670 700\n3.0.0 mva 40 20 20 20")
  published <- rows_of("3.0.0 base 990 610 700 720\n3.0.0 mva 10 10 10 10")
  published <- rbind(published, transform(published[1, ], package = "stats4", compiled_lines_total = 0L, compiled_lines_covered = 0L,
                                          compiled_examples_covered = 0L, compiled_either_covered = 0L))
  md <- earliest_r_compare(rows_of(three), check, published)
  at <- section(md, "## R 3.0.0 measured this way")
  expect_true("| Examples | 62.0% | 62.0% | 0.0 |" %in% at)
  expect_true("| Tests | 69.0% | 71.0% | -2.0 |" %in% at)
  expect_identical(attr(md, "fault"), "R 3.0.0 measured this way is more than 1.5 points from its published figures: tests -2.0")
  # It is the next newer release of the last one measured.
  all <- section(md, "## All packages together")
  expect_match(all, "^[|] 1.10.0 [|] 1,100 [|] 50.0% [|] -12.0 [|]", all = FALSE)
})

test_that("a share of R 3.0.0 that can't be compared is named, and is a fault where all are needed", {
  check <- rows_of("3.0.0 base 960 600 690 700")
  compare <- function(published, ...) earliest_r_compare(rows_of(three), check, published, ...)
  # The published row may be from before R's examples were counted for compiled code.
  published <- rows_of("3.0.0 base 990 610 700 720")
  before <- published[setdiff(names(published), c("compiled_examples_covered", "compiled_either_covered"))]
  md <- compare(before)
  expect_null(attr(md, "fault"))
  expect_true("| Examples | 62.5% |  | not compared |" %in% section(md, "## R 3.0.0 measured this way"))
  expect_identical(attr(compare(before, needed = TRUE), "fault"), "R 3.0.0 measured this way has no published figure to compare with for: examples, either")
  expect_null(attr(compare(published, needed = TRUE), "fault"))
  published$compiled_lines_covered <- NA_integer_
  expect_match(attr(compare(published, needed = TRUE), "fault"), "for: tests$")
  # Too far is said first.
  published$compiled_examples_covered <- 500L
  expect_match(attr(compare(published, needed = TRUE), "fault"), "more than 1.5 points .* examples")
})
