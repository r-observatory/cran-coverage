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
#' The counts of R code, as the table earliest_r_code has them, from text like that of rows_of().
code_of <- function(text) {
  d <- rows_of(text)
  data.frame(version = d$version, package = d$package, lines_total = d$compiled_lines_total, examples_covered = d$compiled_examples_covered,
             tests_covered = d$compiled_lines_covered, either_covered = d$compiled_either_covered, stringsAsFactors = FALSE)
}
#' What a run gives to compare: its rows, its counts of R code, and the tests that failed, by release.
run_of <- function(rows, code = code_of("1.9.1 base 100 50 50 50")[0, ], failed = character(), only = character(), by_covr = NULL, cut_short = character()) {
  if (is.character(rows)) rows <- rows_of(rows)
  releases <- unique(rows$version)
  say <- function(x) ifelse(releases %in% names(x), x[releases], "")
  list(rows = rows, code = if (is.character(code)) code_of(code) else code, by_covr = by_covr,
       measured = data.frame(version = releases, failed_tests = say(failed), failed_with_counters = say(only), cut_short = say(cut_short), stringsAsFactors = FALSE))
}
#' The lines below a heading, up to the next one of its level, and of those the ones below `part`.
section <- function(md, title, part = NULL) {
  from <- which(md == title)
  stopifnot(length(from) == 1L)
  rest <- md[-seq_len(from)]
  rest <- rest[seq_len(which(c(grepl(sprintf("^#{1,%d} ", nchar(sub(" .*", "", title))), rest), TRUE))[1] - 1L)]
  if (is.null(part)) rest else section(rest, part)
}
table_of <- function(lines) lines[startsWith(lines, "| ") & !startsWith(lines, "| Release")]
three <- "
  1.10.0 base  1000 500 400 600
  1.10.0 mva    100  50  50  60
  1.9.1  base  1000 530 400 600
  1.9.1  mva    100  50  42  60
  0.61.3 base   500 260  NA 260"

test_that("the releases are in their order, with the packages' lines and shares together", {
  md <- earliest_r_compare(run_of(three, three))
  expect_identical(table_of(section(md, "## All packages together", "### Compiled code")), c(
    "| 0.61.3 | 500 | 52.0% | -0.7 |  |  | 52.0% | -8.0 | ok |",
    "| 1.9.1 | 1,100 | 52.7% | +2.7 | 40.2% | -0.7 | 60.0% | 0.0 | ok |",
    "| 1.10.0 | 1,100 | 50.0% |  | 40.9% |  | 60.0% |  | ok |"))
  expect_identical(table_of(section(md, "## All packages together", "### R code"))[2], "| 1.9.1 | 1,100 | 52.7% | +2.7 | 40.2% | -0.7 | 60.0% | 0.0 |")
  # One table of its R code and one of its compiled code.
  expect_identical(sum(startsWith(section(md, "### mva"), "| 1.")), 4L)
  expect_false(any(grepl("0.61.3", section(md, "### mva"), fixed = TRUE)))
})

test_that("a change of 3 points for all, or of 8 for a package, from the next newer release is listed", {
  md <- earliest_r_compare(run_of(three, "1.10.0 base 100 50 50 50\n1.9.1 base 100 50 47 50"))
  expect_identical(grep("^- ", section(md, "## Changes to explain", "### R code"), value = TRUE), "- All packages, R 1.9.1: tests 47.0%, and 50.0% in R 1.10.0 (-3.0).")
  expect_identical(grep("^- ", section(md, "## Changes to explain", "### Compiled code"), value = TRUE), c(
    "- All packages, R 0.61.3: either 52.0%, and 60.0% in R 1.9.1 (-8.0).",
    "- base, R 0.61.3: either 52.0%, and 60.0% in R 1.9.1 (-8.0).",
    "- mva, R 1.9.1: tests 42.0%, and 50.0% in R 1.10.0 (-8.0)."))
  expect_match(section(earliest_r_compare(run_of("1.3 base 100 50 50 60")), "## Changes to explain", "### Compiled code"), "^None", all = FALSE)
})

test_that("a package whose examples or tests failed, or whose pages were run one by one, shows it", {
  rows <- rows_of(three)
  rows[3, c("covr_status", "fail_reason")] <- c("test_error", "R's examples failed for base")
  rows[3, c("example_pages", "example_pages_ok")] <- c(301L, 300L)
  md <- earliest_r_compare(run_of(rows))
  expect_match(section(md, "## All packages together"), "^[|] 1.9.1 .* base: examples, 300 of 301 pages ended well [|]$", all = FALSE)
  expect_match(section(md, "### base"), "^[|] 1.9.1 .* examples, 300 of 301 pages ended well [|]$", all = FALSE)
})

test_that("a release's tests that failed are named beside all its packages, as no row has them", {
  rows <- rows_of(three)
  rows[3, c("covr_status", "fail_reason")] <- c("test_error", "R's tests failed for base")
  md <- earliest_r_compare(run_of(rows, failed = c("1.9.1" = "lm, check of foreign", "1.10.0" = "random")))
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
  md <- earliest_r_compare(run_of(three), run_of(check), published)
  at <- section(md, "## R 3.0.0 measured this way", "### Compiled code")
  expect_true("| Examples | 62.0% | 62.0% | 0.0 |" %in% at)
  expect_true("| Tests | 69.0% | 71.0% | -2.0 |" %in% at)
  expect_identical(attr(md, "fault"), "R 3.0.0 measured this way is more than 1.5 points from its published figures: tests -2.0")
  # It is the next newer release of the last one measured.
  all <- section(md, "## All packages together")
  expect_match(all, "^[|] 1.10.0 [|] 1,100 [|] 50.0% [|] -12.0 [|]", all = FALSE)
})

test_that("a share of R 3.0.0 that can't be compared is named, and is a fault where all are needed", {
  check <- rows_of("3.0.0 base 960 600 690 700")
  covr <- data.frame(package = "base", lines_total = 100L, examples_covered = 50L, tests_covered = 50L, either_covered = 60L)
  compare <- function(published, ...) {
    earliest_r_compare(run_of(three), run_of(check, "3.0.0 base 100 50 50 60", by_covr = covr), transform(published, lines_total = 100L, lines_covered = 50L), ...)
  }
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

test_that("R 3.0.0's R code measured this way is held against covr's figures, by package", {
  covr <- function(text) code_of(text)[-1]
  as_published <- function(d) transform(rows_of("3.0.0 base 100 50 50 50")[rep(1, nrow(d)), ], package = d$package, lines_total = d$lines_total, lines_covered = d$tests_covered)
  check <- function(here, there, published = as_published(covr(there)), ...) {
    earliest_r_compare(run_of("2.9.2 base 100 50 50 50"), run_of("3.0.0 base 100 50 50 50", here, by_covr = if (!is.null(there)) covr(there)), published, ...)
  }
  fault <- function(...) attr(check(...), "fault")
  there <- "3.0.0 base 8000 4000 4000 5000\n3.0.0 methods 1000 500 500 600\n3.0.0 utils 1000 500 500 600"
  md <- check("3.0.0 base 8010 4050 4000 5000\n3.0.0 methods 1000 535 532 600\n3.0.0 utils 1000 510 485 600", there)
  expect_null(attr(md, "fault"))
  at <- section(md, "## R 3.0.0 measured this way", "### R code")
  expect_identical(grep("^[|] (All|meth)", at, value = TRUE), c(
    "| All packages | 10,010 | 10,000 | 50.9% | 50.0% | +0.9 | 50.1% | 50.0% | +0.1 | 61.9% | 62.0% | -0.1 |",
    "| methods | 1,000 | 1,000 | 53.5% | 50.0% | +3.5 | 53.2% | 50.0% | +3.2 | 60.0% | 60.0% | 0.0 |"))
  # The reason for the wider limit is beside it.
  expect_match(at, "4 for methods: covr puts its counters in after R is built", all = FALSE)
  # Two points for a package, four for methods, one for all.
  expect_match(fault("3.0.0 base 8000 4000 4000 5000\n3.0.0 methods 1000 500 500 600\n3.0.0 utils 1000 500 521 600", there), "too far from covr's figures: utils by tests \\+2.1$")
  expect_match(fault("3.0.0 base 8000 4000 4000 5000\n3.0.0 methods 1000 541 500 600\n3.0.0 utils 1000 500 500 600", there), "methods by examples \\+4.1$")
  expect_match(fault("3.0.0 base 8000 3850 4000 5000\n3.0.0 methods 1000 500 500 600\n3.0.0 utils 1000 500 500 600", there), "All packages by examples -1.5")
  # A package that one of the two lacks, and covr's counts of another run than the published one.
  expect_match(fault("3.0.0 base 8000 4000 4000 5000\n3.0.0 methods 1000 500 500 600", there), "alone: utils")
  other <- transform(as_published(covr(there)), lines_covered = lines_covered + c(0L, 1L, 0L))
  expect_match(fault(there, there, other), "not those of its published rows: methods")
  # Nothing to compare with is a fault only where it is needed.
  some <- as_published(covr(there))
  expect_null(fault(there, NULL, some))
  expect_match(fault(there, NULL, some, needed = TRUE), "no figures of covr")
})

test_that("compiled code that was measured again stands beside what is published, and what moves is named at the top", {
  was <- rows_of("1.0 base 1000 600 400 620\n1.0 mva 100 50 50 60\n1.1 base 1000 600 400 620\n2.9.2 base 1000 600 600 700")
  now <- rows_of("1.0 base 1000 630 400 640\n1.0 mva 100 50 50 60\n1.1 base 1000 610 405 630\n2.9.2 base 1000 600 600 700")
  for (n in setdiff(EARLIEST_R_OF_COMPILED, names(was))) was[[n]] <- now[[n]] <- "same"
  expect_identical(as.list(earliest_r_moved(was, now)), list(version = "1.0", how = "examples from 59.1 to 61.8", accept = "1.0:examples=61.8"))
  md <- earliest_r_compare(run_of(now), was = was)
  # Before anything else.
  expect_identical(grep("^## ", md, value = TRUE)[1], "## To accept before they are published")
  expect_match(section(md, "## To accept before they are published"), "^- R 1.0: examples from 59.1 to 61.8.$", all = FALSE)
  expect_match(section(md, "## To accept before they are published"), "accept_changes=\"1.0:examples=61.8\"", all = FALSE)
  at <- table_of(section(md, "## Compiled code before 1.2.0, as published and as measured now"))
  expect_identical(at, c("| 1.0 | 59.1% | 61.8% | +2.7 | 40.9% | 40.9% | 0.0 | 61.8% | 63.6% | +1.8 |",
                         "| 1.1 | 60.0% | 61.0% | +1.0 | 40.0% | 40.5% | +0.5 | 62.0% | 63.0% | +1.0 |",
                         "| 1.0 | base | 60.0% | 63.0% | +3.0 | 40.0% | 40.0% | 0.0 | 62.0% | 64.0% | +2.0 |",
                         "| 1.0 | mva | 50.0% | 50.0% | 0.0 | 50.0% | 50.0% | 0.0 | 60.0% | 60.0% | 0.0 |",
                         "| 1.1 | base | 60.0% | 61.0% | +1.0 | 40.0% | 40.5% | +0.5 | 62.0% | 63.0% | +1.0 |"))
  # From 1.2.0 on any other count is one to accept.
  one <- now
  one$compiled_lines_covered[4] <- 601L
  expect_identical(earliest_r_moved(was, one)$how, c("examples from 59.1 to 61.8", "other counts of base"))
  expect_identical(earliest_r_moved(was, one)$accept, c("1.0:examples=61.8", "2.9.2=60.1"))
  # Nothing of it when they are as published, or none were.
  md <- earliest_r_compare(run_of(was), was = was)
  expect_false(any(grepl("accept|as published", md)))
  expect_false(any(grepl("accept|as published", earliest_r_compare(run_of(was), was = was[0, ]))))
})

test_that("a test that ended before its last line with exit code 0 is named, with the reason where it is known", {
  title <- "## Tests that ended before their last line, with exit code 0"
  at <- function(...) grep("^- ", section(earliest_r_compare(run_of(...)), title), value = TRUE)
  rows <- "0.90 base 100 50 50 60\n0.99 base 100 50 50 60"
  why <- EARLIEST_R_CUT_SHORT$why[EARLIEST_R_CUT_SHORT$release == "0.90"]
  expect_identical(at(rows, cut_short = c("0.90" = "no-segfault", "0.99" = "lm-tests, arith")),
                   c(sprintf("- R 0.90, no-segfault: %s.", why), "- R 0.99, lm-tests: not known before. Look at it.", "- R 0.99, arith: not known before. Look at it."))
  # A known one that this run doesn't have may be mended, or its reason wrong.
  expect_identical(at(rows), sprintf("- R 0.90, no-segfault: not in this run, though known: %s.", why))
  expect_match(section(earliest_r_compare(run_of(three)), title), "^None", all = FALSE)
})

test_that("the README says of the same tests what config.R does", {
  readme <- paste(readLines(test_path("..", "..", "README.md")), collapse = " ")
  readme <- gsub("[[:space:]]+", " ", readme)
  for (i in seq_len(nrow(EARLIEST_R_CUT_SHORT))) {
    expect_true(EARLIEST_R_CUT_SHORT$release[i] %in% EARLIEST_R_RELEASES)
    expect_match(readme, sprintf("`%s`", EARLIEST_R_CUT_SHORT$test[i]), fixed = TRUE)
    expect_match(readme, EARLIEST_R_CUT_SHORT$why[i], fixed = TRUE)
  }
  expect_match(readme, paste(EARLIEST_R_CUT_SHORT$release, collapse = " and "), fixed = TRUE)
})

test_that("what fails only with counters is named, by release", {
  md <- earliest_r_compare(run_of(three, only = c("1.9.1" = "primitive-funs", "1.10.0" = "examples of mva")))
  expect_identical(grep("^- ", section(md, "## What fails only with counters in the R code"), value = TRUE), c("- R 1.9.1: primitive-funs.", "- R 1.10.0: examples of mva."))
  expect_match(section(earliest_r_compare(run_of(three)), "## What fails only with counters in the R code"), "^Nothing", all = FALSE)
})
