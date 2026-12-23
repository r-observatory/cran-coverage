# The report that says what is behind each difference between two releases of R.

lines_of <- function(package, file, total, run) {
  data.frame(package = package, file = file, lines_total = as.integer(total), lines_covered = as.integer(run))
}
functions_of <- function(package, file, label, total, run) cbind(lines_of(package, file, total, run), label = label)
#' Changes some columns of one package's summary row.
with_row <- function(package, ...) function(d) {
  new <- list(...)
  d[d$package == package, names(new)] <- new
  d
}
#' The lines of the report under the heading `title`, to the next heading of the same level.
section <- function(md, title) {
  from <- which(md == title)
  stopifnot(length(from) == 1L)
  level <- sub(" .*", " ", title)
  after <- which(startsWith(md, level) & seq_along(md) > from)
  md[seq(from + 1L, min(after, length(md) + 1L) - 1L)]
}
cells <- function(row) trimws(strsplit(gsub("^\\||\\|$", "", row), "(?<!\\\\)\\|", perl = TRUE)[[1]])
#' The rows of the table under a heading, as lists of cells.
rows_under <- function(md, title) {
  rows <- grep("^\\| ", section(md, title), value = TRUE)
  lapply(rows[-1], cells)
}

test_that("two releases with no change of 2 points give one table and no more", {
  older <- base_r_db("4.5.3")
  newer <- base_r_db("4.6.2", summary = with_row("stats", line_pct = 81.94, coverage_examples_pct = 58.06))
  md <- base_r_compare(older, newer)
  expect_match(md[1], "R 4.5.3 and R 4.6.2")
  rows <- lapply(grep("^\\| [a-z]", md, value = TRUE), cells)
  expect_identical(vapply(rows, `[`, "", 1L), BASE_R_PACKAGES)
  expect_identical(rows[[match("stats", BASE_R_PACKAGES)]],
                   c("stats", "ok", "ok", "80.0%", "81.9%", "+1.9", "60.0%", "58.1%", "-1.9"))
  expect_identical(rows[[1]], c("base", "ok", "ok", "80.0%", "80.0%", "0.0", "60.0%", "60.0%", "0.0"))
  expect_false(any(startsWith(md, "## ")))
  expect_true(any(grepl("No package .* 2 points or more", md)))
})

test_that("datasets, which has nothing to measure, has a row and no figures", {
  md <- base_r_compare(base_r_db("4.5.3"), base_r_db("4.6.2"))
  expect_identical(cells(grep("^\\| datasets", md, value = TRUE)), c("datasets", "ok", "ok", rep("", 6)))
})

test_that("a change that reads as 2.0 points in the table is one that gets its files listed", {
  listed <- function(pct, ...) {
    md <- base_r_compare(base_r_db("4.5.3"), base_r_db("4.6.2", summary = with_row("grid", line_pct = pct)), ...)
    "## grid" %in% md
  }
  expect_true(listed(82))
  expect_true(listed(78))
  expect_true(listed(81.96))
  expect_false(listed(81.94))
  expect_true(listed(81.94, points = 1))
  # By R's examples alone too.
  md <- base_r_compare(base_r_db("4.5.3"), base_r_db("4.6.2", summary = with_row("grid", coverage_examples_pct = 57)))
  expect_true("## grid" %in% md)
})

test_that("a new file that lowers a share is named, with its lines", {
  older <- base_r_db("4.5.3", files = lines_of("stats", c("R/a.R", "R/old.R"), c(100, 7), c(80, 5)),
                     functions = functions_of("stats", "R/a.R", "f", 100, 80))
  newer <- base_r_db("4.6.2", summary = with_row("stats", line_pct = 40.5, lines_total = 1200L, lines_covered = 95L),
                     files = lines_of("stats", c("R/a.R", "R/free1way.R"), c(100, 1100), c(82, 13)),
                     functions = functions_of("stats", c("R/a.R", "R/free1way.R", "R/free1way.R"), c("f", "free1way", "never"),
                                              c(100, 60, 1040), c(82, 13, 0)))
  md <- base_r_compare(older, newer)
  expect_identical(grep("^## ", md, value = TRUE), "## stats")
  stats <- section(md, "## stats")
  expect_identical(grep("^- ", stats, value = TRUE),
                   c("- Tests: 80.0%, then 40.5% (-39.5).", "- Examples: 60.0%, then 60.0% (0.0).",
                     "- Lines of R code that R's tests run: 80 of 100, then 95 of 1,200."))
  expect_identical(rows_under(stats, "### Files that only R 4.6.2 has"), list(c("`R/free1way.R`", "13 of 1,100")))
  expect_identical(rows_under(stats, "### Files that only R 4.5.3 has"), list(c("`R/old.R`", "5 of 7")))
  # A file of one release only is in its own list, and its functions are among the others.
  expect_identical(rows_under(stats, "### Files with the largest change in lines run"),
                   list(c("`R/a.R`", "80 of 100", "82 of 100", "+2")))
  expect_identical(rows_under(stats, "### Functions with the largest change in lines run"),
                   list(c("`free1way`", "`R/free1way.R`", "", "13 of 60", "+13"), c("`f`", "`R/a.R`", "80 of 100", "82 of 100", "+2"),
                        c("`never`", "`R/free1way.R`", "", "0 of 1,040", "0")))
})

test_that("the 15 largest changes are listed, rises and falls alike, and the rest is counted", {
  n <- 1:20
  files <- sprintf("R/f%02d.R", n)
  run <- 50 + n * c(-1, 1)                     # f20 changes most, f01 least, falls and rises in turn
  older <- base_r_db("4.5.3", files = lines_of("stats", c(files, "R/same.R", "R/longer.R"), 100, c(rep(50, 20), 9, 9)),
                     functions = functions_of("stats", files, "f", 100, 50))
  newer <- base_r_db("4.6.2", summary = with_row("stats", line_pct = 70),
                     files = lines_of("stats", c(files, "R/same.R", "R/longer.R"), c(rep(100, 21), 340), c(run, 9, 9)),
                     functions = functions_of("stats", files, "f", 100, run))
  stats <- section(base_r_compare(older, newer), "## stats")
  got <- rows_under(stats, "### Files with the largest change in lines run")
  expect_identical(vapply(got, `[`, "", 1L), sprintf("`R/f%02d.R`", 20:6))
  expect_identical(vapply(got[1:2], `[`, "", 4L), c("+20", "-19"))
  expect_length(rows_under(stats, "### Functions with the largest change in lines run"), 15L)
  expect_false(any(grepl("^### Files that only", stats)))
  # The other five files run 3 lines less together, and R/longer.R has 240 more lines that no test runs.
  expect_true("6 more files changed: +240 lines, -3 lines run." %in% stats)
  expect_true("5 more functions changed: 0 lines, -3 lines run." %in% stats)
})

test_that("a package that didn't end ok is listed with its reason, whatever its figures", {
  newer <- base_r_db("4.6.2", summary = with_row("utils", covr_status = "test_error", fail_reason = "R's tests failed for utils"))
  md <- base_r_compare(base_r_db("4.5.3"), newer)
  expect_identical(cells(grep("^\\| utils", md, value = TRUE))[2:3], c("ok", "test_error"))
  utils <- section(md, "## utils")
  expect_true("- R 4.6.2 ended `test_error`: R's tests failed for utils." %in% utils)
  expect_true("No file changed." %in% utils)
  md <- base_r_compare(base_r_db("4.5.3", summary = with_row("utils", covr_status = "test_error", fail_reason = "x")), base_r_db("4.6.2"))
  expect_true("- R 4.5.3 ended `test_error`: x." %in% section(md, "## utils"))
})

test_that("a package that one release has no figures for isn't compared file by file", {
  # Else every file of the other release would read as new.
  kept <- setdiff(BASE_R_PACKAGES, c("datasets", "tcltk"))
  older <- base_r_db("4.5.3", files = lines_of(kept, "R/a.R", 100, 80),
                     summary = with_row("tcltk", covr_status = "covr_error", fail_reason = "covr did not instrument tcltk",
                                        line_pct = NA, coverage_examples_pct = NA, lines_total = NA, lines_covered = NA))
  md <- base_r_compare(older, base_r_db("4.6.2"))
  expect_identical(cells(grep("^\\| tcltk", md, value = TRUE)),
                   c("tcltk", "covr_error", "ok", "", "80.0%", "", "", "60.0%", ""))
  tcltk <- section(md, "## tcltk")
  expect_true("- R 4.5.3 ended `covr_error`: covr did not instrument tcltk." %in% tcltk)
  expect_true("- R 4.5.3 has no figures for tcltk, so its files and functions can't be compared." %in% tcltk)
  expect_false(any(startsWith(tcltk, "### ")))
})

test_that("compiled code has its lines counted, and no list", {
  compiled <- function(run) with_row("grid", line_pct = 70, compiled_lines_total = 2000L, compiled_lines_covered = run)
  grid <- section(base_r_compare(base_r_db("4.5.3", summary = compiled(1500L)),
                                 base_r_db("4.6.2", summary = function(d) with_row("grid", line_pct = 50)(compiled(900L)(d)))), "## grid")
  expect_true("- Lines of compiled code that they run: 1,500 of 2,000, then 900 of 2,000." %in% grid)
  expect_true(all(c("No file changed.", "No function changed.") %in% grid))
})

test_that("a name with a bar in it stays in its cell", {
  f <- function(run) functions_of("base", "R/octmode.R", "|.octmode", 10, run)
  md <- base_r_compare(base_r_db("4.5.3", functions = f(1)), base_r_db("4.6.2", summary = with_row("base", line_pct = 90), functions = f(9)))
  expect_identical(rows_under(section(md, "## base"), "### Functions with the largest change in lines run"),
                   list(c("`\\|.octmode`", "`R/octmode.R`", "1 of 10", "9 of 10", "+8")))
})

test_that("two versions of covr are named, since they count differently", {
  covr <- function(v) function(d) { d$covr_version <- v; d }
  md <- base_r_compare(base_r_db("4.5.3"), base_r_db("4.6.2"))
  expect_true(any(grepl("covr 4.1.0 measured both", md)))
  md <- base_r_compare(base_r_db("4.5.3", summary = covr("4.1.0")), base_r_db("4.6.2", summary = covr("4.2.0")))
  expect_true(any(grepl("covr 4.1.0 measured R 4.5.3 and covr 4.2.0 measured R 4.6.2", md)))
})

test_that("only two databases of one release each are compared, the older one first", {
  older <- base_r_db("4.9.0")
  newer <- base_r_db("4.10.0")
  expect_match(base_r_compare(older, newer)[1], "R 4.9.0 and R 4.10.0")
  expect_error(base_r_compare(newer, older), "R 4.10.0 is not older than R 4.9.0")
  expect_error(base_r_compare(older, shard_with(data.frame(package = "ggplot2", version = "4.0.0", catalogue = NA))), "a row of ggplot2")
})

test_that("the script prints the comparison", {
  run <- function(...) suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("scripts/compare_base_r.R", ...), stdout = TRUE, stderr = TRUE))
  withr::local_dir(.PIPELINE_ROOT)
  older <- base_r_db("4.5.3")
  newer <- base_r_db("4.6.2", summary = with_row("stats", line_pct = 70))
  expect_identical(run(older, newer), base_r_compare(older, newer))
  usage <- run(older)
  expect_match(usage, "usage: Rscript scripts/compare_base_r.R <older.db> <newer.db>", fixed = TRUE, all = FALSE)
  expect_identical(attr(usage, "status"), 1L)
})
