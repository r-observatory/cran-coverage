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
#' One package's summary row as its files and its compiled code make it: `run` of `total` lines of R
#' code, and `c_run` of `c_total` lines of compiled code.
measured <- function(package, run, total, c_run = 0L, c_total = 0L) {
  with_row(package, lines_covered = as.integer(run), lines_total = as.integer(total), compiled_lines_covered = as.integer(c_run),
           compiled_lines_total = as.integer(c_total), line_pct = round(100 * (run + c_run) / (total + c_total), 4))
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
                   c("stats", "ok", "ok", "100", "100", "80.0%", "81.9%", "+1.9", "60.0%", "58.1%", "-1.9"))
  expect_identical(rows[[1]], c("base", "ok", "ok", "100", "100", "80.0%", "80.0%", "0.0", "60.0%", "60.0%", "0.0"))
  expect_false(any(startsWith(md, "## ")))
  expect_true(any(grepl("No package .* 2 points or more", md)))
})

test_that("datasets, which has nothing to measure, has a row and no figures", {
  md <- base_r_compare(base_r_db("4.5.3"), base_r_db("4.6.2"))
  expect_identical(cells(grep("^\\| datasets", md, value = TRUE)), c("datasets", "ok", "ok", "0", "0", rep("", 6)))
})

test_that("the table has each package's lines, R code and compiled code together", {
  # Compiled code that is no longer counted can leave the share where it was.
  md <- base_r_compare(base_r_db("4.5.3", summary = measured("utils", 80, 100, 1200, 1500)), base_r_db("4.6.2"))
  expect_identical(cells(grep("^\\| utils", md, value = TRUE))[4:8], c("1,600", "100", "80.0%", "80.0%", "0.0"))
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

files_title <- "### Files with the largest effect on the share"
functions_title <- "### Functions with the largest effect on the share"

test_that("a new file that lowers a share is named, with its lines and the points it takes", {
  older <- base_r_db("4.5.3", summary = measured("stats", 85, 107),
                     files = lines_of("stats", c("R/a.R", "R/old.R"), c(100, 7), c(80, 5)),
                     functions = functions_of("stats", c("R/a.R", "R/old.R"), c("f", "g"), c(100, 7), c(80, 5)))
  newer <- base_r_db("4.6.2", summary = measured("stats", 95, 1200),
                     files = lines_of("stats", c("R/a.R", "R/free1way.R"), c(100, 1100), c(82, 13)),
                     functions = functions_of("stats", c("R/a.R", "R/free1way.R", "R/free1way.R"), c("f", "free1way", "never"),
                                              c(100, 60, 1040), c(82, 13, 0)))
  md <- base_r_compare(older, newer)
  expect_identical(grep("^## ", md, value = TRUE), "## stats")
  stats <- section(md, "## stats")
  expect_identical(grep("^- ", stats, value = TRUE),
                   c("- Tests: 79.4%, then 7.9% (-71.5).", "- Examples: 60.0%, then 60.0% (0.0).",
                     "- Lines of R code that R's tests run: 85 of 107, then 95 of 1,200.",
                     "- Points by R's tests: -71.52 in all. R code, the files below: -71.52."))
  # free1way.R is 1,100 lines at 79.4% less than its 13 run, of the 1,200 there are now.
  expect_identical(rows_under(stats, "### Files that only R 4.6.2 has"), list(c("`R/free1way.R`", "13 of 1,100", "-71.74")))
  expect_identical(rows_under(stats, "### Files that only R 4.5.3 has"), list(c("`R/old.R`", "5 of 7", "+0.05")))
  # A file of one release only is in its own list, and its functions are among the others.
  expect_identical(rows_under(stats, files_title), list(c("`R/a.R`", "80 of 100", "82 of 100", "+0.17")))
  expect_identical(rows_under(stats, functions_title),
                   list(c("`never`", "`R/free1way.R`", "", "0 of 1,040", "-68.85"), c("`free1way`", "`R/free1way.R`", "", "13 of 60", "-2.89"),
                        c("`f`", "`R/a.R`", "80 of 100", "82 of 100", "+0.17"), c("`g`", "`R/old.R`", "5 of 7", "", "+0.05")))
})

test_that("the 15 largest effects are listed, code that no test runs among them, and the rest is counted", {
  n <- 1:20
  files <- c(sprintf("R/f%02d.R", n), "R/longer.R", "R/same.R")
  before <- c(rep(50, 20), 9, 9)
  after <- before + c(n * c(-1, 1), 0, 0)      # f20 changes most, f01 least, falls and rises in turn
  longer <- c(rep(100, 20), 340, 100)          # and longer.R gets 240 more lines, with none of them run
  older <- base_r_db("4.5.3", summary = measured("stats", sum(before), 2200), files = lines_of("stats", files, 100, before),
                     functions = functions_of("stats", files, "f", 100, before))
  newer <- base_r_db("4.6.2", summary = measured("stats", sum(after), 2440), files = lines_of("stats", files, longer, after),
                     functions = functions_of("stats", files, "f", longer, after))
  stats <- section(base_r_compare(older, newer), "## stats")
  got <- rows_under(stats, files_title)
  expect_identical(vapply(got, `[`, "", 1L), c("`R/longer.R`", sprintf("`R/f%02d.R`", 20:7)))
  expect_identical(got[[1]], c("`R/longer.R`", "9 of 100", "9 of 340", "-4.55"))
  expect_identical(vapply(got[2:3], `[`, "", 4L), c("+0.82", "-0.78"))
  expect_length(rows_under(stats, functions_title), 15L)
  expect_false(any(grepl("^### Files that only", stats)))
  # f01 to f06 run 3 lines more together. R/same.R didn't change.
  expect_true("6 more files changed, +0.12 points together: 0 lines, +3 lines run." %in% stats)
  expect_true("6 more functions changed, +0.12 points together: 0 lines, +3 lines run." %in% stats)
})

test_that("the points of the files, and of compiled code, add up to the change of the share", {
  n <- 1:40
  files <- sprintf("R/f%02d.R", n)
  before <- list(total = 50 + n, run = 20 + n)
  after <- list(total = 50 + (n * 7) %% 60, run = 20 + (n * 3) %% 30)
  old <- n[-(1:2)]                             # f01 and f02 are new, and f39 and f40 are gone
  new <- n[-(39:40)]
  older <- base_r_db("4.5.3", summary = measured("grid", sum(before$run[old]), sum(before$total[old]), 700, 1000),
                     files = lines_of("grid", files[old], before$total[old], before$run[old]))
  newer <- base_r_db("4.6.2", summary = measured("grid", sum(after$run[new]), sum(after$total[new]), 500, 1100),
                     files = lines_of("grid", files[new], after$total[new], after$run[new]))
  share <- function(x, i, run, total) 100 * (sum(x$run[i]) + run) / (sum(x$total[i]) + total)
  change <- share(after, new, 500, 1100) - share(before, old, 700, 1000)

  grid <- section(base_r_compare(older, newer), "## grid")
  points <- function(text) as.numeric(gsub(",", "", text))
  said <- grep("^- Points", grid, value = TRUE)
  said <- points(regmatches(said, gregexpr("[+-]?[0-9.]+[0-9]", said))[[1]])
  expect_length(said, 3L)                      # in all, R code, compiled code
  expect_equal(said[1], change, tolerance = 0.005 / abs(change))
  expect_equal(said[2] + said[3], said[1], tolerance = 0.011 / abs(change))
  # Compiled code gets what the files leave, which is its own effect: 200 lines less run, of 100 more.
  its_own <- (-200 * 100 - share(before, old, 700, 1000) * 100) / (sum(after$total[new]) + 1100)
  expect_lt(abs(said[3] - its_own), 0.011)
  listed <- function(title) sum(points(vapply(rows_under(grid, title), function(x) x[length(x)], "")))
  more <- function(noun) points(sub(".*changed, (.*) points together.*", "\\1", grep(paste0("more ", noun, "s changed"), grid, value = TRUE)))
  files_say <- listed(files_title) + more("file") + listed("### Files that only R 4.6.2 has") + listed("### Files that only R 4.5.3 has")
  expect_lt(abs(files_say - said[2]), 0.1)     # 20 figures, each rounded to 0.01
  expect_lt(abs(listed(functions_title) + more("function") - said[2]), 0.1)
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
                   c("tcltk", "covr_error", "ok", "", "100", "", "80.0%", "", "", "60.0%", ""))
  tcltk <- section(md, "## tcltk")
  expect_true("- R 4.5.3 ended `covr_error`: covr did not instrument tcltk." %in% tcltk)
  expect_true("- R 4.5.3 has no figures for tcltk, so its files and functions can't be compared." %in% tcltk)
  expect_false(any(startsWith(tcltk, "### ")))
})

test_that("a share that only one release has is listed, whatever the package ended as", {
  # Both ended ok, so nothing else says that a figure is gone.
  gone <- with_row("tcltk", line_pct = NA, coverage_examples_pct = NA)
  md <- base_r_compare(base_r_db("4.5.3"), base_r_db("4.6.2", summary = gone))
  tcltk <- section(md, "## tcltk")
  expect_true(all(c("- Tests: 80.0%, then no figure.", "- Examples: 60.0%, then no figure.") %in% tcltk))
  expect_true("- R 4.6.2 has no figures for tcltk, so its files and functions can't be compared." %in% tcltk)
  expect_false(any(grepl("^No package changed", md)))
  md <- base_r_compare(base_r_db("4.5.3", summary = gone), base_r_db("4.6.2"))
  expect_true("- Tests: no figure, then 80.0%." %in% section(md, "## tcltk"))

  # With the share by the tests in both, the files are compared.
  md <- base_r_compare(base_r_db("4.5.3"), base_r_db("4.6.2", summary = with_row("tcltk", coverage_examples_pct = NA)))
  expect_true(all(c("- Tests: 80.0%, then 80.0% (0.0).", "- Examples: 60.0%, then no figure.", "No file changed.") %in% section(md, "## tcltk")))
  # datasets has no share in either, unless it gets code.
  md <- base_r_compare(base_r_db("4.5.3"), base_r_db("4.6.2", summary = measured("datasets", 5, 10)))
  expect_true("- R 4.5.3 has no figures for datasets, so its files and functions can't be compared." %in% section(md, "## datasets"))
})

test_that("compiled code has its lines and its points, and no list", {
  grid <- section(base_r_compare(base_r_db("4.5.3", summary = measured("grid", 80, 100, 1500, 2000)),
                                 base_r_db("4.6.2", summary = measured("grid", 80, 100, 900, 2000))), "## grid")
  expect_true("- Lines of compiled code that they run: 1,500 of 2,000, then 900 of 2,000." %in% grid)
  expect_true("- Points by R's tests: -28.57 in all. R code, the files below: 0.00. Compiled code, which has no files here: -28.57." %in% grid)
  expect_true(all(c("No file changed.", "No function changed.") %in% grid))
})

test_that("an effect too small to read has no sign", {
  files <- function(total) lines_of("grid", c("R/a.R", "R/big.R"), c(total, 1e5), c(80, 8e4))
  md <- base_r_compare(base_r_db("4.5.3", summary = measured("grid", 80080, 100100), files = files(100)),
                       base_r_db("4.6.2", summary = with_row("grid", covr_status = "test_error", lines_total = 100101L), files = files(101)))
  expect_identical(rows_under(section(md, "## grid"), files_title), list(c("`R/a.R`", "80 of 100", "80 of 101", "0.00")))
})

test_that("the report says what its points are and what they leave out", {
  md <- base_r_compare(base_r_db("4.5.3"), base_r_db("4.6.2", summary = with_row("grid", line_pct = 70)))
  above <- paste(md[seq_len(match("## grid", md))], collapse = " ")
  expect_match(above, "none for compiled code or for R's examples", fixed = TRUE)
  expect_match(above, "(change in lines run - share in R 4.5.3 x change in lines) / all lines in R 4.6.2", fixed = TRUE)
  expect_match(above, "which the share leaves out. That makes these points too small", fixed = TRUE)
})

test_that("a name with a bar in it stays in its cell", {
  f <- function(run) functions_of("base", "R/octmode.R", "|.octmode", 10, run)
  md <- base_r_compare(base_r_db("4.5.3", functions = f(1)), base_r_db("4.6.2", summary = with_row("base", line_pct = 90), functions = f(9)))
  expect_identical(rows_under(section(md, "## base"), functions_title),
                   list(c("`\\|.octmode`", "`R/octmode.R`", "1 of 10", "9 of 10", "+8.00")))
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
