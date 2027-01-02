# R 0.49 to 2.15.3: which releases, whose file is whose, gcov's counts and those of the R code to rows, and what stops a run
# (scripts/earliest_r.R).

test_that("the releases are R's own list from 0.49 to 2.15.3, and 0.60.1", {
  expect_length(EARLIEST_R_RELEASES, 89L)
  expect_identical(anyDuplicated(EARLIEST_R_RELEASES), 0L)
  number <- earliest_r_number(EARLIEST_R_RELEASES)
  expect_false(is.unsorted(number))
  expect_true(all(number >= "0.49" & number <= "2.15.3"))
  expect_true("0.60.1" %in% EARLIEST_R_RELEASES)
  # CRAN has these two as well. They are other copies of a release that is in the list.
  expect_false(any(c("0.99.0a", "2.15.1-w") %in% EARLIEST_R_RELEASES))
})

test_that("a release is found under the name CRAN gave its file", {
  files <- c("0.49" = "R-0/R-0.49.tgz", "0.50-a1" = "R-0/R-0.50-a1.tgz", "0.60" = "R-0/R-0.60.0.tgz", "0.60.1" = "R-0/R-0.60.1.tgz",
             "1.0" = "R-1/R-1.0.0.tgz", "1.4" = "R-1/R-1.4.0.tgz", "1.5.0" = "R-1/R-1.5.0.tgz", "1.9.1" = "R-1/R-1.9.1.tgz",
             "2.0.0" = "R-2/R-2.0.0.tar.gz", "2.15.3" = "R-2/R-2.15.3.tar.gz", "3.0.0" = "R-3/R-3.0.0.tar.gz")
  expect_identical(earliest_r_archive(names(files)), unname(files))
})

test_that("a run measures the releases asked for, all and the check when none is named, and no other", {
  expect_identical(earliest_r_asked(""), c(EARLIEST_R_RELEASES, "3.0.0"))
  expect_identical(earliest_r_asked(" 1.0  2.15.3\n0.49,3.0.0 1.0"), c("1.0", "2.15.3", "0.49", "3.0.0"))
  expect_error(earliest_r_asked("1.0 1.0.0 3.0.1"), "1.0.0 and 3.0.1", fixed = TRUE)
  expect_error(earliest_r_asked("2.15.1-w"), "2.15.1-w")
})

test_that("the R code of every release is measured, and the compiled code only where the published one doesn't stay", {
  expect_identical(earliest_r_compiled(c("1.1.1", "1.2", "0.50-a1", "3.0.0", "2.15.3")), c("1.1.1", "0.50-a1", "3.0.0"))
  expect_identical(earliest_r_compiled(c("1.1.1", "2.15.3"), new_image = TRUE), c("1.1.1", "2.15.3"))
  expect_length(earliest_r_compiled(EARLIEST_R_RELEASES), 30L)
  expect_identical(earliest_r_jobs(c("1.0", "2.0.0")), paste0(
    '[{"release":"1.0","archive":"R-1/R-1.0.0.tgz","part":"compiled code"},{"release":"1.0","archive":"R-1/R-1.0.0.tgz","part":"R code"},',
    '{"release":"2.0.0","archive":"R-2/R-2.0.0.tar.gz","part":"R code"}]'))
  # GitHub takes 256 jobs of a matrix.
  releases <- earliest_r_asked("")
  expect_lte(nrow(jsonlite::fromJSON(earliest_r_jobs(releases, releases))), 256L)
})

test_that("a line counts as run when a run of it has a count, and the three shares are of the same lines", {
  arithmetic <- function(...) c("@@OBJ src/main", report("arithmetic.c", ...), report("/usr/include/bits/mathcalls.h", "300" = 5))
  dir <- measured(list(start = arithmetic("10" = 1, "11" = 0, "12" = 0, "13" = 0, "14" = 0),
                       examples = arithmetic("10" = 7, "11" = 2, "12" = 0, "13" = 0, "14" = 0),
                       tests = arithmetic("10" = 9, "11" = 0, "12" = 0, "13" = 1, "14" = 0)))
  row <- earliest_r_rows(dir, "1.3.1")$summary
  expect_identical(row$package, "base")
  expect_identical(row$compiled_lines_total, 5L)
  expect_identical(c(row$compiled_examples_covered, row$compiled_lines_covered, row$compiled_either_covered), c(2L, 2L, 3L))
  expect_identical(c(row$compiled_examples_pct, row$compiled_line_pct, row$compiled_either_pct), c(40, 40, 60))
})

test_that("from R 2.0.0 on the tests are R's own and the checks of its recommended packages, together", {
  arithmetic <- function(...) c("@@OBJ src/main", report("arithmetic.c", ...))
  runs <- list(start = arithmetic("10" = 1, "11" = 0, "12" = 0), examples = arithmetic("10" = 1, "11" = 0, "12" = 0),
               tests = arithmetic("10" = 1, "11" = 0, "12" = 0))
  # The checks' counts go on from the tests', so that they hold both.
  row <- earliest_r_rows(measured(c(runs, list(recommended = arithmetic("10" = 2, "11" = 4, "12" = 0)))), "2.0.0")$summary
  expect_identical(c(row$compiled_lines_covered, row$compiled_either_covered, row$compiled_examples_covered), c(2L, 2L, 1L))
  expect_error(earliest_r_rows(measured(runs), "2.0.0"), "R 2.0.0 has no counts of the checks of its recommended packages", fixed = TRUE)
  expect_identical(earliest_r_rows(measured(runs), "1.9.1")$summary$compiled_lines_covered, 1L)
})

# The next four have gcov's own text, from measuring the release that each names.

test_that("a grammar's lines are counted under the grammar, by whatever folder bison wrote into the parser", {
  # R 1.0
  dir <- measured(list(start = character(), tests = character(), examples = c(
    "@@OBJ src/main", "        -:    0:Source:../../../R/src/main/gram.y",
    "     4164:  159:", "   494476:  160:", "   560323:  161:", "     4926:  162:", "      889:  163:")))
  lines <- earliest_r_lines(dir, "1.3.1")
  expect_identical(unique(lines$file), "src/main/gram.y")
  expect_identical(lines$line, 159:163)
  expect_true(all(lines$examples))
})

test_that("a file compiled into two objects counts each of its lines once, and those that only one object has too", {
  # R 2.15.3
  files <- "src/library/grDevices/src/cairo/cairoFns.c"
  grDevices <- c("@@OBJ src/library/grDevices/src/cairo", "        -:    0:Source:cairoFns.c",
                 "    #####:  395:", "    #####:  397:", "    #####:  398:")
  x11 <- c("@@OBJ src/modules/X11", "        -:    0:Source:../../../src/library/grDevices/src/cairo/cairoFns.c",
           "    #####:  395:", "    #####:  397:", "    #####:  398:", "    #####:  402:", "    #####:  404:")
  row <- earliest_r_rows(measured(list(start = character(), examples = c(grDevices, x11), tests = character()), files = files, code = list(list(grDevices = c(1, 20, 30)))), "1.3.1")$summary
  expect_identical(row$package, "grDevices")
  expect_identical(c(row$compiled_lines_total, row$compiled_examples_covered), c(5L, 0L))
  # Had the module run one of them, it would be run.
  x11 <- sub("#####:  397", "    3:  397", x11, fixed = TRUE)
  row <- earliest_r_rows(measured(list(start = character(), examples = c(grDevices, x11), tests = character()), files = files, code = list(list(grDevices = c(1, 20, 30)))), "1.3.1")$summary
  expect_identical(c(row$compiled_lines_total, row$compiled_examples_covered), c(5L, 1L))
})

test_that("a file whose object was never loaded counts with all its lines", {
  # R 0.60, where no example loads mva
  dir <- measured(list(start = character(), examples = c(
    "@@OBJ src/library/eda/src-c", "        -:    0:Source:line.c", "       14:    4:", "       14:    5:", "       14:    9:",
    "@@OBJ src/library/mva/src-c", "        -:    0:Source:dblcen.c", "    #####:    6:", "    #####:   10:")),
    facts = c("system\tgcov\tgcov 4.3.2", "system\tlocale\tC", "examples\tbase\tok", "tests\tall\tnone"),
    files = c("src/library/eda/src/line.c", "src/library/eda/src-c/line.c", "src/library/mva/src/dblcen.c", "src/library/mva/src-c/dblcen.c"),
    code = list(list(eda = c(1, 20, 30))))
  rows <- earliest_r_rows(dir, "0.60")$summary
  expect_identical(rows$package, c("eda", "mva"))
  expect_identical(rows$compiled_lines_total, 3:2)
  expect_identical(rows$compiled_examples_pct, c(100, 0))
})

test_that("Fortran that R has as C too is counted as the C that is compiled, and only there", {
  # R 0.50-a4 copies src/appl.c into src/appl, and has another fmin.c in src/math.
  dir <- measured(list(start = character(), examples = c(
    "@@OBJ src/appl", "        -:    0:Source:fmin.c", "        1:   44:", "        1:   54:", "        1:   59:",
    "@@OBJ src/appl", "        -:    0:Source:blas.c", "    #####:   35:", "    #####:   42:",
    "@@OBJ src/math", "        -:    0:Source:fmin.c", "     4185:   23:", "     4185:   24:")),
    facts = c("system\tgcov\tgcov 4.3.2", "system\tlocale\tC", "examples\tbase\tok", "tests\tall\tnone"),
    files = c("src/appl.c/blas.c", "src/appl.f/blas.f", "src/appl.c/fmin.c", "src/appl.f/fmin.f", "src/math/fmin.c"))
  lines <- earliest_r_lines(dir, "0.50-a4")
  expect_identical(unique(lines$file), c("src/appl.c/fmin.c", "src/appl.c/blas.c", "src/math/fmin.c"))
  expect_identical(unique(lines$package), "base")
  expect_identical(c(nrow(lines), sum(lines$examples)), c(7L, 5L))
})

test_that("a file is R's own when its source archive has it, by whatever name gcov gives it", {
  shipped <- c("src/main/gram.y", "src/main/gram.c", "src/main/main.c", "src/appl.c/blas.c", "src/appl.f/blas.f", "src/appl/fft.c",
               "src/library/eda/src-c/line.c", "src/library/ctest/src/loglin.c", "src/library/mva/src/loglin.c", "tests/foo.c")
  file <- function(folder, named) earliest_r_source_file(folder, named, shipped)
  # The parsers that bison wrote name the grammar by the folder of the one who ran it.
  expect_identical(file("src/main", "gram.y"), "src/main/gram.y")
  expect_identical(file("src/main", "../../../R/src/main/gram.y"), "src/main/gram.y")
  expect_identical(file("src/main", "/home/someone/R/src/main/./gram.y"), "src/main/gram.y")
  # R 0.50 to 0.61 has its Fortran as C too, in a folder of its own, and copies it to where it is compiled.
  expect_identical(file("src/appl", "blas.c"), "src/appl.c/blas.c")
  expect_identical(file("src/library/eda/src", "line.c"), "src/library/eda/src-c/line.c")
  expect_identical(file(c("src/main", "src/main"), c("main.c", "../appl/fft.c")), c("src/main/main.c", "src/appl/fft.c"))
  # Two files of that name: no telling which. A system header, a file that the build made, and a test are not R's code.
  expect_identical(file("src/library/ts/src", "loglin.c"), NA_character_)
  expect_identical(file("src/main", "/usr/include/stdlib.h"), NA_character_)
  expect_identical(file("src/main", "Rconfig.h"), NA_character_)
  expect_identical(file("tests", "foo.c"), NA_character_)
})

test_that("code belongs to the package whose folder holds it, those R no longer has too, and R's own folders to base", {
  expect_identical(earliest_r_owner(c("src/main/eval.c", "src/math/fround.c", "src/applc/approx.c", "src/appl.c/blas.c", "src/graphics/graphics.c",
                                      "src/library/eda/src-c/line.c", "src/library/mva/src/hclust.f", "src/library/stats/src/optim.c",
                                      "src/include/Rinlinedfuns.h", "src/modules/X11/devX11.c", "src/appl.f/blas.f")),
                   c(rep("base", 5), "eda", "mva", "stats", NA, NA, NA))
  # covr's releases keep their own list.
  expect_identical(base_r_owner(c("src/library/mva/src/hclust.f", "src/math/fround.c")), c(NA_character_, NA_character_))
})

test_that("code of a package that no list knows stops the release", {
  dir <- measured(list(start = character(), examples = c("@@OBJ src/library/other/src", report("step.c", "1" = 1)), tests = character()),
                  files = "src/library/other/src/step.c")
  expect_error(earliest_r_rows(dir, "1.3.1"), "R 1.3.1 has compiled code of a package that is not listed: src/library/other/src/step.c", fixed = TRUE)
})

test_that("a row has R's columns, with covr's shares of both kinds of code, and no covr", {
  # Ten lines of compiled code, of which covr leaves out two with a bracket alone. The examples ran five, one of these among them.
  code <- function(run) c("@@OBJ src/main", report("arithmetic.c", stats::setNames(as.integer(1:10 <= run), 1:10)))
  dir <- measured(list(start = character(), examples = code(5), tests = code(6)), files = "src/main/arithmetic.c",
                  code = list(no_lines = list("src/main/arithmetic.c" = c(2, 10, 99))))
  row <- earliest_r_rows(dir, "1.3.1")$summary
  known <- list(package = "base", version = "1.3.1", catalogue = "r", r_version = "1.3.1", gcov_version = "gcov (Debian 4.3.2-1.1) 4.3.2",
                locale = "C", covr_status = "ok", tests_passed = TRUE, fail_reason = NA_character_, attempts = 1L, run_seconds = 200,
                lines_total = 40L, lines_covered = 30L, lines_missed = 10L, expr_total = 50L, expr_covered = 35L, expr_missed = 15L,
                compiled_lines_total = 10L, compiled_lines_covered = 6L, compiled_line_pct = 60, compiled_examples_covered = 5L, compiled_examples_pct = 50,
                compiled_either_covered = 6L, compiled_either_pct = 60, lines_examples_covered = 20L, lines_either_covered = 30L,
                # 30 of 40 and 5 of 8, 35 of 50 and 6 of 10, and 20 of 40 and 4 of 8.
                line_pct = round(100 * 35 / 48, 4), coverage_tests_pct = round(100 * 35 / 48, 4), expr_pct = round(100 * 41 / 60, 4), coverage_examples_pct = 50)
  expect_identical(as.list(row[names(known)]), known)
  empty <- c("covr_version", "seed", "coverage_vignettes_pct", "functions_not_measured", "example_pages", "example_pages_ok")
  expect_true(all(is.na(row[empty])))
  expect_length(row, length(known) + length(empty))
  # As for R 3.0.0 and later, by the same code.
  r <- list("src/library/base/R/f.R" = "f <- function(x) x + 1")
  run <- fake_base_r(withr::local_tempdir(), r = r, tests = "f(1)", examples = "f(1)", compiled = list("src/main/eval.c" = list(examples = 1, tests = 1)))
  theirs <- base_r_rows(run$examples, run$tests, info = list(packages = setdiff(BASE_R_PACKAGES, "datasets"), excluded = list(), no_srcref = character()),
                        failures = list(examples = character(), tests = character(), general = character()), meta = list(r_version = "4.6.2", run_seconds = 1))
  expect_setequal(c(names(theirs$summary), "example_pages", "example_pages_ok", "lines_examples_covered", "lines_either_covered"), names(row))
  ours <- earliest_r_rows(dir, "1.3.1")
  expect_identical(lapply(ours[c("file", "func")], function(d) sort(names(d))), lapply(theirs[c("file", "func")], function(d) sort(names(d))))
})

test_that("a package without compiled code has a row with its R code alone, and one without R code its compiled code", {
  code <- c("@@OBJ src/library/mva/src", report("dblcen.c", "5" = 2, "6" = 0))
  dir <- measured(list(start = character(), examples = code, tests = code), code = list(list(tools = c(1, 20, 30))))
  x <- earliest_r_rows(dir, "1.9.1")
  expect_identical(x$summary$package, c("mva", "tools"))
  tools <- x$summary[2, ]
  # As in the rows from 3.0.0 on: no line, and no share.
  compiled <- grep("^compiled_", names(tools), value = TRUE)
  none <- as.list(stats::setNames(ifelse(endsWith(compiled, "_pct"), NA, 0), compiled))
  expect_equal(as.list(tools[compiled]), none)
  run <- fake_base_r(withr::local_tempdir(), r = list("src/library/tools/R/f.R" = "f <- function(x) x + 1"), tests = "f(1)", examples = "f(1)", compiled = list())
  theirs <- base_r_rows(run$examples, run$tests, info = list(packages = setdiff(BASE_R_PACKAGES, "datasets"), excluded = list(), no_srcref = character()),
                        failures = list(examples = character(), tests = character(), general = character()), meta = list(r_version = "4.6.2", run_seconds = 1))$summary
  expect_equal(as.list(theirs[theirs$package == "tools", compiled]), none)
  expect_identical(c(tools$lines_total, tools$lines_covered, tools$line_pct, tools$coverage_examples_pct), c(40, 30, 75, 50))
  mva <- x$summary[1, ]
  expect_identical(unlist(mva[c("lines_total", "lines_covered", "lines_examples_covered", "lines_either_covered", "expr_total", "compiled_lines_total")], use.names = FALSE),
                   c(0L, 0L, 0L, 0L, 0L, 2L))
  expect_identical(c(mva$line_pct, mva$compiled_line_pct), c(50, 50))
  # Files and functions are of the R code alone.
  expect_equal(x$file, data.frame(package = "tools", version = "1.9.1", file = "R/a.R", lines_covered = 30L, lines_total = 40L, coverage_pct = 75))
  expect_identical(x$func[c("package", "version", "label", "lines_covered")], data.frame(package = "tools", version = "1.9.1", label = c("f", "g"), lines_covered = c(20L, 10L)))
})

test_that("R code that wasn't counted stops the release, and so does a build that differs from the other one", {
  rows <- function(change) {
    dir <- sound()
    change(file.path(dir, "r-code"))
    earliest_r_rows(dir, "1.3.1")
  }
  expect_error(rows(function(d) unlink(d, recursive = TRUE)), "R 1.3.1 has no counts of its R code", fixed = TRUE)
  expect_error(rows(function(d) {
    x <- utils::read.delim(file.path(d, "packages.tsv"))
    utils::write.table(transform(x, tests_covered = NA), file.path(d, "packages.tsv"), sep = "\t", na = "", quote = FALSE, row.names = FALSE)
  }), "R 1.3.1 has tests in one of its two builds alone", fixed = TRUE)
  expect_error(rows(function(d) writeLines("file\tlines\nsrc/main/main.c\t", gzfile(file.path(d, "no-lines.tsv.gz")))),
               "covr's rule was not asked about the lines of src/main/arithmetic.c", fixed = TRUE)
})

test_that("a package whose examples stopped or whose own test failed says so, with its pages", {
  code <- c("@@OBJ src/main", report("arithmetic.c", "1" = 1), "@@OBJ src/library/mva/src", report("dblcen.c", "5" = 2))
  dir <- measured(list(start = character(), examples = code, tests = code),
                  facts = c("system\tgcov\tgcov 4.3.2", "system\tlocale\tC", "examples\tbase\tstopped: Error in write.dcf()", "pages\tbase\t300 of 301",
                            "examples\tmva\tok", "tests\tall\ttest-Specific", "failed\ttests/reg-tests\tError", "own-failed\tmva\thclust.R: Error"))
  rows <- earliest_r_rows(dir, "1.3.1")$summary
  expect_identical(rows$covr_status, c("test_error", "test_error"))
  expect_identical(rows$tests_passed, c(FALSE, FALSE))
  expect_identical(rows$fail_reason, c("R's examples failed for base", "R's tests failed for mva"))
  expect_identical(rows$example_pages, c(301L, NA))
  expect_identical(rows$example_pages_ok, c(300L, NA))

  # A package can fail in the build with counters alone. Its row says that too.
  dir <- sound()
  write(c("own-failed\tbase\thclust.R: Error"), file.path(dir, "r-code", "facts.tsv"), append = TRUE)
  row <- earliest_r_rows(dir, "1.3.1")$summary
  expect_identical(c(row$covr_status, row$fail_reason), c("test_error", "R's tests failed for base, with counters in R's source and not without"))
})

test_that("a failed check of one of R's own packages is in that package's row, like a failed test", {
  rows <- function(steps, facts = character()) {
    dir <- sound(envir = parent.frame())
    r_code_kept(dir, list(base = c(1, 20, 30), tools = c(1, 20, 30)))
    write(steps, file.path(dir, "r-code", "steps.tsv"), append = TRUE)
    write(facts, file.path(dir, "r-code", "facts.tsv"), append = TRUE)
    earliest_r_rows(dir, "1.3.1")$summary[c("package", "covr_status", "tests_passed", "fail_reason")]
  }
  got <- rows(c("check-tools 20 1", "check-Matrix 5 1"))
  expect_identical(got$covr_status, c("ok", "test_error"))
  expect_identical(got$tests_passed, c(TRUE, FALSE))
  # Only the build with counters runs these checks.
  expect_identical(got$fail_reason, c(NA, "R's check of tools failed; it is run with counters in R's source alone"))
  expect_identical(rows("check-tools 20 1", "own-failed\ttools\tx.R: Error")$fail_reason[2],
                   "R's tests failed for tools, with counters in R's source and not without; R's check of tools failed; it is run with counters in R's source alone")
})

test_that("a release that has no tests has no figure for them, and either is the examples", {
  dir <- measured(list(start = character(), examples = c("@@OBJ src/main", report("arithmetic.c", "1" = 1, "2" = 0))),
                  facts = c("system\tgcov\tgcov 4.3.2", "system\tlocale\tC", "examples\tbase\tok", "tests\tall\tnone"))
  row <- earliest_r_rows(dir, "0.61.3")$summary
  expect_identical(list(row$compiled_lines_covered, row$compiled_line_pct), list(NA_integer_, NA_real_))
  expect_identical(list(row$compiled_lines_total, row$compiled_either_covered, row$compiled_either_pct), list(2L, 1L, 50))
  expect_true(all(is.na(row[c("line_pct", "expr_pct", "lines_covered", "lines_missed", "expr_covered", "expr_missed", "coverage_tests_pct")])))
  expect_identical(list(row$lines_total, row$expr_total, row$coverage_examples_pct), list(40L, 50L, 50))
  expect_identical(list(row$lines_examples_covered, row$lines_either_covered), list(20L, 20L))
  expect_null(earliest_r_rows(dir, "0.61.3")$file)
  # stepfun never had compiled code: none of no lines. What no test ran stays empty here too, since who reads the rows
  # takes a release with a count for one that has tests.
  r_code_kept(dir, list(base = c(1, 20, 30), stepfun = c(0, 3, 0)))
  stepfun <- earliest_r_rows(dir, "0.61.3")$summary[2, ]
  expect_identical(unlist(stepfun[c("compiled_lines_total", "compiled_lines_covered", "compiled_examples_covered", "compiled_either_covered")], use.names = FALSE), c(0L, NA, 0L, 0L))
})

faults_of <- function(dir, release = "1.3.1") earliest_r_faults(earliest_r_rows(dir, release), release)

test_that("a release that was measured whole has no fault", {
  expect_identical(faults_of(sound()), character())
})

test_that("a release whose R did nothing is refused", {
  no_change <- c("@@OBJ src/main", report("arithmetic.c", stats::setNames(as.integer(1:40 <= 2), 1:40)))
  expect_match(faults_of(sound(examples = no_change)), "R 1.3.1: R's examples ran 2 lines of base, and starting R runs 1", fixed = TRUE)
  expect_match(faults_of(sound(tests = no_change)), "R 1.3.1: R's tests ran 2 lines of base, and starting R runs 1", fixed = TRUE)
  facts <- function(...) {
    dir <- sound(envir = parent.frame())
    writeLines(c("system\tgcov\tgcov 4.3.2", "system\tlocale\tC", "system\timage\tabc", ...), file.path(dir, "facts.tsv"))
    faults_of(dir)
  }
  expect_match(facts("examples\tbase\tok", "tests\tall\ttest-Reg", "system\tversion\t1.3.0"), "it says that it is R 1.3.0", fixed = TRUE)
  expect_match(facts("examples\tbase\tok", "tests\tall\ttest-Reg"), "it doesn't say which R it is", fixed = TRUE)
  expect_match(facts("system\tversion\t1.3.1", "examples\tbase\tstopped: ", "pages\tbase\t0 of 12", "tests\tall\ttest-Reg"),
               "none of the 12 help pages of base ended well", fixed = TRUE)
  expect_match(facts("system\tversion\t1.3.1", "tests\tall\ttest-Reg"), "no examples were run", fixed = TRUE)
})

test_that("a release's name without its last .0 is the version that R says", {
  dir <- sound()
  for (f in file.path(dir, c("facts.tsv", "r-code/facts.tsv"))) writeLines(sub("1.3.1", "1.3.0", readLines(f)), f)
  expect_identical(faults_of(dir, "1.3"), character())
})

test_that("a step that its time limit ended is a fault, and so are tests without counts", {
  dir <- sound()
  write("test-Reg 2400 124", file.path(dir, "steps.tsv"), append = TRUE)
  expect_match(faults_of(dir), "R 1.3.1: ended by its time limit: test-Reg", fixed = TRUE)
  dir <- sound()
  file.remove(file.path(dir, "gcov-tests.txt.gz"))
  expect_error(earliest_r_rows(dir, "1.3.1"), "R 1.3.1 has no counts of its tests", fixed = TRUE)
})

test_that("the build with counters in the R code is held to the same: it did more than start, and no step was cut short", {
  code <- function(...) {
    dir <- sound(envir = parent.frame())
    r_code_kept(dir, ...)
    faults_of(dir)
  }
  expect_identical(code(), character())
  expect_identical(code(list(base = c(5, 6, 30))), "R 1.3.1: its R code: R's examples ran 6 lines of base, and starting R runs 5")
  expect_identical(code(list(base = c(5, 30, 6))), "R 1.3.1: its R code: R's tests ran 6 lines of base, and starting R runs 5")
  expect_identical(code(list(base = c(1, 20, 30), stepfun = c(0, 0, 0))), "R 1.3.1: its R code: neither its examples nor its tests ran a line of stepfun")
  facts <- readLines(file.path(sound(), "facts.tsv"))
  expect_identical(code(facts = sub("1.3.1", "1.3.0", facts)), "R 1.3.1: its R code: it says that it is R 1.3.0")
  expect_identical(code(facts = c(sub("ok$", "stopped: Error", facts), "pages\tbase\t0 of 12")), "R 1.3.1: its R code: none of the 12 help pages of base ended well")
  expect_identical(code(facts = sub("abc", "def", facts)), "R 1.3.1: its compiled code and its R code were measured in two images")
  dir <- sound()
  write("check-tools 1200 124", file.path(dir, "r-code", "steps.tsv"), append = TRUE)
  expect_identical(faults_of(dir), "R 1.3.1: its R code: ended by its time limit: check-tools")
})

test_that("more than a hundredth of a package's lines without a count, or without a counter, is a fault", {
  faults <- function(..., package = "base", release = "1.3.1") {
    dir <- sound(envir = parent.frame())
    d <- rbind(...)
    packages <- list(base = c(1, 200, 300))
    packages[[package]] <- c(1, 200, 300)
    # 400 lines, so that a hundredth are 4.
    r_code_kept(dir, packages, differences = data.frame(package = package, name = d[, 1], what = d[, 2], lines = as.integer(d[, 3])), size = 400L)
    faults_of(dir)
  }
  expect_identical(faults(c("f", "gone", 4), c("g", "new", 4)), character())
  expect_identical(faults(c("f", "gone", 2), c("g", "gone", 3)), "R 1.3.1: its R code: 5 of the 400 lines of base: lines have a counter and are not in the count (g, f)")
  expect_identical(faults(c("f", "new", 5)), "R 1.3.1: its R code: 5 of the 400 lines of base: lines are in the R that was built and have no counter (f)")
  # What methods has only to build itself is known, by name.
  expect_identical(faults(c("makeGeneric", "gone", 90), c("f", "gone", 4), package = "methods"), character())
  expect_match(faults(c("makeGeneric", "gone", 90), c("f", "gone", 5), package = "methods"), "5 of the 400 lines of methods: .* [(]f[)]$")
  expect_match(faults(c("makeGeneric", "gone", 90)), "90 of the 400 lines of base")
})

test_that("counts that are cut off, or that lack a part of R, are a fault", {
  # Each run names every line that can run. Here the tests' text ends in the middle.
  half <- c("@@OBJ src/main", report("arithmetic.c", stats::setNames(rep(1L, 20), 1:20)))
  expect_identical(faults_of(sound(tests = half)), "R 1.3.1: its counts of the tests have 20 of the 40 lines that can run")
  # One line in 173,165 differs in R 2.15.3.
  lines <- function(run, n = 2000) c("@@OBJ src/main", report("arithmetic.c", stats::setNames(as.integer(seq_len(n) <= run), seq_len(n))))
  expect_identical(faults_of(sound(start = lines(10, 1999), examples = lines(200), tests = lines(300))), character())
  # All of src/main, then all of base.
  nmath <- function(run) sub("src/main", "src/nmath", sub("arithmetic.c", "fround.c", c("@@OBJ src/main", report("arithmetic.c", stats::setNames(as.integer(1:40 <= run), 1:40)))))
  dir <- measured(list(start = nmath(1), examples = nmath(20), tests = nmath(30)), files = c("src/main/arithmetic.c", "src/nmath/fround.c"))
  expect_identical(faults_of(dir), "R 1.3.1: it has no compiled code of src/main")
  mva <- lapply(list(start = 1, examples = 20, tests = 30), function(n) c("@@OBJ src/library/mva/src", report("dblcen.c", stats::setNames(as.integer(1:40 <= n), 1:40))))
  expect_match(faults_of(measured(mva, code = list(list(base = c(1, 20, 30), mva = c(1, 20, 30))))), "it has no compiled code of src/main", fixed = TRUE, all = FALSE)
  # A package with compiled code has R code too, and so has one whose source has files of it.
  both <- function(run) c("@@OBJ src/main", report("arithmetic.c", stats::setNames(as.integer(1:40 <= run), 1:40)), "@@OBJ src/library/mva/src", report("dblcen.c", "5" = 1))
  dir <- measured(list(start = both(1), examples = both(20), tests = both(30)))
  expect_identical(faults_of(dir), "R 1.3.1: its R code: it has none of mva")
  write(c("src/library/eda/R/line.R", "src/library/datasets/R/zzz.R"), file.path(dir, "files.txt"), append = TRUE)
  expect_identical(faults_of(dir), "R 1.3.1: its R code: it has none of eda, mva")
  # The lines of the R code and the sums made of them are of one count.
  dir <- sound()
  path <- file.path(dir, "r-code", "lines.tsv.gz")
  lines <- utils::read.delim(path)
  utils::write.table(lines[1:25, ], gzfile(path), sep = "\t", quote = FALSE, row.names = FALSE)
  expect_identical(faults_of(dir), "R 1.3.1: its R code: its lines and the sums made of them differ for base")
})

test_that("a package that neither examples nor tests run is a fault, unless config.R says why", {
  lines <- function(run) c("@@OBJ src/main", report("arithmetic.c", stats::setNames(as.integer(1:40 <= run), 1:40)),
                           "@@OBJ src/library/mva/src", report("dblcen.c", "5" = 0, "6" = 0))
  runs <- list(start = lines(1), examples = lines(20), tests = lines(30))
  code <- function(package) list(stats::setNames(list(c(1, 20, 30), c(1, 20, 30)), c("base", package)))
  expect_match(faults_of(measured(runs, code = code("mva"))), "R 1.3.1: neither its examples nor its tests ran a line of mva", fixed = TRUE)
  faults <- function(release) {
    dir <- measured(runs, facts = c("system\tgcov\tgcov 4.3.2", "system\tlocale\tC", "system\timage\tabc", paste0("system\tversion\t", sub("-.*$", "", release)),
                                    "examples\tbase\tok", "tests\tall\tfunsets"), code = code("mva"))
    faults_of(dir, release)
  }
  expect_identical(faults("0.61.3"), character())
  expect_identical(faults("0.50-a4"), character())
  expect_match(faults("0.62.4"), "ran a line of mva", fixed = TRUE)
  # eda's examples ran in 0.50-a4, and not in 0.50-a1.
  runs <- lapply(runs, sub, pattern = "library/mva/src", replacement = "library/eda/src")
  eda <- function(release) {
    dir <- measured(runs, facts = c("system\tgcov\tgcov 4.3.2", "system\tlocale\tC", "system\tversion\t0.50", "examples\tbase\tok", "tests\tall\tfunsets"),
                    files = c("src/main/arithmetic.c", "src/library/eda/src/dblcen.c"), code = code("eda"))
    faults_of(dir, release)
  }
  expect_identical(eda("0.50-a1"), character())
  expect_match(eda("0.50-a4"), "ran a line of eda", fixed = TRUE)
  expect_true(all(c(EARLIEST_R_NOT_RUN$first, EARLIEST_R_NOT_RUN$last) %in% EARLIEST_R_RELEASES))
  expect_true(all(nzchar(EARLIEST_R_NOT_RUN$why)))
  expect_true(all(EARLIEST_R_NOT_RUN$package %in% c(BASE_R_PACKAGES, EARLIEST_R_GONE)))
  # What is known of the one kind of code says nothing of the other.
  dir <- sound()
  noted <- sub("1.3.1", "1.9.1", readLines(file.path(dir, "facts.tsv")))
  writeLines(noted, file.path(dir, "facts.tsv"))
  r_code_kept(dir, list(base = c(1, 20, 30), nls = c(0, 0, 0)))
  expect_identical(faults_of(dir, "1.9.1"), character())
  expect_match(faults_of(dir, "1.8.1"), "its R code: neither its examples nor its tests ran a line of nls", all = FALSE)
})

test_that("a package whose C code was not built is a fault", {
  # R 1.1 to 1.4.1 look for Tk's headers where Debian doesn't have them, and go on without tcltk.
  dir <- sound()
  cat("src/library/tcltk/src/tcltk.c\nsrc/library/tcltk/src/tcltk.h\nsrc/library/ts/R/ts.R\n", file = file.path(dir, "files.txt"), append = TRUE)
  r_code_kept(dir, list(base = c(1, 20, 30), tcltk = c(1, 20, 30), ts = c(1, 20, 30)))
  expect_match(faults_of(dir), "R 1.3.1: its build left out the compiled code of tcltk", fixed = TRUE)
  expect_length(faults_of(dir), 1L)
})

table_in <- function(path, table, where = "1") {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbGetQuery(con, sprintf("SELECT * FROM %s WHERE %s ORDER BY version, package_or_run", table, where) |>
                    sub(pattern = ", package_or_run", replacement = if (table == "earliest_r_measured") "" else ", package"))
}

rows_in <- function(path, what = "version, package, compiled_examples_pct") {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbGetQuery(con, sprintf("SELECT %s FROM coverage_summary ORDER BY version, package", what))
}

test_that("a run's rows go into the group's shard, each release's in place of all it had", {
  shard <- earliest_r_run_db(c("1.0", "1.0.1"))
  changed <- function(d) transform(d, lines_covered = 31L, compiled_examples_covered = compiled_examples_covered + 1L)
  expect_identical(earliest_r_merge(earliest_r_run_db(c("1.0.1", "2.0.0"), changed, run = "8"), shard, accepted = "1.0.1:examples=52.5"), c("1.0.1", "2.0.0"))
  expect_identical(rows_in(shard, "version, package, lines_covered, compiled_examples_covered"),
                   data.frame(version = c("1.0", "1.0.1", "2.0.0"), package = "base", lines_covered = c(30L, 31L, 31L), compiled_examples_covered = c(20L, 21L, 21L)))
  # With its files and functions, and what each run noted.
  expect_identical(table_in(shard, "coverage_file")$version, c("1.0", "1.0.1", "2.0.0"))
  expect_identical(table_in(shard, "coverage_function")$version, rep(c("1.0", "1.0.1", "2.0.0"), each = 2))
  expect_identical(table_in(shard, "earliest_r_code")$version, c("1.0", "1.0.1", "2.0.0"))
  expect_identical(table_in(shard, "earliest_r_measured")[c("version", "run")], data.frame(version = c("1.0", "1.0.1", "2.0.0"), run = c("7", "8", "8")))
  first <- withr::local_tempfile(fileext = ".db")
  earliest_r_merge(earliest_r_run_db("1.3"), first)
  expect_identical(rows_in(first)$version, "1.3")
  expect_identical(nrow(table_in(first, "coverage_function")), 2L)
})

test_that("a release that the run didn't measure keeps every row, and from 1.2.0 on the compiled code keeps its figures", {
  # The shard as it was published: compiled code alone.
  shard <- earliest_r_run_db(c("1.0", "1.1.1", "1.2", "2.15.3"), code = FALSE)
  before <- lapply(stats::setNames(nm = c("coverage_summary", "earliest_r_measured")), function(t) table_in(shard, t))
  run <- earliest_r_run_db(c("1.1.1", "2.15.3"), function(d) {
    rbind(d, transform(d[d$version == "2.15.3", ], package = "tools", compiled_lines_total = 0L, compiled_lines_covered = 0L, compiled_examples_covered = 0L,
                       compiled_either_covered = 0L))
  }, run = "8")
  earliest_r_merge(run, shard)
  after <- table_in(shard, "coverage_summary")
  # As text, since a column without a value has another type in R.
  only <- function(d, which, columns = names(d)) lapply(d[which(d), columns], as.character)
  not_measured <- function(d) d$version %in% c("1.0", "1.2")
  expect_identical(only(after, not_measured), only(before$coverage_summary, not_measured))
  later <- function(d) earliest_r_number(d$version) >= "1.2.0" & d$package == "base"
  of_compiled <- c("package", "version", EARLIEST_R_OF_COMPILED, "example_pages", "example_pages_ok")
  expect_identical(only(after, later, of_compiled), only(before$coverage_summary, later, of_compiled))
  # What is new is the R code, with a row for a package that has nothing else.
  new <- after[after$version == "2.15.3", ]
  expect_identical(new$package, c("base", "tools"))
  expect_identical(new$lines_total, c(40L, 40L))
  noted <- table_in(shard, "earliest_r_measured")
  expect_identical(noted$run[match(c("1.0", "1.1.1", "1.2", "2.15.3"), noted$version)], c("7", "8", "7", "8"))
  expect_identical(noted$failed_with_counters[match(c("1.0", "1.1.1"), noted$version)], c(NA, ""))

  # One line more or less stops it there, and no word of fewer points lets it through.
  same <- file_sha256(shard)
  other <- function(release, change, accepted = character()) earliest_r_merge(earliest_r_run_db(release, change, run = "9"), shard, accepted)
  one_more <- function(d) transform(d, compiled_lines_covered = compiled_lines_covered + 1L)
  expect_error(other("1.2", function(d) transform(d, compiled_examples_pct = 50.0001)), 'would change published figures of compiled code: R 1.2 (other counts of base). Look at them. This accepts them, and no others: -f accept_changes="1.2=75.0"', fixed = TRUE)
  # Before that R is measured again with more memory: 2 points and more have to be accepted, less not. 1 of 40 lines is 2.5.
  expect_error(other(c("1.0", "1.1.1"), one_more, "1.0=77.5"), 'R 1.1.1 (tests from 75.0 to 77.5). Look at them. This accepts them, and no others: -f accept_changes="1.0=77.5 1.1.1=77.5"', fixed = TRUE)
  expect_error(other("1.0", one_more, "1.0.0=77.5"), "no release to accept changes of: 1.0.0", fixed = TRUE)
  # A release's name alone would accept any change of it.
  for (wrong in c("1.0", "1.0=", "1.0:pages=3")) expect_error(other("1.0", one_more, wrong), sprintf("accept_changes has \"%s\"", wrong), fixed = TRUE)
  # And a package never goes away.
  expect_error(other("2.15.3", identity), "lacks what the shard has: tools of R 2.15.3", fixed = TRUE)
  expect_identical(file_sha256(shard), same)
  # What is accepted is one share of it, within half a point, and no other.
  expect_error(other("1.0", one_more, "1.0=77"), NA)
  expect_error(other("1.0", function(d) transform(one_more(d), compiled_lines_covered = 36L), "1.0=77.5"), "R 1.0 (tests from 77.5 to 90.0, and not the 77.5 that were accepted)", fixed = TRUE)
  expect_error(other("1.0", function(d) transform(one_more(d), compiled_examples_covered = 29L), "1.0=77.5"), "R 1.0 (examples from 50.0 to 72.5)", fixed = TRUE)
  expect_error(other("1.2", function(d) transform(one_more(d), compiled_examples_covered = 29L), "1.2=77.5"),
               'R 1.2 (examples from 50.0 to 72.5). Look at them. This accepts them, and no others: -f accept_changes="1.2:examples=72.5 1.2=77.5"', fixed = TRUE)
  expect_identical(table_in(shard, "coverage_summary", "version = '1.0'")$compiled_lines_covered, 31L)
  less <- function(d) transform(d, compiled_lines_total = 400L, compiled_lines_covered = 307L, compiled_examples_covered = 200L, compiled_either_covered = 307L)
  base <- function(d) transform(d, compiled_lines_total = 400L, compiled_lines_covered = 300L, compiled_examples_covered = 200L, compiled_either_covered = 300L)
  shard <- earliest_r_run_db("1.0", base, code = FALSE)
  expect_identical(other("1.0", less), "1.0")
})

test_that("a run without the counts of the R code doesn't reach the shard", {
  shard <- earliest_r_run_db("1.3")
  expect_error(earliest_r_merge(earliest_r_run_db("1.3.1", code = FALSE), shard), "has no counts of the R code of 1.3.1", fixed = TRUE)
})

test_that("rows that lack a part of their figures don't reach the shard, whatever is accepted", {
  shard <- earliest_r_run_db(c("0.62", "1.0", "1.3.1"), code = FALSE)
  same <- file_sha256(shard)
  refused <- function(fault, change = identity, release = "1.0", edit = NULL) {
    run <- earliest_r_run_db(release, change, run = "8")
    if (!is.null(edit)) {
      con <- DBI::dbConnect(RSQLite::SQLite(), run)
      DBI::dbExecute(con, edit)
      DBI::dbDisconnect(con)
    }
    expect_error(earliest_r_merge(run, shard, paste0(release, c("=0", ":examples=0", ":either=0"))), fault, fixed = TRUE)
    expect_identical(file_sha256(shard), same)
  }
  empty <- function(...) function(d) {
    d[c(...)] <- NA
    d
  }
  # All of its compiled code, a part of it, the R code, and a share.
  refused("has nothing in compiled_lines_total, compiled_examples_covered, compiled_either_covered, compiled_lines_covered, compiled_examples_pct, compiled_either_pct, compiled_line_pct of base 1.0",
          empty(EARLIEST_R_OF_COMPILED[3:9]))
  refused("has nothing in compiled_examples_covered of base 1.0", empty("compiled_examples_covered"))
  refused("has nothing in compiled_line_pct of base 1.0", empty("compiled_line_pct"))
  refused("has nothing in gcov_version of base 1.0", empty("gcov_version"))
  refused("has nothing in lines_either_covered of base 1.0", empty("lines_either_covered"))
  refused("has nothing in line_pct, expr_pct of base 1.0", empty("line_pct", "expr_pct"))
  # What no test ran is empty for a release without tests alone.
  tests <- c("line_pct", "expr_pct", "lines_covered", "lines_missed", "expr_covered", "expr_missed", "coverage_tests_pct", "compiled_line_pct", "compiled_lines_covered")
  refused("has nothing in compiled_lines_covered, compiled_line_pct, lines_covered, line_pct, coverage_tests_pct, expr_covered, expr_pct of base 1.0", empty(tests))
  refused("has no rows of file for base 1.0", edit = "DELETE FROM coverage_file")
  refused("has no rows of function for base 1.3.1", release = "1.3.1", edit = "DELETE FROM coverage_function")
  # Its counts of the R code are beside the rows, and are the same.
  two <- function(d) rbind(d, transform(d, package = "tools"))
  refused("has other counts of the R code of tools 1.0 in earliest_r_code", two, edit = "DELETE FROM earliest_r_code WHERE package = 'tools'")
  refused("has other counts of the R code of base 1.0 in earliest_r_code", edit = "UPDATE earliest_r_code SET either_covered = 29")
  # A package without any compiled code has no share of it, and one without lines of R code none of these.
  none <- function(d) rbind(d, transform(d, package = "stats4", compiled_lines_total = 0L, compiled_lines_covered = 0L, compiled_examples_covered = 0L, compiled_either_covered = 0L,
                                         compiled_line_pct = NA, compiled_examples_pct = NA, compiled_either_pct = NA))
  refused("has nothing in compiled_lines_covered of stats4 1.0", function(d) { d <- none(d); d$compiled_lines_covered[2] <- NA; d })
  expect_identical(earliest_r_merge(earliest_r_run_db("0.62", empty(tests), run = "8"), shard), "0.62")
  expect_identical(earliest_r_merge(earliest_r_run_db("1.0", none, run = "8"), shard), "1.0")
  expect_identical(earliest_r_merge(earliest_r_run_db("0.62", function(d) empty(tests)(none(d)), run = "9"), shard), "0.62")
})

test_that("the rows of files and functions that a release no longer has go with its old rows", {
  # R 0.62 came without tests, and has none of these.
  shard <- earliest_r_run_db(c("0.62", "1.0"))
  run <- earliest_r_run_db("0.62", run = "8")
  con <- DBI::dbConnect(RSQLite::SQLite(), run)
  for (t in c("coverage_file", "coverage_function")) DBI::dbExecute(con, paste("DELETE FROM", t))
  DBI::dbDisconnect(con)
  earliest_r_merge(run, shard)
  expect_identical(table_in(shard, "coverage_file")$version, "1.0")
  expect_identical(table_in(shard, "coverage_function")$version, c("1.0", "1.0"))
})

test_that("the shard holds releases of one image alone, and never an older run's in place of a newer one's", {
  shard <- earliest_r_run_db(c("1.3", "1.3.1"), run = "10000000002")
  changed <- function(d) transform(d, compiled_examples_pct = 60)
  refused <- function(fault, ...) {
    expect_error(earliest_r_merge(earliest_r_run_db(..., change = changed), shard), fault, fixed = TRUE)
    expect_identical(rows_in(shard), data.frame(version = c("1.3", "1.3.1"), package = "base", compiled_examples_pct = 50))
  }
  refused("were measured in another image than 1.3 in the shard", "1.3.1", run = "10000000003", image = "def")
  refused("is from run 9999999999, and the shard has a newer run's rows of 1.3.1", c("1.3.1", "2.0.0"), run = "9999999999")
  refused("doesn't say in which image", "1.3.1", run = "10000000003", image = c(NA_character_))
  refused("doesn't say in which image", c("1.3.1", "2.0.0"), run = "10000000003", image = c("abc", "def"))
  # All releases of the shard together can come from another image, when their new figures are accepted.
  earliest_r_merge(earliest_r_run_db(c("1.3", "1.3.1"), changed, run = "10000000003", image = "def"), shard, accepted = c("1.3=75", "1.3.1=75"))
  expect_identical(rows_in(shard)$compiled_examples_pct, c(60, 60))
  # The same rows again count as the newer run's from then on.
  earliest_r_merge(earliest_r_run_db("1.3", changed, run = "10000000005", image = "def"), shard)
  refused <- earliest_r_run_db("1.3", run = "10000000004", image = "def")
  expect_error(earliest_r_merge(refused, shard), "a newer run's rows of 1.3", fixed = TRUE)
})

test_that("the merge takes the shard as it is, beside CRAN's packages and R's later releases", {
  # No row here names a covr, as those of covr 3 whose compiled code was not counted, and a package can have no lines run.
  shard <- earliest_r_run_db(c("0.62.4", "1.3.1"), function(d) {
    transform(d, covr_status = "test_error", compiled_examples_covered = 0L, compiled_lines_covered = 0L)
  })
  public <- withr::local_tempfile(fileext = ".db")
  con <- open_db(public)
  upsert_coverage(con, data.frame(package = c("base", "ts"), version = c("4.6.2", "1.3.1"), line_pct = 80, catalogue = c("r", NA)), NULL, NULL)
  DBI::dbDisconnect(con)
  expect_identical(merge_shards(shard, public), 4L)
  columns <- paste(c("version", "package", setdiff(names(earliest_r_rows(sound(), "1.3.1")$summary), c("version", "package"))), collapse = ", ")
  merged <- rows_in(public, columns)
  # In the order of the versions: R 0.62.4, R 1.3.1, CRAN's ts 1.3.1 and R 4.6.2.
  expect_equal(merged[1:2, ], rows_in(shard, columns))
  expect_identical(merged$line_pct, c(75, 75, 80, 80))
  expect_identical(table_in(public, "coverage_function")$version, rep(c("0.62.4", "1.3.1"), each = 2))
})

test_that("rows of R 3.0.0 or later, and of a release that isn't one of the 89, never reach the shard", {
  shard <- earliest_r_run_db("1.3")
  expect_error(earliest_r_merge(earliest_r_run_db(c("1.3.1", "3.0.0")), shard), "has rows of 3.0.0, which scripts/base_r.R measures", fixed = TRUE)
  expect_error(earliest_r_merge(earliest_r_run_db("2.15.1-w"), shard), "has rows of 2.15.1-w, which is not in EARLIEST_R_RELEASES", fixed = TRUE)
  bad <- earliest_r_run_db("1.3.1")
  con <- open_db(bad)
  DBI::dbExecute(con, "UPDATE coverage_summary SET catalogue = NULL")
  DBI::dbDisconnect(con)
  expect_error(earliest_r_merge(bad, shard), "has a row that is not of R's own packages", fixed = TRUE)
  expect_identical(rows_in(shard)$version, "1.3")
})

test_that("a run's results become one set of rows, with the check's apart, and its faults are listed", {
  parts <- withr::local_tempdir()
  out <- withr::local_tempdir()
  noted <- c("failed\ttests/lm\tError", "recommended-failed\tforeign\tError", "recommended-failed\tforeign\tError")
  earliest_r_parts("1.3.1", parts, facts = c(noted, "cut-short\ttests/no-segfault\tafter f(NULL)"),
                   code_facts = c(noted, "failed\ttests/primitive-funs\tError", "own-failed\tbase\tx.R: Error", "cut-short\ttests/no-segfault\tafter f()", "cut-short\tstats/nls.R\tafter 1"))
  by_covr <- data.frame(package = "base", lines_total = 40L, examples_covered = 20L, tests_covered = 30L, either_covered = 30L)
  earliest_r_parts("3.0.0", parts, code = list(by_covr = by_covr))
  expect_identical(earliest_r_collect(c("1.3.1", "3.0.0"), parts, out, run = "77"), character())
  expect_identical(rows_in(file.path(out, "earliest-r.db"))$version, "1.3.1")
  expect_identical(rows_in(file.path(out, "check-3.0.0.db"))$version, "3.0.0")
  expect_identical(table_in(file.path(out, "earliest-r.db"), "coverage_function")$label, c("f", "g"))
  expect_identical(as.list(table_in(file.path(out, "earliest-r.db"), "earliest_r_measured")),
                   list(version = "1.3.1", run = "77", image_sha256 = "abc", failed_tests = "lm, check of foreign", failed_with_counters = "primitive-funs, x.R of base",
                        cut_short = "no-segfault, stats/nls.R"))
  # The counts of the R code for the summary, and covr's own of R 3.0.0.
  expect_identical(as.list(table_in(file.path(out, "earliest-r.db"), "earliest_r_code")),
                   list(version = "1.3.1", package = "base", lines_total = 40L, examples_covered = 20L, tests_covered = 30L, either_covered = 30L))
  con <- DBI::dbConnect(RSQLite::SQLite(), file.path(out, "check-3.0.0.db"))
  expect_identical(DBI::dbReadTable(con, "by_covr"), by_covr)
  DBI::dbDisconnect(con)
  # One file of both, whose compiled part can be taken again in a later run.
  kept <- file.path(out, "earliest-r-raw-1.3.1.tar.gz")
  names <- utils::untar(kept, list = TRUE, tar = "internal")
  expect_true(all(c("gcov-tests.txt.gz", "facts.tsv", "r-code/packages.tsv", "r-code/facts.tsv") %in% names))
  file.copy(kept, file.path(parts, "earliest-r-raw-1.3.1.tar.gz"), overwrite = TRUE)
  expect_identical(earliest_r_collect("1.3.1", parts, out, run = "78"), character())

  earliest_r_parts("1.3", parts, "1.3.1")
  file.remove(file.path(parts, "earliest-r-code-1.3.1.tar.gz"))
  faults <- earliest_r_collect(c("1.3.1", "1.3", "1.4", "3.0.0"), parts, out, run = "77")
  expect_identical(faults, c("R 1.3.1: its R code was not measured to its end; its job's log says why",
                             "R 1.3: it says that it is R 1.3.1", "R 1.3: its R code: it says that it is R 1.3.1",
                             "R 1.4: the internal release has no results of its compiled code",
                             "R 1.4: its R code was not measured to its end; its job's log says why"))
  # What was measured is there to look at all the same.
  expect_identical(rows_in(file.path(out, "earliest-r.db"))$version, "1.3")
})

test_that("compiled code and R code of two source archives are not put together", {
  parts <- withr::local_tempdir()
  earliest_r_parts("1.3.1", parts)
  dir <- withr::local_tempdir()
  utils::untar(file.path(parts, "earliest-r-code-1.3.1.tar.gz"), exdir = dir)
  writeLines("1def  R-1/R-1.3.1.tgz", file.path(dir, "source.txt"))
  withr::with_dir(dir, utils::tar(file.path(parts, "earliest-r-code-1.3.1.tar.gz"), list.files(), compression = "gzip", tar = "internal"))
  expect_identical(earliest_r_collect("1.3.1", parts, withr::local_tempdir(), run = "1"), "R 1.3.1: its compiled code and its R code are not of the same source archive")
})

test_that("the checks of R's own packages that fail with counters are named, as only that build runs them", {
  facts <- data.frame(kind = c("failed", "examples", "own-failed", "recommended-failed"), name = c("tests/lm", "mva", "stats", "foreign"),
                      value = c("Error", "stopped: Error", "nls.R: Error", "Error"))
  expect_identical(earliest_r_failed(facts), c("lm", "examples of mva", "nls.R of stats", "check of foreign"))
  steps <- data.frame(step = c("check-tools", "check-stats", "check-Matrix", "test-Reg"), seconds = 1, code = c(1L, 0L, 1L, 2L))
  expect_identical(earliest_r_failed(facts[0, ], steps), "check of tools")
})
