# R 0.49 to 2.15.3 from their compiled code: which releases, whose file is whose, gcov's counts to rows, and what stops a
# run (scripts/earliest_r.R).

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

test_that("the list of jobs holds each release with its file", {
  expect_identical(earliest_r_jobs(c("1.0", "2.0.0")),
                   '[{"release":"1.0","archive":"R-1/R-1.0.0.tgz"},{"release":"2.0.0","archive":"R-2/R-2.0.0.tar.gz"}]')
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
  row <- earliest_r_rows(measured(list(start = character(), examples = c(grDevices, x11), tests = character()), files = files), "1.3.1")$summary
  expect_identical(row$package, "grDevices")
  expect_identical(c(row$compiled_lines_total, row$compiled_examples_covered), c(5L, 0L))
  # Had the module run one of them, it would be run.
  x11 <- sub("#####:  397", "    3:  397", x11, fixed = TRUE)
  row <- earliest_r_rows(measured(list(start = character(), examples = c(grDevices, x11), tests = character()), files = files), "1.3.1")$summary
  expect_identical(c(row$compiled_lines_total, row$compiled_examples_covered), c(5L, 1L))
})

test_that("a file whose object was never loaded counts with all its lines", {
  # R 0.60, where no example loads mva
  dir <- measured(list(start = character(), examples = c(
    "@@OBJ src/library/eda/src-c", "        -:    0:Source:line.c", "       14:    4:", "       14:    5:", "       14:    9:",
    "@@OBJ src/library/mva/src-c", "        -:    0:Source:dblcen.c", "    #####:    6:", "    #####:   10:")),
    facts = c("system\tgcov\tgcov 4.3.2", "system\tlocale\tC", "examples\tbase\tok", "tests\tall\tnone"),
    files = c("src/library/eda/src/line.c", "src/library/eda/src-c/line.c", "src/library/mva/src/dblcen.c", "src/library/mva/src-c/dblcen.c"))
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
  dir <- measured(list(start = character(), examples = c("@@OBJ src/library/stepfun/src", report("step.c", "1" = 1)), tests = character()),
                  files = "src/library/stepfun/src/step.c")
  expect_error(earliest_r_rows(dir, "1.3.1"), "R 1.3.1 has compiled code of a package that is not listed: src/library/stepfun/src/step.c", fixed = TRUE)
})

test_that("a row has R's columns, and what only covr can count is empty", {
  dir <- measured(list(start = character(), examples = c("@@OBJ src/main", report("arithmetic.c", "1" = 1, "2" = 0)), tests = character()))
  row <- earliest_r_rows(dir, "1.3.1")$summary
  known <- list(package = "base", version = "1.3.1", catalogue = "r", r_version = "1.3.1", gcov_version = "gcov (Debian 4.3.2-1.1) 4.3.2",
                locale = "C", covr_status = "ok", tests_passed = TRUE, fail_reason = NA_character_, attempts = 1L, run_seconds = 140)
  expect_identical(as.list(row[names(known)]), known)
  empty <- c("covr_version", "seed", "line_pct", "expr_pct", "lines_total", "lines_covered", "lines_missed", "expr_total", "expr_covered", "expr_missed",
             "coverage_tests_pct", "coverage_examples_pct", "coverage_vignettes_pct", "functions_not_measured", "example_pages", "example_pages_ok")
  expect_true(all(is.na(row[empty])))
  expect_length(row, length(known) + length(empty) + 7L)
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
})

test_that("a release that has no tests has no figure for them, and either is the examples", {
  dir <- measured(list(start = character(), examples = c("@@OBJ src/main", report("arithmetic.c", "1" = 1, "2" = 0))),
                  facts = c("system\tgcov\tgcov 4.3.2", "system\tlocale\tC", "examples\tbase\tok", "tests\tall\tnone"))
  row <- earliest_r_rows(dir, "0.61.3")$summary
  expect_identical(list(row$compiled_lines_covered, row$compiled_line_pct), list(NA_integer_, NA_real_))
  expect_identical(list(row$compiled_lines_total, row$compiled_either_covered, row$compiled_either_pct), list(2L, 1L, 50))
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
    writeLines(c("system\tgcov\tgcov 4.3.2", "system\tlocale\tC", ...), file.path(dir, "facts.tsv"))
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
  writeLines(sub("1.3.1", "1.3.0", readLines(file.path(dir, "facts.tsv"))), file.path(dir, "facts.tsv"))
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

test_that("a package that neither examples nor tests run is a fault, unless config.R says why", {
  lines <- function(run) c("@@OBJ src/main", report("arithmetic.c", stats::setNames(as.integer(1:40 <= run), 1:40)),
                           "@@OBJ src/library/mva/src", report("dblcen.c", "5" = 0, "6" = 0))
  runs <- list(start = lines(1), examples = lines(20), tests = lines(30))
  expect_match(faults_of(measured(runs)), "R 1.3.1: neither its examples nor its tests ran a line of mva", fixed = TRUE)
  faults <- function(release) {
    dir <- measured(runs, facts = c("system\tgcov\tgcov 4.3.2", "system\tlocale\tC", paste0("system\tversion\t", sub("-.*$", "", release)),
                                    "examples\tbase\tok", "tests\tall\tfunsets"))
    faults_of(dir, release)
  }
  expect_identical(faults("0.61.3"), character())
  expect_identical(faults("0.50-a4"), character())
  expect_match(faults("0.62.4"), "ran a line of mva", fixed = TRUE)
  # eda's examples ran in 0.50-a4, and not in 0.50-a1.
  runs <- lapply(runs, sub, pattern = "library/mva/src", replacement = "library/eda/src")
  eda <- function(release) {
    dir <- measured(runs, facts = c("system\tgcov\tgcov 4.3.2", "system\tlocale\tC", "system\tversion\t0.50", "examples\tbase\tok", "tests\tall\tfunsets"),
                    files = c("src/main/arithmetic.c", "src/library/eda/src/dblcen.c"))
    faults_of(dir, release)
  }
  expect_identical(eda("0.50-a1"), character())
  expect_match(eda("0.50-a4"), "ran a line of eda", fixed = TRUE)
  expect_true(all(c(EARLIEST_R_NOT_RUN$first, EARLIEST_R_NOT_RUN$last) %in% EARLIEST_R_RELEASES))
  expect_true(all(nzchar(EARLIEST_R_NOT_RUN$why)))
})

test_that("a package whose C code was not built is a fault", {
  # R 1.1 to 1.4.1 look for Tk's headers where Debian doesn't have them, and go on without tcltk.
  dir <- sound()
  cat("src/library/tcltk/src/tcltk.c\nsrc/library/tcltk/src/tcltk.h\nsrc/library/ts/R/ts.R\n", file = file.path(dir, "files.txt"), append = TRUE)
  expect_match(faults_of(dir), "R 1.3.1: its build left out the compiled code of tcltk", fixed = TRUE)
  expect_length(faults_of(dir), 1L)
})

rows_in <- function(path, what = "version, package, compiled_examples_pct") {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbGetQuery(con, sprintf("SELECT %s FROM coverage_summary ORDER BY version, package", what))
}

test_that("a run's rows go into the group's shard, each release's in place of all it had", {
  shard <- earliest_r_run_db(c("1.3", "1.3.1"))
  con <- open_db(shard)
  upsert_coverage(con, transform(earliest_r_rows(sound(), "1.3.1")$summary, package = "mva"), NULL, NULL)
  DBI::dbDisconnect(con)
  expect_identical(earliest_r_merge(earliest_r_run_db(c("1.3.1", "2.0.0"), function(d) transform(d, compiled_examples_pct = 60)), shard), c("1.3.1", "2.0.0"))
  expect_identical(rows_in(shard), data.frame(version = c("1.3", "1.3.1", "2.0.0"), package = "base", compiled_examples_pct = c(50, 60, 60)))
  first <- withr::local_tempfile(fileext = ".db")
  earliest_r_merge(earliest_r_run_db("1.3"), first)
  expect_identical(rows_in(first)$version, "1.3")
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
  # All releases of the shard together can come from another image.
  earliest_r_merge(earliest_r_run_db(c("1.3", "1.3.1"), changed, run = "10000000003", image = "def"), shard)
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
  expect_identical(merged$line_pct, c(NA, NA, 80, 80))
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
  raw <- withr::local_tempdir()
  out <- withr::local_tempdir()
  keep <- function(release, ...) file.copy(earliest_r_raw(release, ...), file.path(raw, sprintf("earliest-r-raw-%s.tar.gz", release)))
  keep("1.3.1", facts = c("failed\ttests/lm\tError", "recommended-failed\tforeign\tError", "recommended-failed\tforeign\tError"))
  keep("3.0.0")
  expect_identical(earliest_r_collect(c("1.3.1", "3.0.0"), raw, out, run = "77"), character())
  expect_identical(rows_in(file.path(out, "earliest-r.db"))$version, "1.3.1")
  expect_identical(rows_in(file.path(out, "check-3.0.0.db"))$version, "3.0.0")
  con <- DBI::dbConnect(RSQLite::SQLite(), file.path(out, "earliest-r.db"))
  on.exit(DBI::dbDisconnect(con))
  expect_identical(as.list(DBI::dbReadTable(con, "earliest_r_measured")),
                   list(version = "1.3.1", run = "77", image_sha256 = "abc", failed_tests = "lm, check of foreign"))

  keep("1.3", "1.3.1")
  faults <- earliest_r_collect(c("1.3.1", "1.3", "1.4", "3.0.0"), raw, out, run = "77")
  expect_identical(faults, c("R 1.3: it says that it is R 1.3.1", "R 1.4: it was not measured to its end; its job's log says why"))
  # What was measured is there to look at all the same.
  expect_identical(rows_in(file.path(out, "earliest-r.db"))$version, c("1.3", "1.3.1"))
})
