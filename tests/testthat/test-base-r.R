test_that("each file goes to the package whose folder holds it", {
  f <- c("src/library/stats/R/lm.R", "src/library/stats/src/loessc.c", "src/library/stats/R/unix/sysx.R",
         "src/main/eval.c", "src/nmath/dnorm.c", "src/appl/dqrdc2.f", "src/unix/sys-std.c",
         "src/library/grDevices/src/cairo/cairoFns.c", "src/library/translations/R/x.R",
         "src/modules/lapack/Lapack.c", "src/include/Defn.h", "src/extra/tre/tre-compile.c")
  o <- base_r_owner(f)
  expect_identical(o, c("stats", "stats", "stats", "base", "base", "base", "base", "grDevices", NA, NA, NA, NA))
  expect_identical(base_r_rename(f[1:8], o[1:8]),
                   c("R/lm.R", "src/loessc.c", "R/unix/sysx.R", "src/main/eval.c", "src/nmath/dnorm.c",
                     "src/appl/dqrdc2.f", "src/unix/sys-std.c", "src/cairo/cairoFns.c"))
})

test_that("covr's absolute names and relative names give the same packages", {
  expect_identical(base_r_owner(base_r_relative("/b/R-4.6.2/src/library/utils/R/head.R", "/b/R-4.6.2")), "utils")
  expect_identical(base_r_relative("src/library/utils/R/head.R", "/b/R-4.6.2"), "src/library/utils/R/head.R")
})

f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

test_that("one row for each of the 14, with R's tests and R's examples as two figures", {
  for (absolute in c(TRUE, FALSE)) {
    run <- fake_base_r(withr::local_tempdir(), r = list("src/library/stats/R/f.R" = f_src),
                       tests = "f(TRUE)", examples = "f(TRUE); f(FALSE)",
                       compiled = list("src/main/eval.c" = list(examples = c(1, 1), tests = c(1, 0)),
                                       "src/modules/lapack/Lapack.c" = list(examples = 1, tests = 1)),
                       absolute = absolute)
    got <- base_r_rows(run$examples, run$tests,
                       info = list(packages = setdiff(BASE_R_PACKAGES, "datasets"),
                                   excluded = list(stats = c("g", "h")), no_srcref = "k"),
                       failures = list(examples = character(), tests = character(), general = character()),
                       meta = list(r_version = "4.6.2", run_seconds = 1))
    s <- got$summary
    expect_setequal(s$package, BASE_R_PACKAGES)
    st <- s[s$package == "stats", ]
    expect_identical(c(st$version, st$catalogue, st$covr_status), c("4.6.2", "r", "ok"))
    expect_equal(st$coverage_examples_pct, 100)
    expect_equal(st$line_pct, 200 / 3, tolerance = 0.01)
    expect_identical(st$functions_not_measured, 2L)
    b <- s[s$package == "base", ]
    expect_equal(c(b$compiled_lines_total, b$compiled_lines_covered), c(2, 1))   # eval.c only; Lapack.c is no package's
    expect_identical(b$functions_not_measured, 1L)
    expect_identical(got$unowned, "src/modules/lapack/Lapack.c")
    expect_identical(unique(got$file$file[got$file$package == "stats"]), "R/f.R")
  }
})

test_that("datasets has nothing to measure, and a package covr did not instrument has no figure", {
  run <- fake_base_r(withr::local_tempdir(), r = list("src/library/stats/R/f.R" = f_src),
                     tests = "f(TRUE)", examples = "f(TRUE)", compiled = list())
  s <- base_r_rows(run$examples, run$tests,
                   info = list(packages = setdiff(BASE_R_PACKAGES, c("datasets", "tcltk")), excluded = list(), no_srcref = character()),
                   failures = list(examples = "utils", tests = character(), general = "reg-tests-1d"),
                   meta = list(r_version = "4.6.2", run_seconds = 1))$summary
  d <- s[s$package == "datasets", ]
  expect_identical(d$covr_status, "ok")
  expect_equal(d$lines_total, 0)
  expect_true(is.na(d$line_pct))
  tk <- s[s$package == "tcltk", ]
  expect_identical(tk$covr_status, "covr_error")
  expect_match(tk$fail_reason, "covr did not instrument tcltk")
  expect_true(is.na(tk$line_pct))
  u <- s[s$package == "utils", ]
  expect_identical(u$covr_status, "test_error")
  expect_false(u$tests_passed)
  expect_match(u$fail_reason, "examples")
  expect_false(any(grepl("reg-tests", s$fail_reason)))        # R's general tests are blamed on no package
})

#' The row of `package` from R's examples and R's tests, where `compiled` holds their counts of the lines
#' of compiled files as fake_base_r() takes them. `packages` are those covr instrumented.
compiled_row <- function(compiled, package, packages = setdiff(BASE_R_PACKAGES, "datasets")) {
  run <- fake_base_r(withr::local_tempdir(), r = list("src/library/stats/R/f.R" = f_src), tests = "f(TRUE)", examples = "f(FALSE)",
                     compiled = compiled)
  s <- base_r_rows(run$examples, run$tests, info = list(packages = packages, excluded = list(), no_srcref = character()),
                   failures = list(examples = character(), tests = character(), general = character()),
                   meta = list(r_version = "4.6.2", run_seconds = 1))$summary
  s[s$package == package, ]
}

test_that("a line of compiled code that the examples and the tests ran counts once in what either ran", {
  files <- list("src/library/stats/src/a.c" = list(examples = c(5, 0, 2, 0, 0), tests = c(1, 1, 0, 0, 0)),
                # The same line numbers in another file, a header and the interpreter's own are lines of their own.
                "src/library/stats/src/b.h" = list(examples = c(0, 0, 1), tests = c(0, 0, 1)),
                "src/main/eval.c" = list(examples = c(0, 1), tests = c(1, 0)))
  s <- compiled_row(files, "stats")
  expect_identical(c(s$compiled_lines_total, s$compiled_lines_covered), c(8L, 3L))
  expect_identical(c(s$compiled_examples_covered, s$compiled_either_covered), c(3L, 4L))
  expect_equal(c(s$compiled_line_pct, s$compiled_examples_pct, s$compiled_either_pct), c(37.5, 37.5, 50))
  b <- compiled_row(files, "base")
  expect_identical(c(b$compiled_lines_total, b$compiled_lines_covered, b$compiled_examples_covered, b$compiled_either_covered),
                   c(2L, 1L, 1L, 2L))
  expect_equal(b$compiled_either_pct, 100)
})

test_that("a line is matched by its file's folder too, as two files of a package can have the same name", {
  s <- compiled_row(list("src/main/util.c" = list(examples = c(1, 0), tests = c(0, 0)),
                         "src/nmath/util.c" = list(examples = c(0, 0), tests = c(0, 1))), "base")
  expect_identical(c(s$compiled_lines_total, s$compiled_lines_covered, s$compiled_examples_covered, s$compiled_either_covered),
                   c(4L, 1L, 1L, 2L))
})

test_that("the shares of compiled code are all of the lines the tests' coverage counts, and the log says where the two differ", {
  # Line 3 is counted by the examples' coverage alone, and lines 2 and 3 of the other file by the tests' alone.
  files <- list("src/library/stats/src/a.c" = list(examples = c(1, 0, 1), tests = c(0, 0)),
                "src/library/stats/src/b.c" = list(examples = 1, tests = c(1, 1, 0)))
  expect_message(s <- compiled_row(files, "stats"),
                 "stats: lines of compiled code that only the examples' coverage counts, and that are left out: 1. Only the tests': 2.")
  expect_identical(c(s$compiled_lines_total, s$compiled_lines_covered), c(5L, 2L))
  expect_identical(c(s$compiled_examples_covered, s$compiled_either_covered), c(2L, 3L))
  expect_equal(c(s$compiled_examples_pct, s$compiled_either_pct), c(40, 60))
  expect_no_message(compiled_row(list("src/library/stats/src/a.c" = list(examples = c(1, 0), tests = c(0, 0))), "stats"))
})

test_that("a package without compiled code has no share of it, and one covr did not instrument no count either", {
  files <- list("src/library/grid/src/a.c" = list(examples = 1, tests = 0))
  new <- c("compiled_examples_covered", "compiled_examples_pct", "compiled_either_covered", "compiled_either_pct")
  for (package in c("stats4", "datasets")) {
    expect_equal(as.list(compiled_row(files, package)[new]), stats::setNames(list(0, NA_real_, 0, NA_real_), new))
  }
  s <- compiled_row(files, "grid", packages = "stats")
  expect_identical(s$covr_status, "covr_error")
  expect_true(all(is.na(s[new])))
  expect_identical(vapply(s[new], typeof, ""), stats::setNames(c("integer", "double", "integer", "double"), new))
})

test_that("splitting leaves covr's object as it was, so it can be split again", {
  run <- fake_base_r(withr::local_tempdir(), r = list("src/library/stats/R/f.R" = f_src,
                                                      "src/library/stats/R/g.R" = "g <- function() 1\n"),
                     tests = "f(TRUE); g()", examples = "f(TRUE)")
  before <- covr:::display_name(run$tests)
  first <- base_r_split(run$tests)
  expect_identical(covr:::display_name(run$tests), before)
  expect_identical(base_r_split(run$tests)$by_package$stats |> covr:::display_name() |> unique() |> sort(),
                   c("R/f.R", "R/g.R"))
  expect_identical(covr:::display_name(first$by_package$stats), covr:::display_name(base_r_split(run$tests)$by_package$stats))
})

test_that("a failure is blamed on a package only when it is that package's own", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "Examples")); dir.create(file.path(d, "stats.Rcheck/tests"), recursive = TRUE)
  file.create(file.path(d, c("Examples/utils-Ex.Rout.fail", "stats.Rcheck/tests/nls.Rout.fail",
                             "reg-tests-1d.Rout.fail", "Examples/base-Ex.Rout")))
  expect_identical(base_r_failures(d), list(examples = "utils", tests = "stats", general = "reg-tests-1d.Rout.fail"))
})

test_that("a step that hit its time limit stops the run, a failing check does not", {
  expect_error(base_r_check_steps(c(build = 0L, instrument = 0L, examples = 2L, tests = 124L, collect = 0L)),
               "did not finish: tests")
  expect_error(base_r_check_steps(c(build = 2L, instrument = 0L, examples = 0L, tests = 0L, collect = 0L)), "build")
  expect_true(base_r_check_steps(c(build = 0L, instrument = 0L, examples = 2L, tests = 2L, collect = 0L)))
})

test_that("the summary lists R's general failures and the unowned files", {
  md <- base_r_summary(rows = list(summary = data.frame(package = "stats", covr_status = "ok", line_pct = 70,
                                                       coverage_examples_pct = 40, compiled_line_pct = 60,
                                                       functions_not_measured = 2L)),
                       failures = list(examples = character(), tests = character(), general = "reg-tests-1d.Rout.fail"),
                       unowned = "src/modules/lapack/Lapack.c", info = list(uncompiled = "z"))
  expect_true(any(grepl("reg-tests-1d.Rout.fail", md, fixed = TRUE)))
  expect_true(any(grepl("src/modules/lapack/Lapack.c", md, fixed = TRUE)))
})

test_that("a recommended package's failing check is R's general failure, not lost", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "MASS.Rcheck/tests"), recursive = TRUE)
  dir.create(file.path(d, "Examples"))
  file.create(file.path(d, c("MASS.Rcheck/tests/scripts.Rout.fail", "Examples/MASS-Ex.Rout.fail")))
  expect_identical(base_r_failures(d), list(examples = character(), tests = character(),
                                            general = c("Examples/MASS-Ex.Rout.fail", "MASS.Rcheck/tests/scripts.Rout.fail")))
})

test_that("a step with no exit code stops the run", {
  expect_error(base_r_check_steps(c(build = 0L, instrument = 0L, examples = 0L, tests = 0L, collect = NA)), "collect")
  expect_error(base_r_check_steps(c(build = 0L, instrument = 0L, examples = 0L, tests = 0L)), "collect")
})

test_that("a release is due until every base package has its row with the covr in use", {
  p <- withr::local_tempfile(fileext = ".db")
  expect_true(base_r_due(p, "4.6.2", "4.1.0"))                                   # no shard yet
  shard <- shard_with(data.frame(package = BASE_R_PACKAGES, version = "4.6.2", covr_version = "4.1.0", catalogue = "r"))
  expect_false(base_r_due(shard, "4.6.2", "4.1.0"))
  expect_true(base_r_due(shard, "4.7.0", "4.1.0"))                               # a new R
  expect_true(base_r_due(shard, "4.6.2", "4.2.0"))                               # a new covr
  expect_error(base_r_due(shard, NA_character_, "4.1.0"), "R version")
})

test_that("a shard missing one base package, or one that can't be read, is due", {
  shard <- shard_with(data.frame(package = setdiff(BASE_R_PACKAGES, "tcltk"), version = "4.6.2",
                                 covr_version = "4.1.0", catalogue = "r"))
  expect_true(base_r_due(shard, "4.6.2", "4.1.0"))
  junk <- withr::local_tempfile(fileext = ".db")
  writeLines("not a database", junk)
  expect_true(base_r_due(junk, "4.6.2", "4.1.0"))
  expect_error(base_r_due(shard, "4.6.2", ""), "covr version")
})

test_that("a run's R code and compiled code make one coverage object of R's sources", {
  root <- withr::local_tempdir()
  fake <- fake_base_r(root, r = list("src/library/stats/R/a.R" = c("f <- function(x) {", "  x + 1", "}")),
                      tests = "f(1)", examples = "1")
  dir.create(file.path(root, "src/library/stats/src"), recursive = TRUE)
  c_file <- file.path(root, "src/library/stats/src/a.c")
  writeLines(c("int x;", "int y;"), c_file)
  compiled <- structure(unclass(covr:::line_coverages(c_file, data.frame(line = 1:2), c(1, 0), c("f_c", "f_c"))),
                        class = "coverage")
  both <- base_r_combine(fake$tests, compiled, root)
  expect_s3_class(both, "coverage")
  expect_identical(attr(both, "root"), root)
  expect_length(both, length(fake$tests) + length(compiled))
  stats <- summarise_coverage(base_r_split(both)$by_package$stats)
  expect_equal(stats$compiled_line_pct, 50)
})

test_that("the collect step writes the rows, the unowned files, the summary and each run's coverage", {
  withr::local_envvar(BASE_R_RUN_SECONDS = "3600")
  root <- withr::local_tempdir(); build <- withr::local_tempdir(); traces <- withr::local_tempdir()
  out_dir <- withr::local_tempdir()
  fake <- fake_base_r(root, r = list("src/library/stats/R/a.R" = c("f <- function(x) {", "  x + 1", "}")),
                      tests = "f(1)", examples = "1",
                      compiled = list("src/modules/lapack/Lapack.c" = list(examples = 1, tests = 1)))
  empty <- structure(list(), class = "coverage")
  saveRDS(empty, file.path(traces, "examples-compiled.rds"))
  info <- list(packages = setdiff(BASE_R_PACKAGES, c("datasets", "tcltk")), excluded = list(stats = "pbinom"),
               no_srcref = character(), uncompiled = character())
  saveRDS(info, file.path(out_dir, "info.rds"))
  dir.create(file.path(build, "tests", "Examples"), recursive = TRUE)
  file.create(file.path(build, "tests", "Examples", "utils-Ex.Rout.fail"))
  out <- file.path(out_dir, "base-r.rds")

  base_r_run(c("collect", root, build, traces, file.path(out_dir, "info.rds"), out),
             code_coverage = function(trace_dir, source_dir) fake[[basename(trace_dir)]],
             compiled_coverage = function(build_dir, source_dir) empty)

  got <- readRDS(out)
  expect_named(got, c("rows", "unowned", "summary_md"))
  s <- got$rows$summary
  status <- stats::setNames(s$covr_status, s$package)
  expect_identical(s$package, BASE_R_PACKAGES)
  expect_identical(unname(status[c("stats", "utils", "tcltk", "datasets")]), c("ok", "test_error", "covr_error", "ok"))
  expect_equal(s$line_pct[s$package == "stats"], 100)
  expect_identical(unique(s$version), as.character(getRversion()))
  expect_identical(unique(s$run_seconds), 3600)
  expect_identical(got$unowned, "src/modules/lapack/Lapack.c")
  expect_true(any(grepl("src/modules/lapack/Lapack.c", got$summary_md, fixed = TRUE)))
  expect_true(all(file.exists(file.path(out_dir, c("coverage-examples.rds", "coverage-tests.rds")))))
})

test_that("the compiled step saves what covr reads of the run that just ended", {
  out <- withr::local_tempfile(fileext = ".rds")
  base_r_run(c("compiled", "/r/src", "/r/build", out),
             compiled_coverage = function(build_dir, source_dir) list(build = build_dir, source = source_dir))
  expect_identical(readRDS(out), list(build = "/r/build", source = "/r/src"))
  expect_error(base_r_run("collect"), "usage")
})

test_that("a package built as R builds it, one file of #line sections, keeps covr's own line counts", {
  cov <- fake_line_package(withr::local_tempdir())
  own <- covr::tally_coverage(cov, by = "line")
  own_f <- own[basename(own$filename) == "f.R", ]

  stats <- base_r_split(cov)$by_package$stats
  s <- summarise_coverage(stats)
  expect_equal(s$lines_total, nrow(own))
  expect_equal(s$line_pct, round(covr::percent_coverage(cov), 4))
  files <- file_coverage(stats)
  expect_equal(files$lines_total[files$file == "R/f.R"], nrow(own_f))
  expect_equal(files$lines_covered[files$file == "R/f.R"], sum(own_f$value > 0))
})

test_that("the split stops rather than give a package lines covr did not count", {
  cov <- fake_line_package(withr::local_tempdir())
  # The split as it was before it renamed all.R's directives: covr then reads the wrong lines.
  env <- environment(base_r_split)
  real <- get("base_r_renamed_original", envir = env)
  assign("base_r_renamed_original", function(alias, new_name, originals) alias$original, envir = env)
  withr::defer(assign("base_r_renamed_original", real, envir = env))
  expect_error(base_r_split(cov), "splitting changed covr's count of stats's lines")
})

test_that("functions not measured are counted once, and not at all for a package covr did not instrument", {
  fake <- fake_base_r(withr::local_tempdir(), r = list("src/library/base/R/a.R" = "f <- function(x) x + 1"),
                      tests = "f(1)", examples = "f(1)")
  info <- list(packages = setdiff(BASE_R_PACKAGES, c("datasets", "tcltk")),
               excluded = list(base = c("print", "nchar"), tcltk = "tclvalue"),
               no_srcref = c("nchar", "Recall"), uncompiled = character())
  rows <- base_r_rows(fake$examples, fake$tests, info,
                      list(examples = character(), tests = character(), general = character()),
                      meta = list(r_version = "4.6.2", run_seconds = 1))
  n <- stats::setNames(rows$summary$functions_not_measured, rows$summary$package)
  expect_identical(n[["base"]], 3L)
  expect_identical(n[["tcltk"]], NA_integer_)
})

test_that("the summary names what it counts", {
  md <- base_r_summary(rows = list(summary = data.frame(package = "stats", covr_status = "ok", line_pct = 70,
                                                       coverage_examples_pct = 40, compiled_line_pct = 60,
                                                       functions_not_measured = 2L)),
                       failures = list(examples = character(), tests = character(), general = character()),
                       unowned = "src/modules/lapack/Lapack.c", info = list(uncompiled = c("f", "g")))
  expect_true(any(grepl("Functions covr could not byte-compile: 2", md, fixed = TRUE)))
  expect_true(any(grepl("Files no package owns", md, fixed = TRUE)))
  expect_false(any(grepl("Compiled files", md, fixed = TRUE)))
})

test_that("the built R reads gcov's counts without forking, so it adds none of its own", {
  local_mocked_bindings(base_r_compiled_coverage = function(build_dir, source_dir, ..., cores = 1L) cores,
                        .package = "covr")
  out <- withr::local_tempfile(fileext = ".rds")
  base_r_run(c("compiled", "/r/src", "/r/build", out))
  expect_identical(readRDS(out), 1L)
})

test_that("a base package whose check stopped before its tests is blamed, and other check errors are listed", {
  d <- withr::local_tempdir()
  check_log <- function(pkg, lines) {
    dir.create(file.path(d, paste0(pkg, ".Rcheck")))
    writeLines(lines, file.path(d, paste0(pkg, ".Rcheck"), "00check.log"))
  }
  check_log("grid", c("* checking whether package 'grid' can be loaded ... ERROR", "Status: 1 ERROR"))
  check_log("splines", c("* checking tests ...", "  Running 'spline-tst.R'", " OK",
                         "* checking for detritus in the temp directory ... ERROR", "Status: 1 ERROR"))
  check_log("stats", c("* checking tests ...", "  Running 'nls.R'", " OK", "* DONE", "Status: OK"))
  check_log("MASS", c("* checking whether package 'MASS' can be loaded ... ERROR", "Status: 1 ERROR"))
  got <- base_r_failures(d)
  expect_identical(got$tests, "grid")
  expect_identical(got$general, c("MASS.Rcheck/00check.log", "splines.Rcheck/00check.log"))
})

test_that("R code that R's build joined into one file is counted under its own files and their line numbers", {
  for (package in c("tcltk", "splines")) {
    cov <- fake_joined_package(withr::local_tempdir(), joined_sources, "a(TRUE); b()", package)
    expect_match(unique(covr:::display_name(cov)), sprintf("/build/library/%s/R/%s$", package, package))

    got <- base_r_split(cov)
    expect_identical(got$unowned, character())
    lines <- covr::tally_coverage(got$by_package[[package]], by = "line")
    expect_equal(lines[order(lines$filename, lines$line), c("filename", "functions", "line", "value")],
                 data.frame(filename = rep(c("R/a.R", "R/b.R", "R/unix/zzz.R"), c(3, 2, 1)),
                            functions = rep(c("a", "b", "z"), c(3, 2, 1)),
                            line = c(4, 5, 7, 5, 6, 3), value = c(1, 1, 0, 1, 1, 0)),
                 ignore_attr = "row.names")
    expect_identical(lengths(got$by_package)[[package]], length(cov))
    # Each entry's lines hold the same code as before, and its lines as parsed are the file's own too.
    code <- function(cov) unname(lapply(unclass(cov), function(e) as.character(e$srcref)))
    expect_identical(code(got$by_package[[package]]), code(cov))
    refs <- vapply(unclass(got$by_package[[package]]), function(e) as.integer(e$srcref), integer(8))
    expect_identical(refs[7:8, ], refs[c(1, 3), ])
  }
})

test_that("a joined package's row, files and functions come from its own files", {
  root <- withr::local_tempdir()
  tests <- fake_joined_package(root, joined_sources, "a(TRUE); b()")
  examples <- fake_joined_package(withr::local_tempdir(), joined_sources, "z(1)")
  got <- base_r_rows(examples, tests,
                     info = list(packages = setdiff(BASE_R_PACKAGES, "datasets"), excluded = list(tcltk = c("p", "q")),
                                 no_srcref = character()),
                     failures = list(examples = character(), tests = character(), general = character()),
                     meta = list(r_version = "4.6.2", run_seconds = 1))
  tk <- got$summary[got$summary$package == "tcltk", ]
  expect_equal(c(tk$lines_total, tk$lines_covered), c(6, 4))
  expect_equal(tk$line_pct, 100 * 4 / 6, tolerance = 1e-5)
  expect_equal(tk$coverage_examples_pct, 100 / 6, tolerance = 1e-5)
  expect_identical(tk$functions_not_measured, 2L)
  expect_identical(got$file$file, c("R/a.R", "R/b.R", "R/unix/zzz.R"))
  expect_equal(got$file$lines_covered, c(2, 2, 0))
  expect_identical(paste(got$func$file, got$func$label), c("R/a.R a", "R/b.R b", "R/unix/zzz.R z"))
  expect_identical(got$unowned, character())
})

test_that("splitting a joined package leaves covr's object as it was", {
  cov <- fake_joined_package(withr::local_tempdir(), joined_sources, "a(TRUE); b()")
  seen <- function(cov) lapply(unclass(cov), function(e) {
    srcfile <- attr(e$srcref, "srcfile")
    list(as.integer(e$srcref), srcfile$filename, srcfile$lines, e$value, e$functions)
  })
  before <- seen(cov)
  first <- base_r_split(cov)
  expect_identical(seen(cov), before)
  expect_identical(seen(base_r_split(cov)$by_package$tcltk), seen(first$by_package$tcltk))
})

test_that("a joined file that doesn't match R's sources stops the run and names the file", {
  root <- withr::local_tempdir()
  cov <- fake_joined_package(root, joined_sources, "b()")
  b <- file.path(root, "src/src/library/tcltk/R/b.R")
  joined <- "build/library/tcltk/R/tcltk doesn't match R's sources"

  writeLines(sub("y [+] 1", "y + 2", joined_sources[["b.R"]]), b)               # another line 6
  expect_error(base_r_split(cov), paste0(joined, ": its line 19 is not line 6 of src/library/tcltk/R/b.R"))
  writeLines(c(joined_sources[["b.R"]], "# more"), b)                            # a line the join doesn't have
  expect_error(base_r_split(cov), paste0(joined, ": its line 21 is not line 8 of src/library/tcltk/R/b.R"))
  writeLines(joined_sources[["b.R"]][-7], b)                                     # a line the source doesn't have
  expect_error(base_r_split(cov), paste0(joined, ": its line 20, after src/library/tcltk/R/b.R, begins no file of src/library/tcltk/R"))
  file.remove(b)
  expect_error(base_r_split(cov), paste0(joined, ": its line 14, after src/library/tcltk/R/unix/zzz.R, begins no file of src/library/tcltk/R"))
  twice <- fake_joined_package(withr::local_tempdir(), c(joined_sources, joined_sources["b.R"]), "b()")
  expect_error(base_r_split(twice), paste0(joined, ": its line 21, after src/library/tcltk/R/b.R, begins no file of src/library/tcltk/R"))
})

test_that("a joined file that two of R's sources could begin is not guessed at", {
  twin <- list("twin.R" = joined_sources[["b.R"]])
  cov <- fake_joined_package(withr::local_tempdir(), joined_sources, "b()", extra = twin)
  expect_error(base_r_split(cov), "line 14 begins src/library/tcltk/R/b.R and src/library/tcltk/R/twin.R alike")
  # R on Windows has its own files, which no build here joins.
  cov <- fake_joined_package(withr::local_tempdir(), joined_sources, "b()",
                             extra = list("windows/zzz.R" = joined_sources[["unix/zzz.R"]]))
  expect_length(base_r_split(cov)$by_package$tcltk, length(cov))
})

test_that("the split of a joined package is held to covr's own line counts", {
  cov <- fake_joined_package(withr::local_tempdir(), joined_sources, "a(TRUE); b()")
  env <- environment(base_r_split)
  real <- get("base_r_unjoin", envir = env)
  # Each entry one line below its own: some then fall on braces, which covr doesn't count.
  assign("base_r_unjoin", function(...) {
    own <- real(...)
    own$entries[] <- lapply(own$entries, function(e) {
      e$srcref <- srcref(attr(e$srcref, "srcfile"), as.integer(e$srcref) + c(1L, 0L, 1L, 0L, 0L, 0L, 1L, 1L))
      e
    })
    own
  }, envir = env)
  withr::defer(assign("base_r_unjoin", real, envir = env))
  expect_error(base_r_split(cov), "splitting changed covr's count of tcltk's lines: 6 lines, 4 run, before")
})

test_that("a saved run is split with R's sources from another folder", {
  root <- withr::local_tempdir()
  cov <- fake_joined_package(root, joined_sources, "a(TRUE); b()")
  file.rename(file.path(root, "src"), file.path(root, "elsewhere"))
  expect_error(base_r_split(cov), "doesn't match R's sources")
  expect_length(base_r_split(cov, file.path(root, "elsewhere"))$by_package$tcltk, length(cov))
  rows <- base_r_rows(cov, cov, info = list(packages = "tcltk", excluded = list(), no_srcref = character()),
                      failures = list(examples = character(), tests = character(), general = character()),
                      meta = list(r_version = "4.6.2", run_seconds = 1), source_dir = file.path(root, "elsewhere"))
  expect_equal(rows$summary$lines_total[rows$summary$package == "tcltk"], 6)
})

test_that("R code that no package owns stops the run, and compiled code doesn't", {
  compiled <- list("src/extra/tre/regcomp.c" = list(examples = 1, tests = 1))
  run <- function(root, r) fake_base_r(root, r = r, tests = "1", examples = "1", compiled = compiled)
  ok <- run(withr::local_tempdir(), list("src/library/stats/R/f.R" = f_src))
  expect_identical(base_r_split(ok$tests)$unowned, "src/extra/tre/regcomp.c")

  # A package R has and this doesn't know, and a file outside R's sources.
  lost <- run(withr::local_tempdir(), list("src/library/stats/R/f.R" = f_src, "src/library/newpkg/R/g.R" = "g <- function() 1 + 1\n"))
  expect_error(base_r_split(lost$tests), "no package owns: src/library/newpkg/R/g.R$")
  built <- fake_joined_package(withr::local_tempdir(), joined_sources, "b()", package = "newpkg")
  expect_error(base_r_split(built), "no package owns: .*/build/library/newpkg/R/newpkg$")
})

test_that("R code with no file name stops the run too", {
  fake <- fake_base_r(withr::local_tempdir(), r = list("src/library/stats/R/f.R" = f_src), tests = "f(TRUE)", examples = "1")
  attr(fake$tests[[1]]$srcref, "srcfile")$filename <- ""
  expect_error(base_r_split(fake$tests), "no package owns: code with no file name, of f$")
})

test_that("the summary cuts off compiled files that no package owns, never an R file", {
  summary <- function(unowned) base_r_summary(
    rows = list(summary = data.frame(package = "stats", covr_status = "ok", line_pct = 70, coverage_examples_pct = 40,
                                     compiled_line_pct = 60, functions_not_measured = 2L)),
    failures = list(examples = character(), tests = character(), general = character()),
    unowned = unowned, info = list(uncompiled = character()))
  compiled <- sprintf("src/extra/tre/t%02d.c", 1:25)
  r_code <- c("src/library/newpkg/R/g.R", "library/newpkg/R/newpkg")
  md <- summary(c(compiled, r_code))
  listed <- grep("^- `", md, value = TRUE)
  expect_identical(listed, paste0("- `", c(r_code, compiled[1:20]), "`"))
  expect_true("- ..." %in% md)
  expect_true("27 files, left out of every row." %in% md)
  expect_false("- ..." %in% summary(c(compiled[1:20], r_code)))
})

#' Runs the collect step on `examples` and `tests`, each a coverage object or an error message covr
#' stops with, and gives the folder its files are in and the message it stopped with, if it did.
collect_run <- function(root, examples, tests, failed = "utils-Ex.Rout.fail") {
  build <- file.path(root, "build"); traces <- file.path(root, "traces"); out <- file.path(root, "out")
  for (d in c(file.path(build, "tests/Examples"), traces, out)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  file.create(file.path(build, "tests/Examples", failed))
  empty <- structure(list(), class = "coverage")
  saveRDS(empty, file.path(traces, "examples-compiled.rds"))
  saveRDS(list(packages = setdiff(BASE_R_PACKAGES, "datasets"), excluded = list(tcltk = "tclvalue"),
               no_srcref = character(), uncompiled = character()), file.path(root, "info.rds"))
  runs <- list(examples = examples, tests = tests)
  code <- function(trace_dir, source_dir) {
    x <- runs[[basename(trace_dir)]]
    if (is.character(x)) stop(x, call. = FALSE)
    x
  }
  stopped <- tryCatch({
    base_r_run(c("collect", file.path(root, "src"), build, traces, file.path(root, "info.rds"), file.path(out, "base-r.rds")),
               code_coverage = code, compiled_coverage = function(build_dir, source_dir) empty)
    NA_character_
  }, error = conditionMessage)
  list(out = out, stopped = stopped)
}

test_that("a split that stops leaves both coverage objects, and what it takes to split them again", {
  root <- withr::local_tempdir()
  examples <- fake_joined_package(withr::local_tempdir(), joined_sources, "z(1)")
  tests <- fake_joined_package(root, joined_sources, "a(TRUE); b()")
  b <- file.path(root, "src/src/library/tcltk/R/b.R")
  writeLines("# not what was built", b)
  got <- collect_run(root, examples, tests)
  expect_match(got$stopped, "doesn't match R's sources")
  expect_setequal(list.files(got$out), c("coverage-examples.rds", "coverage-tests.rds", "info.rds", "failures.rds"))

  writeLines(joined_sources[["b.R"]], b)
  kept <- function(f) readRDS(file.path(got$out, f))
  s <- base_r_rows(kept("coverage-examples.rds"), kept("coverage-tests.rds"), kept("info.rds"), kept("failures.rds"),
                   meta = list(r_version = "4.6.2", run_seconds = 1), source_dir = file.path(root, "src"))$summary
  tk <- s[s$package == "tcltk", ]
  expect_equal(c(tk$lines_total, tk$lines_covered, tk$functions_not_measured), c(6, 4, 1))
  expect_equal(tk$coverage_examples_pct, 100 / 6, tolerance = 1e-5)
  expect_identical(s$covr_status[s$package == "utils"], "test_error")
})

test_that("the examples' coverage is kept as soon as it is made, before the tests' is read", {
  root <- withr::local_tempdir()
  got <- collect_run(root, fake_joined_package(root, joined_sources, "z(1)"), "covr could not read the traces")
  expect_identical(got$stopped, "covr could not read the traces")
  expect_true(file.exists(file.path(got$out, "coverage-examples.rds")))
  expect_false(file.exists(file.path(got$out, "coverage-tests.rds")))
})

test_that("a file that is half written never has the whole one's name", {
  root <- withr::local_tempdir()
  env <- environment(base_r_run)
  # The run is killed while it writes the tests' coverage.
  assign("saveRDS", function(object, file, ...) {
    if (!startsWith(basename(file), "coverage-tests")) return(base::saveRDS(object, file, ...))
    writeLines("half of it", file)
    stop("killed", call. = FALSE)
  }, envir = env)
  withr::defer(rm("saveRDS", envir = env))
  cov <- fake_joined_package(root, joined_sources, "z(1)")
  got <- collect_run(root, cov, cov)
  expect_identical(got$stopped, "killed")
  expect_length(readRDS(file.path(got$out, "coverage-examples.rds")), length(cov))
  expect_false(file.exists(file.path(got$out, "coverage-tests.rds")))
})

test_that("a shard gives the one release of R that all its rows are of", {
  expect_identical(base_r_shard_version(base_r_db("4.5.3")), "4.5.3")
  expect_identical(base_r_shard_version(base_r_db("4.10.0")), "4.10.0")
})

test_that("a shard that is not one release's 14 packages is refused, and the fault is named", {
  refused <- function(path, fault) expect_error(base_r_shard_version(path), fault)
  row <- function(d, ...) rbind(d, utils::modifyList(d[1, ], list(...)))

  refused(base_r_db("4.5.3", summary = function(d) { d$version[3:4] <- "4.6.2"; d }), "rows of R 4.5.3 and 4.6.2")
  both <- base_r_db("4.5.3", summary = function(d) rbind(d, transform(d, version = "4.6.2")))
  refused(both, "rows of R 4.5.3 and 4.6.2")
  refused(base_r_db("4.5.3", summary = function(d) d[d$package != "tcltk", ]), "no row of tcltk")
  refused(base_r_db("4.5.3", summary = function(d) d[0, ]), "no row of base, compiler, .* and utils")

  # CRAN's rows have no catalogue. One of them can also have the name of a package that R has now.
  refused(base_r_db("4.5.3", summary = function(d) row(d, package = "ggplot2", version = "4.0.0", catalogue = NA)),
          "a row of ggplot2, which is not R's own")
  refused(base_r_db("4.5.3", summary = function(d) { d$catalogue[d$package == "parallel"] <- NA; d }),
          "a row of parallel, which is not R's own")
  refused(base_r_db("4.5.3", summary = function(d) row(d, package = "translations")), "a row of translations")

  for (version in list("4.5", "4.5.3-1", "R-4.5.3", "", NA_character_)) {
    refused(base_r_db("4.5.3", summary = function(d) { d$version <- version; d }), "is not a release of R")
  }
})

test_that("a shard with a package's row twice is refused", {
  # open_db() has an index against that. A file made in another way may not.
  path <- base_r_db("4.5.3")
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(con, "DROP INDEX idx_cov_pkg_ver")
  DBI::dbExecute(con, "INSERT INTO coverage_summary SELECT * FROM coverage_summary WHERE package IN ('grid', 'stats')")
  DBI::dbDisconnect(con)
  expect_error(base_r_shard_version(path), "more than one row of grid and stats")
})

test_that("a file that is no coverage database is refused, and none is made", {
  junk <- withr::local_tempfile(fileext = ".db")
  writeLines("not a database", junk)
  expect_error(base_r_shard_version(junk), paste0(basename(junk), ".*not a database"))
  missing <- withr::local_tempfile(fileext = ".db")
  expect_error(base_r_shard_version(missing), basename(missing))
  expect_false(file.exists(missing))
  other <- withr::local_tempfile(fileext = ".db")
  con <- DBI::dbConnect(RSQLite::SQLite(), other)
  DBI::dbExecute(con, "CREATE TABLE other (x)")
  DBI::dbDisconnect(con)
  expect_error(base_r_shard_version(other), "no such table: coverage_summary")
})

test_that("merging an earlier release's shard leaves the current one's rows as they were", {
  code <- function(lines, run) data.frame(package = "stats", file = c("R/lm.R", "R/nls.R"), lines_total = lines, lines_covered = run)
  public <- base_r_db("4.6.2", files = code(c(10L, 20L), c(9L, 11L)))
  con <- open_db(public)
  upsert_coverage(con, data.frame(package = "ggplot2", version = "4.0.0", line_pct = 70), NULL, NULL)
  DBI::dbDisconnect(con)
  rows <- function(where) {
    con <- open_db(public)
    on.exit(DBI::dbDisconnect(con))
    lapply(c("coverage_summary", "coverage_file", "coverage_function"), function(t) {
      DBI::dbGetQuery(con, sprintf("SELECT * FROM %s WHERE %s ORDER BY package, version", t, where))
    })
  }
  before <- rows("version <> '4.5.3'")
  expect_identical(vapply(before, nrow, 1L), c(15L, 2L, 2L))

  shard <- base_r_db("4.5.3", files = code(c(8L, 19L), c(7L, 10L)))
  merge_shards(shard, public)
  expect_identical(rows("version <> '4.5.3'"), before)
  expect_identical(vapply(rows("package <> 'ggplot2'"), nrow, 1L), c(28L, 4L, 4L))
  earlier <- rows("version = '4.5.3'")
  expect_identical(earlier[[1]]$catalogue, rep("r", 14L))
  expect_identical(earlier[[2]]$lines_total, c(8L, 19L))
})

#' The text of the three files under `root` that base_r_prepare_source() may change, one string each.
r_source_text <- function(root) vapply(c("configure", "tests/Makefile.common", "src/library/stats/tests/nlm.R"), function(f) {
  rawToChar(readBin(file.path(root, f), "raw", 1e5))
}, character(1))

test_that("R 4.1.0 to 4.2.3 get the changes to configure and the checks, and nothing else in the files changes", {
  for (version in c("4.1.0", "4.2.3")) {
    old <- version == "4.1.0"
    root <- fake_r_source(nlm = if (old) "2e-5" else "1e-4")
    before <- r_source_text(root)
    did <- base_r_prepare_source(root, version)
    expect_length(did, if (old) 3L else 2L)
    expect_match(did[1], "^configure: ")
    expect_match(did[2], "^tests/Makefile.common: ")
    after <- r_source_text(root)
    expect_identical(after[["configure"]],
                     sub("> 7\n  exit(1);", "> 7\n  exit(0);", before[["configure"]], fixed = TRUE, useBytes = TRUE))
    expect_identical(after[["tests/Makefile.common"]],
                     gsub("$(top_builddir)/bin/R CMD check --install=skip", "$(R3) --install=skip",
                          before[["tests/Makefile.common"]], fixed = TRUE))
    expect_identical(lengths(regmatches(after[[2]], gregexpr("$(R3) --install=skip", after[[2]], fixed = TRUE))), 3L)
    expect_identical(format(file.mode(file.path(root, "configure"))), "755")
    if (!old) expect_identical(after[[3]], before[[3]])
  }
})

test_that("R 4.1.0 to 4.2.1 get the tolerance R 4.2.2 gave stats' test of nlm(), and no other number changes", {
  for (version in c("4.1.0", "4.1.3", "4.2.0", "4.2.1")) {
    root <- fake_r_source(nlm = "2e-5")
    before <- r_source_text(root)[[3]]
    did <- base_r_prepare_source(root, version)
    expect_match(did[3], "^src/library/stats/tests/nlm.R: .*R 4.2.2")
    after <- r_source_text(root)[[3]]
    expect_identical(after, sub("2e-5", "1e-4", before, fixed = TRUE))
    expect_false(identical(after, before))
  }
})

test_that("R 4.3.0 to 4.3.2 get the change to the checks only, and later releases none", {
  for (version in c("4.3.0", "4.3.2")) {
    root <- fake_r_source(libcurl = "exit(0);")
    before <- r_source_text(root)
    did <- base_r_prepare_source(root, version)
    expect_length(did, 1L)
    expect_match(did, "^tests/Makefile.common: ")
    expect_identical(r_source_text(root) == before,
                     c(configure = TRUE, "tests/Makefile.common" = FALSE, "src/library/stats/tests/nlm.R" = TRUE))
  }
  for (version in c("4.3.3", "4.4.0", "4.6.2", "4.10.0", "5.0.0")) {
    root <- fake_r_source(libcurl = "exit(0);", checks = rep(if (version == "4.3.3") "$(R3)" else "$(RCHK)", 2))
    before <- r_source_text(root)
    expect_identical(base_r_prepare_source(root, version), character())
    expect_identical(r_source_text(root), before)
  }
})

test_that("a source that isn't as it should be stops the run, names the file and stays as it was", {
  stops <- function(version, fault, ...) {
    root <- fake_r_source(...)
    before <- r_source_text(root)
    expect_error(base_r_prepare_source(root, version), fault)
    expect_identical(r_source_text(root), before)
  }
  literal <- "$(top_builddir)/bin/R CMD check"
  stops("4.2.3", "R 4.2.3's configure has .* 0 times, not 1", libcurl = "exit(0);")
  stops("4.2.3", "R 4.2.3's tests/Makefile.common has .* 1 time, not 2", checks = c(literal, "$(R3)"))
  stops("4.2.3", "R 4.2.3's tests/Makefile.common has .* 3 times, not 2", checks = rep(literal, 3))
  stops("4.3.2", "R 4.3.2's tests/Makefile.common has .* 0 times, not 2", libcurl = "exit(0);", checks = c("$(R3)", "$(R3)"))
  stops("4.2.1", "R 4.2.1's src/library/stats/tests/nlm.R has .* 0 times, not 1")
  # From the release that has the text as it should be, there is nothing to change.
  stops("4.2.2", "R 4.2.2's src/library/stats/tests/nlm.R has .* 1 time, not 0", nlm = "2e-5")
  stops("4.3.0", "R 4.3.0's configure has .* 1 time, not 0")
  stops("4.3.3", "R 4.3.3's tests/Makefile.common has .* 2 times, not 0", libcurl = "exit(0);")

  root <- fake_r_source()
  base_r_prepare_source(root, "4.2.3")
  expect_error(base_r_prepare_source(root, "4.2.3"), "configure has .* 0 times")
})

test_that("a file that isn't there stops the run only in a release that needs it changed", {
  for (f in c("configure", "tests/Makefile.common")) {
    root <- fake_r_source()
    file.remove(file.path(root, f))
    before <- list.files(root, recursive = TRUE)
    expect_error(base_r_prepare_source(root, "4.2.3"), sprintf("R 4.2.3's source has no %s", f))
    expect_identical(list.files(root, recursive = TRUE), before)
  }
  root <- fake_r_source(nlm = "2e-5")
  file.remove(file.path(root, "src/library/stats/tests/nlm.R"))
  expect_error(base_r_prepare_source(root, "4.2.1"), "R 4.2.1's source has no src/library/stats/tests/nlm.R")
  # A later R that has moved its checks elsewhere has nothing to change here.
  root <- fake_r_source(libcurl = "exit(0);")
  file.remove(file.path(root, "tests/Makefile.common"))
  expect_error(base_r_prepare_source(root, "4.3.2"), "R 4.3.2's source has no tests/Makefile.common")
  expect_identical(base_r_prepare_source(root, "4.7.0"), character())
})

#' Expects the source of R `version` to have the three texts just as often as `times` says, in the order
#' configure, tests/Makefile.common, nlm.R: with that many each is changed, and with one more anywhere the
#' run stops, names the file and changes none. Before R 3.2.0 configure asks nothing of libcurl, and
#' before R 3.5.0 stats has no test of nlm().
expect_texts <- function(version, times) {
  files <- c("configure", "tests/Makefile.common", "src/library/stats/tests/nlm.R")
  texts <- c("#if LIBCURL_VERSION_MAJOR > 7\n  exit(1);\n", "$(top_builddir)/bin/R CMD check --install=skip",
             "est = c(2e-5,  1e-10, 1e-14)")
  source <- function() fake_r_source(libcurl = if (version >= "3.2.0") sprintf("exit(%d);", times[1]),
                                     checks = rep("$(top_builddir)/bin/R CMD check", times[2]),
                                     nlm = if (version >= "3.5.0") c("1e-4", "2e-5")[times[3] + 1],
                                     clears = version != "3.1.0", envir = parent.frame())
  count <- function(text, file) lengths(regmatches(file, gregexpr(text, file, fixed = TRUE, useBytes = TRUE)))
  root <- source()
  did <- base_r_prepare_source(root, version)
  expect_identical(sub(": .*", "", did), c(files[times > 0], if (version == "3.1.0") "src/main/gram.c"), info = version)
  for (i in which(file.exists(file.path(root, files)))) {
    expect_identical(count(texts[i], rawToChar(readBin(file.path(root, files[i]), "raw", 1e5))), 0L, info = version)
  }
  for (i in seq_along(files)) {
    root <- source()
    cat(texts[i], file = file.path(root, files[i]), append = TRUE)
    before <- tools::md5sum(list.files(root, recursive = TRUE, full.names = TRUE))
    expect_error(base_r_prepare_source(root, version),
                 sprintf("R %s's %s has .* %d times?, not %d", version, files[i], times[i] + 1L, times[i]))
    expect_identical(tools::md5sum(list.files(root, recursive = TRUE, full.names = TRUE)), before, info = version)
  }
}

# How often each text is there was counted in the sources of the releases on both sides of each change.
test_that("up to R 3.0.3 one rule checks R's own packages, and from R 3.1.0 two", {
  expect_texts("3.0.0", c(0L, 1L, 0L))
  expect_texts("3.0.3", c(0L, 1L, 0L))
  expect_texts("3.1.0", c(0L, 2L, 0L))
})

test_that("up to R 3.1.3 configure asks nothing of libcurl, and from R 3.2.0 it refuses libcurl 8", {
  expect_texts("3.1.3", c(0L, 2L, 0L))
  expect_texts("3.2.0", c(1L, 2L, 0L))
})

test_that("R 3.2.2 to 3.2.5 accept libcurl 8 by themselves, and R 3.2.1 doesn't", {
  expect_texts("3.2.1", c(1L, 2L, 0L))
  expect_texts("3.2.2", c(0L, 2L, 0L))
})

test_that("R 3.3.0 refuses libcurl 8 again, after R 3.2.5", {
  expect_texts("3.2.5", c(0L, 2L, 0L))
  expect_texts("3.3.0", c(1L, 2L, 0L))
})

test_that("stats' test of nlm() needs its change from R 3.5.0 on", {
  expect_texts("3.4.4", c(1L, 2L, 0L))
  expect_texts("3.5.0", c(1L, 2L, 1L))
  expect_texts("4.0.5", c(1L, 2L, 1L))
})

test_that("R 3.1.0's parser clears its table before each file, as R 3.1.1's does, on a line that is there already", {
  parser <- function(root) readLines(file.path(root, "src/main/gram.c"))
  root <- fake_r_source(libcurl = NULL, nlm = NULL, clears = FALSE)
  before <- parser(root)
  did <- base_r_prepare_source(root, "3.1.0")
  expect_match(did[2], "^src/main/gram.c: .*R 3.1.1")
  after <- parser(root)
  # The compiled code of src/main is in base's figures, so the number of its lines must stay.
  expect_length(after, length(before))
  expect_identical(which(after != before), 3L)
  expect_identical(after[3], "    ParseState.data_count = 0 ; for (int i = 1; i <= ID_COUNT; i++) ID_ID( i ) = 0;")

  # R 3.1.0 only: the release after has the lines, and one that lacks them is not what was looked at.
  root <- fake_r_source(libcurl = NULL, nlm = NULL, clears = TRUE)
  before <- parser(root)
  expect_length(base_r_prepare_source(root, "3.1.1"), 1L)
  expect_identical(parser(root), before)
  expect_error(base_r_prepare_source(fake_r_source(libcurl = NULL, nlm = NULL, clears = TRUE), "3.1.0"), "gram.c has .* 0 times, not 1")
  expect_error(base_r_prepare_source(fake_r_source(libcurl = NULL, nlm = NULL, clears = FALSE), "3.1.1"), "gram.c has .* 1 time, not 0")
  expect_error(base_r_prepare_source(fake_r_source(libcurl = NULL, nlm = NULL), "3.1.0"), "3.1.0's source has no src/main/gram.c")
})
