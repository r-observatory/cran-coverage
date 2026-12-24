# Extracted from test-base-r.R:458

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"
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

# test -------------------------------------------------------------------------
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
