# Extracted from test-base-r.R:657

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
r_source_text <- function(root) vapply(c("configure", "tests/Makefile.common", "src/library/stats/tests/nlm.R"), function(f) {
  rawToChar(readBin(file.path(root, f), "raw", 1e5))
}, character(1))

# test -------------------------------------------------------------------------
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
root <- fake_r_source(libcurl = "exit(0);")
file.remove(file.path(root, "tests/Makefile.common"))
expect_error(base_r_prepare_source(root, "4.3.2"), "R 4.3.2's source has no tests/Makefile.common")
expect_identical(base_r_prepare_source(root, "4.7.0"), character())
