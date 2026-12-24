# Extracted from test-base-r.R:638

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
stops("4.2.2", "R 4.2.2's src/library/stats/tests/nlm.R has .* 1 time, not 0", nlm = "2e-5")
stops("4.3.0", "R 4.3.0's configure has .* 1 time, not 0")
stops("4.3.3", "R 4.3.3's tests/Makefile.common has .* 2 times, not 0", libcurl = "exit(0);")
root <- fake_r_source()
base_r_prepare_source(root, "4.2.3")
