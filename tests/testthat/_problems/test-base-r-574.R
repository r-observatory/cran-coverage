# Extracted from test-base-r.R:574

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
