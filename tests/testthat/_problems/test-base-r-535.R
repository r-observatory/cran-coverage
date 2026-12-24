# Extracted from test-base-r.R:535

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
