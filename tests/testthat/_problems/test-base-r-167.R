# Extracted from test-base-r.R:167

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
withr::local_envvar(BASE_R_RUN_SECONDS = "3600")
root <- withr::local_tempdir()
build <- withr::local_tempdir()
traces <- withr::local_tempdir()
out_dir <- withr::local_tempdir()
fake <- fake_base_r(root, r = list("src/library/stats/R/a.R" = c("f <- function(x) {", "  x + 1", "}")),
                      tests = "f(1)", examples = "1",
                      compiled = list("src/modules/lapack/Lapack.c" = list(examples = 1, tests = 1)))
empty <- structure(list(), class = "coverage")
saveRDS(empty, file.path(traces, "examples-compiled.rds"))
info <- list(packages = setdiff(BASE_R_PACKAGES, c("datasets", "tcltk")), excluded = list(stats = "pbinom"),
               no_srcref = character(), uncompiled = character())
