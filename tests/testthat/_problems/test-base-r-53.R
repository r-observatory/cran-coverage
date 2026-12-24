# Extracted from test-base-r.R:53

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
run <- fake_base_r(withr::local_tempdir(), r = list("src/library/stats/R/f.R" = f_src),
                     tests = "f(TRUE)", examples = "f(TRUE)", compiled = list())
s <- base_r_rows(run$examples, run$tests,
                   info = list(packages = setdiff(BASE_R_PACKAGES, c("datasets", "tcltk")), excluded = list(), no_srcref = character()),
                   failures = list(examples = "utils", tests = character(), general = "reg-tests-1d"),
                   meta = list(r_version = "4.6.2", run_seconds = 1))$summary
