# Extracted from test-base-r.R:86

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
d <- withr::local_tempdir()
dir.create(file.path(d, "Examples"))
dir.create(file.path(d, "stats.Rcheck/tests"), recursive = TRUE)
file.create(file.path(d, c("Examples/utils-Ex.Rout.fail", "stats.Rcheck/tests/nls.Rout.fail",
                             "reg-tests-1d.Rout.fail", "Examples/base-Ex.Rout")))
expect_identical(base_r_failures(d), list(examples = "utils", tests = "stats", general = "reg-tests-1d.Rout.fail"))
