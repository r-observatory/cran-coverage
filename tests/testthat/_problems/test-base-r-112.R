# Extracted from test-base-r.R:112

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
d <- withr::local_tempdir()
dir.create(file.path(d, "MASS.Rcheck/tests"), recursive = TRUE)
dir.create(file.path(d, "Examples"))
file.create(file.path(d, c("MASS.Rcheck/tests/scripts.Rout.fail", "Examples/MASS-Ex.Rout.fail")))
expect_identical(base_r_failures(d), list(examples = character(), tests = character(),
                                            general = c("Examples/MASS-Ex.Rout.fail", "MASS.Rcheck/tests/scripts.Rout.fail")))
