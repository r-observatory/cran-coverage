# Extracted from test-base-r.R:93

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
expect_error(base_r_check_steps(c(build = 0L, instrument = 0L, examples = 2L, tests = 124L, collect = 0L)),
               "did not finish: tests")
expect_error(base_r_check_steps(c(build = 2L, instrument = 0L, examples = 0L, tests = 0L, collect = 0L)), "build")
expect_true(base_r_check_steps(c(build = 0L, instrument = 0L, examples = 2L, tests = 2L, collect = 0L)))
