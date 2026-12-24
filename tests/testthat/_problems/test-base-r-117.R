# Extracted from test-base-r.R:117

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
expect_error(base_r_check_steps(c(build = 0L, instrument = 0L, examples = 0L, tests = 0L, collect = NA)), "collect")
expect_error(base_r_check_steps(c(build = 0L, instrument = 0L, examples = 0L, tests = 0L)), "collect")
