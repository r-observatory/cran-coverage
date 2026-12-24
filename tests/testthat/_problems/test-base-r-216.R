# Extracted from test-base-r.R:216

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
cov <- fake_line_package(withr::local_tempdir())
env <- environment(base_r_split)
