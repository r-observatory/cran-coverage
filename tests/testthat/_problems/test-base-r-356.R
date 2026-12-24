# Extracted from test-base-r.R:356

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
cov <- fake_joined_package(withr::local_tempdir(), joined_sources, "a(TRUE); b()")
env <- environment(base_r_split)
