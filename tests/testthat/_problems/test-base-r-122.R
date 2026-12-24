# Extracted from test-base-r.R:122

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
p <- withr::local_tempfile(fileext = ".db")
expect_true(base_r_due(p, "4.6.2", "4.1.0"))
