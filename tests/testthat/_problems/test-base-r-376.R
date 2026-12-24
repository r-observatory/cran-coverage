# Extracted from test-base-r.R:376

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
root <- withr::local_tempdir()
cov <- fake_joined_package(root, joined_sources, "a(TRUE); b()")
file.rename(file.path(root, "src"), file.path(root, "elsewhere"))
expect_error(base_r_split(cov), "doesn't match R's sources")
expect_length(base_r_split(cov, file.path(root, "elsewhere"))$by_package$tcltk, length(cov))
