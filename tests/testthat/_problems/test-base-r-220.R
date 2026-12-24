# Extracted from test-base-r.R:220

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
cov <- fake_line_package(withr::local_tempdir())
env <- environment(base_r_split)
real <- get("base_r_renamed_original", envir = env)
assign("base_r_renamed_original", function(alias, new_name, originals) alias$original, envir = env)
withr::defer(assign("base_r_renamed_original", real, envir = env))
expect_error(base_r_split(cov), "splitting changed covr's count of stats's lines")
