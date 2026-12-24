# Extracted from test-base-r.R:194

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
out <- withr::local_tempfile(fileext = ".rds")
base_r_run(c("compiled", "/r/src", "/r/build", out),
             compiled_coverage = function(build_dir, source_dir) list(build = build_dir, source = source_dir))
