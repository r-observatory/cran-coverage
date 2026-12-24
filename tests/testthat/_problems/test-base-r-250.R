# Extracted from test-base-r.R:250

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
local_mocked_bindings(base_r_compiled_coverage = function(build_dir, source_dir, ..., cores = 1L) cores,
                        .package = "covr")
