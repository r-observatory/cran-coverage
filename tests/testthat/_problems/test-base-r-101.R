# Extracted from test-base-r.R:101

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
md <- base_r_summary(rows = list(summary = data.frame(package = "stats", covr_status = "ok", line_pct = 70,
                                                       coverage_examples_pct = 40, compiled_line_pct = 60,
                                                       functions_not_measured = 2L)),
                       failures = list(examples = character(), tests = character(), general = "reg-tests-1d.Rout.fail"),
                       unowned = "src/modules/lapack/Lapack.c", info = list(uncompiled = "z"))
