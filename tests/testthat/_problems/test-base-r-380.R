# Extracted from test-base-r.R:380

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
root <- withr::local_tempdir()
cov <- fake_joined_package(root, joined_sources, "a(TRUE); b()")
file.rename(file.path(root, "src"), file.path(root, "elsewhere"))
expect_error(base_r_split(cov), "doesn't match R's sources")
expect_length(base_r_split(cov, file.path(root, "elsewhere"))$by_package$tcltk, length(cov))
rows <- base_r_rows(cov, cov, info = list(packages = "tcltk", excluded = list(), no_srcref = character()),
                      failures = list(examples = character(), tests = character(), general = character()),
                      meta = list(r_version = "4.6.2", run_seconds = 1), source_dir = file.path(root, "elsewhere"))
expect_equal(rows$summary$lines_total[rows$summary$package == "tcltk"], 6)
