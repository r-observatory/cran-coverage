# Extracted from test-base-r.R:309

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
root <- withr::local_tempdir()
tests <- fake_joined_package(root, joined_sources, "a(TRUE); b()")
examples <- fake_joined_package(withr::local_tempdir(), joined_sources, "z(1)")
got <- base_r_rows(examples, tests,
                     info = list(packages = setdiff(BASE_R_PACKAGES, "datasets"), excluded = list(tcltk = c("p", "q")),
                                 no_srcref = character()),
                     failures = list(examples = character(), tests = character(), general = character()),
                     meta = list(r_version = "4.6.2", run_seconds = 1))
tk <- got$summary[got$summary$package == "tcltk", ]
expect_equal(c(tk$lines_total, tk$lines_covered), c(6, 4))
expect_equal(tk$line_pct, 100 * 4 / 6, tolerance = 1e-5)
expect_equal(tk$coverage_examples_pct, 100 / 6, tolerance = 1e-5)
expect_identical(tk$functions_not_measured, 2L)
expect_identical(got$file$file, c("R/a.R", "R/b.R", "R/unix/zzz.R"))
expect_equal(got$file$lines_covered, c(2, 2, 0))
