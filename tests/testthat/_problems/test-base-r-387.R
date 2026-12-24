# Extracted from test-base-r.R:387

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
compiled <- list("src/extra/tre/regcomp.c" = list(examples = 1, tests = 1))
run <- function(root, r) fake_base_r(root, r = r, tests = "1", examples = "1", compiled = compiled)
ok <- run(withr::local_tempdir(), list("src/library/stats/R/f.R" = f_src))
expect_identical(base_r_split(ok$tests)$unowned, "src/extra/tre/regcomp.c")
