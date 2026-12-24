# Extracted from test-base-r.R:31

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
for (absolute in c(TRUE, FALSE)) {
    run <- fake_base_r(withr::local_tempdir(), r = list("src/library/stats/R/f.R" = f_src),
                       tests = "f(TRUE)", examples = "f(TRUE); f(FALSE)",
                       compiled = list("src/main/eval.c" = list(examples = c(1, 1), tests = c(1, 0)),
                                       "src/modules/lapack/Lapack.c" = list(examples = 1, tests = 1)),
                       absolute = absolute)
    got <- base_r_rows(run$examples, run$tests,
                       info = list(packages = setdiff(BASE_R_PACKAGES, "datasets"),
                                   excluded = list(stats = c("g", "h")), no_srcref = "k"),
                       failures = list(examples = character(), tests = character(), general = character()),
                       meta = list(r_version = "4.6.2", run_seconds = 1))
    s <- got$summary
    expect_setequal(s$package, BASE_R_PACKAGES)
    st <- s[s$package == "stats", ]
    expect_identical(c(st$version, st$catalogue, st$covr_status), c("4.6.2", "r", "ok"))
    expect_equal(st$coverage_examples_pct, 100)
    expect_equal(st$line_pct, 200 / 3, tolerance = 0.01)
    expect_identical(st$functions_not_measured, 2L)
    b <- s[s$package == "base", ]
    expect_equal(c(b$compiled_lines_total, b$compiled_lines_covered), c(2, 1))   # eval.c only; Lapack.c is no package's
    expect_identical(b$functions_not_measured, 1L)
    expect_identical(got$unowned, "src/modules/lapack/Lapack.c")
    expect_identical(unique(got$file$file[got$file$package == "stats"]), "R/f.R")
  }
