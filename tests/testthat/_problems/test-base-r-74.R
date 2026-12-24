# Extracted from test-base-r.R:74

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
run <- fake_base_r(withr::local_tempdir(), r = list("src/library/stats/R/f.R" = f_src,
                                                      "src/library/stats/R/g.R" = "g <- function() 1\n"),
                     tests = "f(TRUE); g()", examples = "f(TRUE)")
before <- covr:::display_name(run$tests)
first <- base_r_split(run$tests)
