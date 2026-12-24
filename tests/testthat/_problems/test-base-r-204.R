# Extracted from test-base-r.R:204

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
cov <- fake_line_package(withr::local_tempdir())
own <- covr::tally_coverage(cov, by = "line")
own_f <- own[basename(own$filename) == "f.R", ]
stats <- base_r_split(cov)$by_package$stats
