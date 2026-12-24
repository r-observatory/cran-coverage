# Extracted from test-base-r.R:351

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
twin <- list("twin.R" = joined_sources[["b.R"]])
cov <- fake_joined_package(withr::local_tempdir(), joined_sources, "b()", extra = twin)
expect_error(base_r_split(cov), "line 14 begins src/library/tcltk/R/b.R and src/library/tcltk/R/twin.R alike")
cov <- fake_joined_package(withr::local_tempdir(), joined_sources, "b()",
                             extra = list("windows/zzz.R" = joined_sources[["unix/zzz.R"]]))
expect_length(base_r_split(cov)$by_package$tcltk, length(cov))
