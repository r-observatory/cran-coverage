# Extracted from test-base-r.R:321

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
cov <- fake_joined_package(withr::local_tempdir(), joined_sources, "a(TRUE); b()")
seen <- function(cov) lapply(unclass(cov), function(e) {
    srcfile <- attr(e$srcref, "srcfile")
    list(as.integer(e$srcref), srcfile$filename, srcfile$lines, e$value, e$functions)
  })
before <- seen(cov)
first <- base_r_split(cov)
