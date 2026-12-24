# Extracted from test-base-r.R:399

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
fake <- fake_base_r(withr::local_tempdir(), r = list("src/library/stats/R/f.R" = f_src), tests = "f(TRUE)", examples = "1")
attr(fake$tests[[1]]$srcref, "srcfile")$filename <- ""
expect_error(base_r_split(fake$tests), "no package owns: code with no file name, of f$")
