# Extracted from test-base-r.R:228

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
fake <- fake_base_r(withr::local_tempdir(), r = list("src/library/base/R/a.R" = "f <- function(x) x + 1"),
                      tests = "f(1)", examples = "f(1)")
info <- list(packages = setdiff(BASE_R_PACKAGES, c("datasets", "tcltk")),
               excluded = list(base = c("print", "nchar"), tcltk = "tclvalue"),
               no_srcref = c("nchar", "Recall"), uncompiled = character())
