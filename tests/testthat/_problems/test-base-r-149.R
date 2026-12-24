# Extracted from test-base-r.R:149

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
root <- withr::local_tempdir()
fake <- fake_base_r(root, r = list("src/library/stats/R/a.R" = c("f <- function(x) {", "  x + 1", "}")),
                      tests = "f(1)", examples = "1")
dir.create(file.path(root, "src/library/stats/src"), recursive = TRUE)
c_file <- file.path(root, "src/library/stats/src/a.c")
writeLines(c("int x;", "int y;"), c_file)
compiled <- structure(unclass(covr:::line_coverages(c_file, data.frame(line = 1:2), c(1, 0), c("f_c", "f_c"))),
                        class = "coverage")
both <- base_r_combine(fake$tests, compiled, root)
