# Extracted from test-base-r.R:267

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
d <- withr::local_tempdir()
check_log <- function(pkg, lines) {
    dir.create(file.path(d, paste0(pkg, ".Rcheck")))
    writeLines(lines, file.path(d, paste0(pkg, ".Rcheck"), "00check.log"))
  }
check_log("grid", c("* checking whether package 'grid' can be loaded ... ERROR", "Status: 1 ERROR"))
check_log("splines", c("* checking tests ...", "  Running 'spline-tst.R'", " OK",
                         "* checking for detritus in the temp directory ... ERROR", "Status: 1 ERROR"))
check_log("stats", c("* checking tests ...", "  Running 'nls.R'", " OK", "* DONE", "Status: OK"))
check_log("MASS", c("* checking whether package 'MASS' can be loaded ... ERROR", "Status: 1 ERROR"))
got <- base_r_failures(d)
