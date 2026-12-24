# Extracted from test-base-r.R:341

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
root <- withr::local_tempdir()
cov <- fake_joined_package(root, joined_sources, "b()")
b <- file.path(root, "src/src/library/tcltk/R/b.R")
joined <- "build/library/tcltk/R/tcltk doesn't match R's sources"
writeLines(sub("y [+] 1", "y + 2", joined_sources[["b.R"]]), b)
expect_error(base_r_split(cov), paste0(joined, ": its line 19 is not line 6 of src/library/tcltk/R/b.R"))
writeLines(c(joined_sources[["b.R"]], "# more"), b)
expect_error(base_r_split(cov), paste0(joined, ": its line 21 is not line 8 of src/library/tcltk/R/b.R"))
writeLines(joined_sources[["b.R"]][-7], b)
expect_error(base_r_split(cov), paste0(joined, ": its line 20, after src/library/tcltk/R/b.R, begins no file of src/library/tcltk/R"))
file.remove(b)
expect_error(base_r_split(cov), paste0(joined, ": its line 14, after src/library/tcltk/R/unix/zzz.R, begins no file of src/library/tcltk/R"))
twice <- fake_joined_package(withr::local_tempdir(), c(joined_sources, joined_sources["b.R"]), "b()")
expect_error(base_r_split(twice), paste0(joined, ": its line 21, after src/library/tcltk/R/b.R, begins no file of src/library/tcltk/R"))
