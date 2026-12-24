# Extracted from test-base-r.R:132

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
shard <- shard_with(data.frame(package = setdiff(BASE_R_PACKAGES, "tcltk"), version = "4.6.2",
                                 covr_version = "4.1.0", catalogue = "r"))
