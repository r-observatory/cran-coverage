# Extracted from test-base-r.R:368

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
cov <- fake_joined_package(withr::local_tempdir(), joined_sources, "a(TRUE); b()")
env <- environment(base_r_split)
real <- get("base_r_unjoin", envir = env)
assign("base_r_unjoin", function(...) {
    own <- real(...)
    own$entries[] <- lapply(own$entries, function(e) {
      e$srcref <- srcref(attr(e$srcref, "srcfile"), as.integer(e$srcref) + c(1L, 0L, 1L, 0L, 0L, 0L, 1L, 1L))
      e
    })
    own
  }, envir = env)
withr::defer(assign("base_r_unjoin", real, envir = env))
expect_error(base_r_split(cov), "splitting changed covr's count of tcltk's lines: 6 lines, 4 run, before")
