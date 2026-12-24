# Extracted from test-base-r.R:6

# test -------------------------------------------------------------------------
f <- c("src/library/stats/R/lm.R", "src/library/stats/src/loessc.c", "src/library/stats/R/unix/sysx.R",
         "src/main/eval.c", "src/nmath/dnorm.c", "src/appl/dqrdc2.f", "src/unix/sys-std.c",
         "src/library/grDevices/src/cairo/cairoFns.c", "src/library/translations/R/x.R",
         "src/modules/lapack/Lapack.c", "src/include/Defn.h", "src/extra/tre/tre-compile.c")
o <- base_r_owner(f)
