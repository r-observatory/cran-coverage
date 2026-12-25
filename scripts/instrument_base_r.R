# Instruments the base packages of the R this runs in: Rscript scripts/instrument_base_r.R. A file, since Rscript before
# R 3.6 can't take -e with several lines, and one pair of braces that ends in quit(): up to R 3.1 the end of a forked process
# moves the place where R reads on in a file.
{
  options(warn = 1)
  info <- covr::instrument_base_r(Sys.getenv("SRC"), lib = file.path(Sys.getenv("BUILD"), "library"),
                                  trace_dir = Sys.getenv("TRACES"), cores = 4L)
  saveRDS(info, "/opt/r/info.rds")
  cat("instrumented:", info$packages, "\n")
  quit(status = 0)
}
