# Trial: what base-r.yml's instrument step does, as a file, since Rscript before R 3.6 can't take -e with several lines.
# In one pair of braces that ends in quit(): up to R 3.1 the end of a forked process moves the place where R reads on.
{
  options(warn = 1, error = quote({ traceback(2); quit(status = 1) }))
  info <- covr::instrument_base_r(Sys.getenv("SRC"), lib = file.path(Sys.getenv("BUILD"), "library"), trace_dir = Sys.getenv("TRACES"), cores = 4L)
  saveRDS(info, "/opt/r/info.rds")
  cat("instrumented:", info$packages, "\n")
  cat("left out:", length(unlist(info$excluded)), " no srcref:", length(info$no_srcref), " not compiled:", length(info$uncompiled), "\n")
  quit(status = 0)
}
