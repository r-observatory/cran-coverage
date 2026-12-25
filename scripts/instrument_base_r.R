# The base-R run's step that instruments the base packages, run by the R it built, with covr in that R's library (R_LIBS):
#   Rscript scripts/instrument_base_r.R <source_dir> <build_dir> <traces_dir> <info.rds>
# info.rds gets what covr says of them. An error ends it with exit code 1.
#
# A file for all releases, since before R 3.6.0 Rscript -e takes one line only. And one expression in braces that ends in
# quit(): covr forks here, and up to R 3.1 the end of a forked process moves the place where R reads on in a file.
{
  options(warn = 1)   # each warning beside what caused it, in the log
  args <- commandArgs(trailingOnly = TRUE)
  info <- covr::instrument_base_r(args[1], lib = file.path(args[2], "library"), trace_dir = args[3], cores = 4L)
  saveRDS(info, args[4])
  cat("instrumented:", info$packages, "\n")
  quit(status = 0)
}
