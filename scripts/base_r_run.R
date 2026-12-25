# The base-R run's steps that the R it built runs, with covr in that R's library (R_LIBS):
#   Rscript scripts/base_r_run.R compiled <source_dir> <build_dir> <out.rds>
#   Rscript scripts/base_r_run.R collect <source_dir> <build_dir> <traces_dir> <info.rds> <out.rds>
# See base_r_run() in scripts/base_r.R. Run from the repository root.
for (s in c("older_r.R", "config.R", "coverage.R", "base_r.R")) source(file.path("scripts", s))
base_r_run(commandArgs(trailingOnly = TRUE))
