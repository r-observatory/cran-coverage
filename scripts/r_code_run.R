# The two steps of the trial that today's R runs, with covr 4.1.0 (see scripts/r_code.R):
#   Rscript scripts/r_code_run.R mark <release> <work>    counters into <work>/src, R's unpacked source
#   Rscript scripts/r_code_run.R lines <release> <work>   lines of R code, and which of them ran, from <work>/out
for (f in c("config.R", "coverage.R", "r_code.R")) source(file.path("scripts", f))
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L) stop("usage: r_code_run.R mark|lines <release> <work>", call. = FALSE)
release <- args[2]
work <- args[3]
out <- file.path(work, "out")
kept <- file.path(work, "original")

if (args[1] == "mark") {
  source_dir <- file.path(work, "src")
  files <- r_code_files(source_dir)
  for (p in names(files)) for (f in files[[p]]) {
    to <- file.path(kept, p, f)
    dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(source_dir, "src", "library", p, f), to)
  }
  counters <- r_code_release(source_dir, release, paste(readLines("scripts/r_code_counter.c"), collapse = "\n"))
  dir.create(out, showWarnings = FALSE)
  dir.create(file.path(work, "counts"), showWarnings = FALSE)
  utils::write.table(counters, gzfile(file.path(out, "counters.tsv.gz")), sep = "\t", quote = FALSE, row.names = FALSE)
  writeLines(unique(counters$package), file.path(work, "packages.txt"))
  writeBin(raw(8L * nrow(counters)), file.path(work, "counts", "now"))
  print(table(counters$package))
}

if (args[1] == "lines") {
  counters <- utils::read.delim(gzfile(file.path(out, "counters.tsv.gz")), quote = "", stringsAsFactors = FALSE)
  lines <- r_code_all_lines(counters, out, kept)
  utils::write.table(lines, gzfile(file.path(out, "lines.tsv.gz")), sep = "\t", quote = FALSE, row.names = FALSE)
  writeLines(r_code_table(lines, release))
}
