# The steps of .github/workflows/earliest-r.yml that today's R runs on an old release's R code, with covr 4.1.0 (see
# scripts/r_code.R). <work>/src is R's unpacked source, and <work>/out takes what is kept:
#   Rscript scripts/r_code_run.R mark <release> <work>            counters into the source
#   Rscript scripts/r_code_run.R count <release> <work>           what the runs counted, by line, package, file and function
#   Rscript scripts/r_code_run.R by-covr <release> <work> <raw>   covr's own figures, from base-r.yml's unpacked raw file
for (f in c("config.R", "coverage.R", "base_r.R", "r_code.R")) source(file.path("scripts", f))
args <- commandArgs(trailingOnly = TRUE)
if (!length(args) || length(args) != c(mark = 3L, count = 3L, `by-covr` = 4L)[args[1]]) {
  stop("usage: r_code_run.R mark|count|by-covr <release> <work> [<raw>]", call. = FALSE)
}
release <- args[2]
work <- args[3]
out <- file.path(work, "out")
kept <- file.path(work, "original")
source_dir <- file.path(work, "src")
dir.create(out, showWarnings = FALSE)
save <- function(x, name) {
  path <- file.path(out, name)
  utils::write.table(x, if (grepl("[.]gz$", name)) gzfile(path) else path, sep = "\t", quote = FALSE, row.names = FALSE, na = "")
}

if (args[1] == "mark") {
  files <- r_code_files(source_dir)
  for (p in names(files)) for (f in files[[p]]) {
    to <- file.path(kept, p, f)
    dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(source_dir, "src", "library", p, f), to)
  }
  save(r_code_no_lines(source_dir), "no-lines.tsv.gz")
  counters <- r_code_release(source_dir, release, paste(readLines("scripts/r_code_counter.c"), collapse = "\n"))
  save(counters, "counters.tsv.gz")
  save(attr(counters, "defined"), "defined.tsv.gz")
  dir.create(file.path(work, "counts"), showWarnings = FALSE)
  writeLines(unique(counters$package), file.path(work, "packages.txt"))
  writeBin(raw(8L * nrow(counters)), file.path(work, "counts", "now"))
  print(table(counters$package))
}

if (args[1] == "count") {
  read <- function(name) utils::read.delim(file.path(out, name), quote = "", comment.char = "", stringsAsFactors = FALSE, na.strings = "")
  got <- r_code_results(read("counters.tsv.gz"), out, kept, release, read("defined.tsv.gz"))
  for (n in c("lines", "files", "functions")) if (!is.null(got[[n]])) save(got[[n]], paste0(n, ".tsv.gz"))
  save(got$packages, "packages.tsv")
  save(got$differences, "differences.tsv")
  print(got$packages, row.names = FALSE)
  print(got$differences, row.names = FALSE)
}

if (args[1] == "by-covr") {
  by_covr <- r_code_by_covr(args[4], source_dir)
  save(by_covr, "by-covr.tsv")
  print(by_covr, row.names = FALSE)
}
