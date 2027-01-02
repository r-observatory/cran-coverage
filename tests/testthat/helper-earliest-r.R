# Small results of measuring an early release of R, as scripts/earliest_r.sh leaves them.

#' What one release's measuring leaves, in a new folder: gcov's text of each run, the facts, the steps and the names of
#' R's own source files. `runs` is a list of the text's lines, by run. Its R code is as r_code_kept() makes it, with `code`
#' for its arguments.
measured <- function(runs, facts = c("system\tgcov\tgcov (Debian 4.3.2-1.1) 4.3.2", "system\tlocale\tC", "system\tversion\t1.3.1", "system\timage\tabc",
                                     "examples\tbase\tok", "tests\tall\ttest-Specific test-Reg"),
                     files = c("src/main/arithmetic.c", "src/main/gram.y", "src/main/gram.c", "src/nmath/fround.c",
                               "src/library/mva/src/dblcen.c"), code = list(), envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  for (r in names(runs)) {
    con <- gzfile(file.path(dir, sprintf("gcov-%s.txt.gz", r)), "w")
    writeLines(runs[[r]], con)
    close(con)
  }
  writeLines(facts, file.path(dir, "facts.tsv"))
  writeLines(files, file.path(dir, "files.txt"))
  writeLines(c("configure 10 0", "make 100 0", "examples 30 2"), file.path(dir, "steps.tsv"))
  writeLines("0abc  R-1/R-1.3.1.tgz", file.path(dir, "source.txt"))
  do.call(r_code_kept, c(list(dir), code))
  dir
}

#' The results of a release's R code in the folder r-code of `dir`, as scripts/r_code_run.R leaves them. Each of `packages`
#' has `size` lines of R code in one file with two functions, and its numbers say how many of them, from the first one on, ran
#' when R started, in its examples and in its tests. `no_lines` are lines of compiled code that covr leaves out of a share,
#' by file.
r_code_kept <- function(dir, packages = list(base = c(1, 20, 30)), facts = readLines(file.path(dir, "facts.tsv")), no_lines = list(),
                        differences = data.frame(package = character(), name = character(), what = character(), lines = integer()), by_covr = NULL, size = 40L) {
  to <- file.path(dir, "r-code")
  dir.create(to, showWarnings = FALSE)
  has_tests <- !any(grepl("^tests\tall\tnone", facts))
  each <- function(one) do.call(rbind, Map(one, names(packages), packages))
  tables <- list(
    lines.tsv.gz = each(function(p, n) {
      d <- data.frame(package = p, file = "R/a.R", line = seq_len(size), start = seq_len(size) <= n[1], examples = seq_len(size) <= n[2], tests = seq_len(size) <= n[3])
      if (has_tests) d else d[names(d) != "tests"]
    }),
    packages.tsv = each(function(p, n) data.frame(package = p, lines_total = size, examples_covered = n[2], tests_covered = if (has_tests) n[3] else NA,
                                                  either_covered = max(n[2], if (has_tests) n[3]), expr_total = 50L, expr_covered = if (has_tests) n[3] + 5L else NA)),
    files.tsv.gz = if (has_tests) each(function(p, n) data.frame(package = p, file = "R/a.R", lines_covered = n[3], lines_total = size, coverage_pct = 100 * n[3] / size)),
    functions.tsv.gz = if (has_tests) each(function(p, n) data.frame(package = p, file = "R/a.R", label = c("f", "g"), lines_covered = c(min(n[3], size / 2), max(n[3] - size / 2, 0)),
                                                                     lines_total = size %/% 2L, coverage_pct = 200 / size * c(min(n[3], size / 2), max(n[3] - size / 2, 0)))),
    `no-lines.tsv.gz` = {
      files <- grep("[.](c|f|y|h)$", readLines(file.path(dir, "files.txt")), value = TRUE)
      data.frame(file = files, lines = vapply(files, function(f) paste(no_lines[[f]], collapse = " "), ""))
    },
    differences.tsv = differences, `by-covr.tsv` = by_covr)
  for (n in names(tables)) if (!is.null(tables[[n]])) {
    path <- file.path(to, n)
    utils::write.table(tables[[n]], if (grepl("gz$", n)) gzfile(path) else path, sep = "\t", quote = FALSE, row.names = FALSE, na = "")
  }
  writeLines(facts, file.path(to, "facts.tsv"))
  writeLines(c("configure 5 0", "make 50 0", "check-base 5 0"), file.path(to, "steps.tsv"))
  file.copy(file.path(dir, "source.txt"), to, overwrite = TRUE)
  invisible(dir)
}

#' gcov's text on one file, as scripts/earliest_r.sh keeps it: `counts` has each line's count, by its number.
report <- function(source, ...) {
  counts <- c(...)
  c(sprintf("        -:    0:Source:%s", source), sprintf("%9s:%5s:", ifelse(counts == 0, "#####", counts), names(counts)))
}

#' A release that can be published: R starts with 1 of 40 lines of base, its examples run 20 and its tests 30. `...`
#' replaces the text of a run.
sound <- function(envir = parent.frame(), ...) {
  lines <- function(run) c("@@OBJ src/main", report("arithmetic.c", stats::setNames(as.integer(1:40 <= run), 1:40)))
  runs <- utils::modifyList(list(start = lines(1), examples = lines(20), tests = lines(30)), list(...))
  measured(runs, files = "src/main/arithmetic.c", envir = envir)
}

#' The two files of a sound release, earliest-r-raw-<release>.tar.gz of its compiled code and earliest-r-code-<release>.tar.gz
#' of its R code, in the folder `to`. Its R says that it is `version`, and `facts` are noted besides.
earliest_r_parts <- function(release, to, version = if (grepl("^[0-9]+[.][0-9]+$", release)) paste0(release, ".0") else release, facts = character(),
                             code_facts = facts, code = list()) {
  dir <- sound()
  if (earliest_r_number(release) >= "2.0.0") file.copy(file.path(dir, "gcov-tests.txt.gz"), file.path(dir, "gcov-recommended.txt.gz"))
  noted <- sub("version\t1.3.1", paste0("version\t", version), readLines(file.path(dir, "facts.tsv")))
  writeLines(c(noted, facts), file.path(dir, "facts.tsv"))
  do.call(r_code_kept, c(list(dir, facts = c(noted, code_facts)), code))
  pack <- function(part, from, files) {
    withr::with_dir(from, utils::tar(file.path(to, sprintf("earliest-r-%s-%s.tar.gz", part, release)), files, compression = "gzip", tar = "internal"))
  }
  to <- normalizePath(to)
  pack("code", file.path(dir, "r-code"), list.files(file.path(dir, "r-code")))
  pack("raw", dir, setdiff(list.files(dir), "r-code"))
}

#' The file of a sound release that the internal release has, with both.
earliest_r_raw <- function(release, ..., envir = parent.frame()) {
  parts <- withr::local_tempdir()
  earliest_r_parts(release, parts, ...)
  path <- withr::local_tempfile(fileext = ".tar.gz", .local_envir = envir)
  earliest_r_join(file.path(parts, sprintf("earliest-r-raw-%s.tar.gz", release)), file.path(parts, sprintf("earliest-r-code-%s.tar.gz", release)), path)
  path
}

#' A database with a row of base for each of `releases`, like a run's earliest-r.db, after `change` to its rows. They were
#' measured by `run` in `image`. With `code` they have what was counted of their R code too, as every run's have since it is
#' measured.
earliest_r_run_db <- function(releases, change = identity, envir = parent.frame(), run = "7", image = "abc", code = TRUE) {
  path <- withr::local_tempfile(fileext = ".db", .local_envir = envir)
  x <- earliest_r_rows(sound(), "1.3.1")
  each <- function(d) do.call(rbind, lapply(releases, function(r) {
    d$version <- r
    if (!is.null(d$r_version)) d$r_version <- r
    d
  }))
  con <- open_db(path)
  on.exit(DBI::dbDisconnect(con))
  rows <- change(each(x$summary))
  if (!code) rows[c("line_pct", "expr_pct", "lines_total", "lines_covered", "lines_missed", "expr_total", "expr_covered", "expr_missed", "coverage_tests_pct",
                    "coverage_examples_pct", "lines_examples_covered", "lines_either_covered")] <- NA
  of_rows <- function(d) do.call(rbind, lapply(seq_len(nrow(rows)), function(i) transform(d, package = rows$package[i], version = rows$version[i])))
  upsert_coverage(con, rows, if (code) of_rows(x$file), if (code) of_rows(x$func))
  # As the first run that was published has it: without the column for what fails only with counters.
  measured <- data.frame(version = releases, run = run, image_sha256 = image, failed_tests = "")
  if (code) measured$failed_with_counters <- ""
  DBI::dbWriteTable(con, "earliest_r_measured", measured)
  if (code) DBI::dbWriteTable(con, "earliest_r_code", data.frame(rows[c("version", "package", "lines_total")], examples_covered = rows$lines_examples_covered,
                                                                 tests_covered = rows$lines_covered, either_covered = rows$lines_either_covered))
  path
}

earliest_r_versions <- function(path) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbGetQuery(con, "SELECT DISTINCT version FROM coverage_summary ORDER BY version")$version
}
