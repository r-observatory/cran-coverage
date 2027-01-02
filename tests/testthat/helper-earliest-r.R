# Small results of measuring an early release of R, as scripts/earliest_r.sh leaves them.

#' What one release's measuring leaves, in a new folder: gcov's text of each run, the facts, the steps and the names of
#' R's own source files. `runs` is a list of the text's lines, by run.
measured <- function(runs, facts = c("system\tgcov\tgcov (Debian 4.3.2-1.1) 4.3.2", "system\tlocale\tC", "system\tversion\t1.3.1", "system\timage\tabc",
                                     "examples\tbase\tok", "tests\tall\ttest-Specific test-Reg"),
                     files = c("src/main/arithmetic.c", "src/main/gram.y", "src/main/gram.c", "src/nmath/fround.c",
                               "src/library/mva/src/dblcen.c"), envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  for (r in names(runs)) {
    con <- gzfile(file.path(dir, sprintf("gcov-%s.txt.gz", r)), "w")
    writeLines(runs[[r]], con)
    close(con)
  }
  writeLines(facts, file.path(dir, "facts.tsv"))
  writeLines(files, file.path(dir, "files.txt"))
  writeLines(c("configure 10 0", "make 100 0", "examples 30 2"), file.path(dir, "steps.tsv"))
  dir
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

#' A sound release's file earliest-r-raw-<release>.tar.gz. Its R says that it is `version`, and `facts` are noted besides.
earliest_r_raw <- function(release, version = if (grepl("^[0-9]+[.][0-9]+$", release)) paste0(release, ".0") else release,
                           facts = character(), envir = parent.frame()) {
  more <- facts
  dir <- sound()
  if (earliest_r_number(release) >= "2.0.0") file.copy(file.path(dir, "gcov-tests.txt.gz"), file.path(dir, "gcov-recommended.txt.gz"))
  facts <- file.path(dir, "facts.tsv")
  writeLines(c(sub("version\t1.3.1", paste0("version\t", version), readLines(facts)), more), facts)
  path <- withr::local_tempfile(fileext = ".tar.gz", .local_envir = envir)
  withr::with_dir(dir, utils::tar(path, compression = "gzip", tar = "internal"))
  path
}

#' A database with a row of base for each of `releases`, like a run's earliest-r.db, after `change` to its rows. They were
#' measured by `run` in `image`.
earliest_r_run_db <- function(releases, change = identity, envir = parent.frame(), run = "7", image = "abc") {
  path <- withr::local_tempfile(fileext = ".db", .local_envir = envir)
  row <- earliest_r_rows(sound(), "1.3.1")$summary
  con <- open_db(path)
  on.exit(DBI::dbDisconnect(con))
  upsert_coverage(con, change(do.call(rbind, lapply(releases, function(r) transform(row, version = r, r_version = r)))), NULL, NULL)
  DBI::dbWriteTable(con, "earliest_r_measured", data.frame(version = releases, run = run, image_sha256 = image, failed_tests = ""))
  path
}

earliest_r_versions <- function(path) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbGetQuery(con, "SELECT DISTINCT version FROM coverage_summary ORDER BY version")$version
}
