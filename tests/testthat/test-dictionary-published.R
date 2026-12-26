# data_dictionary in the cran-coverage.db that people download. update.yml's merge step is the only
# writer of that file: R's own packages reach it as shards too. So the step itself runs here, as
# GitHub runs it, with a stand-in for gh whose releases are folders.
.dictionary_csv <- normalizePath(test_path("..", "..", "dictionary.csv"), mustWork = FALSE)

#' Runs the merge step in a new folder. `shards` and `prior` are database files: what the collect legs
#' and base-r.yml left on the internal release, and the public database as it was. `dictionary` is the
#' dictionary.csv it finds, and `scripts` replaces scripts by lines of code. Gives the step's exit
#' status and output, and the public database after it.
publish_coverage <- function(shards, prior = NULL, dictionary = .dictionary_csv, scripts = list(),
                             env = parent.frame()) {
  root <- normalizePath(withr::local_tempdir(.local_envir = env))
  for (d in c("bin", "scripts", "release/current", "release/internal")) {
    dir.create(file.path(root, d), recursive = TRUE)
  }
  file.copy(list.files(test_path("..", "..", "scripts"), "[.]R$", full.names = TRUE), file.path(root, "scripts"))
  for (f in names(scripts)) writeLines(scripts[[f]], file.path(root, "scripts", f))
  if (file.exists(dictionary)) file.copy(dictionary, file.path(root, "dictionary.csv"))
  file.copy(shards, file.path(root, sprintf("release/internal/cran-coverage-shard-%d.db", seq_along(shards))))
  if (!is.null(prior)) file.copy(prior, file.path(root, "release/current/cran-coverage.db"))
  writeLines(c(
    "#!/usr/bin/env bash",
    "dir=release/$3",
    "case \"$2\" in",
    "  view) for f in \"$dir\"/*; do [ -e \"$f\" ] && jq -n --arg n \"$(basename \"$f\")\" '{name: $n}'; done |",
    "    jq -s '{assets: .}' | jq -r \"$7\" ;;",
    "  download) mkdir -p \"$7\"; cp \"$dir\"/$5 \"$7\"/ ;;",
    "  upload) cp \"$4\" \"$dir\"/ ;;",
    "esac"), file.path(root, "bin", "gh"))
  # The code of -e goes through a file, since the sh of macOS reads the backslashes in it.
  writeLines(c("#!/usr/bin/env bash",
               "code=$(mktemp code.XXXXXX); printf '%s\\n' \"$2\" > \"$code\"",
               sprintf("exec '%s' \"$code\"", file.path(R.home("bin"), "Rscript"))), file.path(root, "bin", "Rscript"))
  Sys.chmod(file.path(root, "bin", c("gh", "Rscript")), "755")
  steps <- yaml::read_yaml(test_path("..", "..", ".github", "workflows", "update.yml"))$jobs$merge$steps
  step <- Filter(function(s) identical(s$name, "Merge shard databases and publish the canonical database"), steps)
  stopifnot(length(step) == 1L)
  writeLines(step[[1]]$run, file.path(root, "step.sh"))
  log <- withr::with_envvar(
    c(PUBLIC_TAG = "current", INTERNAL_TAG = "internal",
      PATH = paste(file.path(root, "bin"), Sys.getenv("PATH"), sep = ":")),
    withr::with_dir(root, suppressWarnings(system2(
      "bash", c("--noprofile", "--norc", "-e", "-o", "pipefail", "step.sh"), stdout = TRUE, stderr = TRUE))))
  list(status = c(attr(log, "status"), 0L)[1], log = log, db = file.path(root, "release/current/cran-coverage.db"))
}

#' What `sql` gives in the database at `path`.
from_db <- function(path, sql) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbGetQuery(con, sql)
}

#' A dictionary.csv that describes one table, so that a fault in the real one fails no other test.
small_dictionary <- function(description, env = parent.frame()) {
  csv <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  writeLines(c('"table_name","column_name","description","unit","null_means","source"',
               sprintf('"coverage_summary","","%s","","",""', description)), csv)
  csv
}

#' The coverage database at `path` with a data_dictionary of one description in it.
with_description <- function(path, description) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  write_dictionary(con, read_dictionary(small_dictionary(description)))
  path
}

#' A shard of a CRAN package whose tests pass, written by run_shard(). covr's own processes don't run:
#' callr is given what they would send back.
cran_shard <- function(env = parent.frame()) {
  f <- withr::local_tempfile(fileext = ".R", lines = "add <- function(a, b) a + b")
  test <- withr::local_tempfile(fileext = ".R", lines = "add(1, 2)")
  cov <- covr::file_coverage(f, test)
  local_mocked_bindings(r = function(func, args, ...) {
    if (args$mode == "type_pct") return(50)
    list(status = "ok", summary = summarise_coverage(cov), file = .tag_pv(file_coverage(cov), "covfix", "1.0"),
         func = .tag_pv(function_coverage(cov), "covfix", "1.0"), raw = NULL, suggests_failed = "INLA")
  }, .package = "callr")
  out <- withr::local_tempdir(.local_envir = env)
  io <- list(package_list = function() data.frame(package = "covfix", latest_version = "1.0"),
             run = function(package, version, workdir) run_unit_dir(package, version, make_fixture_pkg()))
  suppressMessages(run_shard(io, out))
  file.path(out, DB_FILENAME)
}

#' A shard of R's own packages, written as base-r.yml writes it.
base_r_shard <- function(env = parent.frame()) {
  run <- fake_base_r(withr::local_tempdir(), r = list("src/library/stats/R/f.R" = "f <- function(x) x + 1"),
                     tests = "f(1)", examples = "f(1)", compiled = list("src/main/eval.c" = list(examples = 1, tests = 1)))
  rows <- base_r_rows(run$examples, run$tests,
                      info = list(packages = setdiff(BASE_R_PACKAGES, "datasets"), excluded = list(), no_srcref = "k"),
                      failures = list(examples = character(), tests = character(), general = character()),
                      meta = list(r_version = "4.6.2", run_seconds = 1))
  path <- withr::local_tempfile(fileext = ".db", .local_envir = env)
  con <- open_db(path)
  on.exit(DBI::dbDisconnect(con))
  upsert_coverage(con, rows$summary, rows$file, rows$func)
  path
}

test_that("every table and column of the published database is described", {
  skip_if(nzchar(Sys.getenv("SKIP_DICTIONARY_TEST")), "SKIP_DICTIONARY_TEST is set")
  rows <- read_dictionary(.dictionary_csv)
  got <- publish_coverage(c(cran_shard(), base_r_shard()))
  expect_identical(got$status, 0L)
  con <- DBI::dbConnect(RSQLite::SQLite(), got$db)
  on.exit(DBI::dbDisconnect(con))
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM coverage_summary")$n, 15L)
  expect_equal(dictionary_problems(con, rows), character(0))
  expect_equal(DBI::dbReadTable(con, "data_dictionary"), rows)
  expect_equal(summary_integrity_core(got$db, complete = TRUE)$tables$data_dictionary, nrow(rows))
})

test_that("the published descriptions are the repository's, not the last release's or a shard's", {
  got <- publish_coverage(shards = with_description(cov_db("a", "2.0", "4.1.0", files = "R/a.R"), "A shard's text."),
                          prior = with_description(cov_db("a", "1.0", "4.1.0"), "The last release's text."),
                          dictionary = small_dictionary("One row per package and version."))
  expect_identical(got$status, 0L)
  expect_identical(from_db(got$db, "SELECT description FROM data_dictionary")$description, "One row per package and version.")
  expect_identical(from_db(got$db, "SELECT version FROM coverage_summary ORDER BY version")$version, c("1.0", "2.0"))
  expect_identical(child_rows(got$db, "a", "2.0"), c(1L, 1L))
})

test_that("a dictionary that cannot be read costs no figures: a warning, and the last descriptions stay", {
  broken <- withr::local_tempfile(fileext = ".csv", lines = '"table_name","description"')
  prior <- with_description(cov_db("a", "1.0", "4.1.0"), "The last release's text.")
  for (csv in c(broken, file.path(withr::local_tempdir(), "none.csv"))) {
    got <- publish_coverage(cov_db("a", "2.0", "4.1.0", files = "R/a.R"), prior, csv)
    expect_identical(got$status, 0L)
    expect_length(grep("^::warning::data_dictionary not written: ", got$log), 1L)
    expect_identical(from_db(got$db, "SELECT version FROM coverage_summary ORDER BY version")$version, c("1.0", "2.0"))
    expect_identical(child_rows(got$db, "a", "2.0"), c(1L, 1L))
    expect_identical(from_db(got$db, "SELECT description FROM data_dictionary")$description, "The last release's text.")
  }
})

test_that("an R that ends while it writes the descriptions leaves the figures whole", {
  dies <- c("read_dictionary <- function(path) NULL",
            "write_dictionary <- function(con, rows) {",
            "  DBI::dbExecute(con, 'DELETE FROM coverage_summary')",
            "  quit(status = 9)",
            "}")
  got <- publish_coverage(cov_db("a", "2.0", "4.1.0", files = "R/a.R"), dictionary = small_dictionary("x"),
                          scripts = list("dictionary.R" = dies))
  expect_identical(got$status, 0L)
  expect_length(grep("^::warning::data_dictionary not written", got$log), 1L)
  expect_identical(from_db(got$db, "SELECT version FROM coverage_summary")$version, "2.0")
})

test_that("only the step under test puts a database on the public release", {
  folder <- test_path("..", "..", ".github", "workflows")
  lines <- unlist(lapply(list.files(folder, "[.]yml$"), function(f) {
    paste(f, trimws(readLines(file.path(folder, f))))
  }))
  up <- grep("gh release upload", lines, value = TRUE)
  expect_identical(grep("PUBLIC_TAG|current", up, value = TRUE), c(
    "update.yml if ! gh release upload \"$PUBLIC_TAG\" cran-coverage.db --clobber; then",
    "update.yml if [ -f manifest.json ]; then gh release upload \"$PUBLIC_TAG\" manifest.json --clobber || true; fi"))
  expect_true(all(grepl("PUBLIC_TAG|INTERNAL_TAG", up)))
})

test_that("a pull request fails on a missing description: the variable that skips that test is set nowhere", {
  folder <- test_path("..", "..", ".github", "workflows")
  set <- function(f) any(grepl("SKIP_DICTIONARY_TEST *:", readLines(file.path(folder, f))))
  expect_identical(Filter(set, list.files(folder, "[.]yml$")), character(0))
  steps <- yaml::read_yaml(file.path(folder, "test.yml"))$jobs$test$steps
  expect_true("Rscript tests/testthat.R" %in% unlist(lapply(steps, `[[`, "run")))
})
