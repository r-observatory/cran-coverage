# scripts/compiled_by_examples.R and its workflow: the four columns of R's compiled code for releases that were
# measured before base_r_rows() filled them, from what their runs kept.

#' A run of R `version` as its raw file on the internal release has it, in a new folder, and its shard as it was
#' made before those columns. `compiled` holds the counts as fake_base_r() takes them, and `change` the rows.
kept_run <- function(version = "4.5.3", compiled = list("src/main/eval.c" = list(examples = c(1, 1, 0, 0), tests = c(0, 1, 1, 0)),
                                                        "src/library/stats/src/a.c" = list(examples = c(0, 1), tests = c(1, 1)),
                                                        "src/main/gram.y" = list(examples = 1, tests = 0),
                                                        "src/modules/lapack/Lapack.c" = list(examples = 1, tests = 1)),
                     change = identity, envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  run <- fake_base_r(file.path(root, "src"), r = list("src/library/stats/R/f.R" = "f <- function(x) x + 1\n"),
                     tests = "f(1)", examples = "1", compiled = compiled)
  rows <- base_r_rows(run$examples, run$tests,
                      info = list(packages = setdiff(BASE_R_PACKAGES, "datasets"), excluded = list(), no_srcref = character()),
                      failures = list(examples = character(), tests = character(), general = character()),
                      meta = list(r_version = version, run_seconds = 1))
  raw <- file.path(root, "raw")
  dir.create(raw)
  saveRDS(run$examples, file.path(raw, "coverage-examples.rds"))
  saveRDS(run$tests, file.path(raw, "coverage-tests.rds"))
  db <- file.path(root, "shard.db")
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  on.exit(DBI::dbDisconnect(con))
  before <- rows$summary[setdiff(names(rows$summary), names(R_COMPILED_COLUMNS))]
  DBI::dbWriteTable(con, "coverage_summary", .coerce_logicals(change(before)))
  for (child in c("file", "func")) {
    DBI::dbWriteTable(con, c(file = "coverage_file", func = "coverage_function")[[child]], rows[[child]])
  }
  list(raw = raw, db = db, rows = rows$summary)
}
.filled <- names(R_COMPILED_COLUMNS)[1:4]
.table <- function(db, name = "coverage_summary") from_db(db, sprintf("SELECT * FROM %s", name))

test_that("what a run kept gives the figures that base_r_rows() gives, for a shard made before them", {
  kept <- kept_run()
  got <- compiled_from_kept(kept$raw, kept$db)
  expect_identical(got$version, rep("4.5.3", 14L))
  columns <- c("package", "compiled_lines_total", "compiled_lines_covered", "compiled_line_pct", .filled)
  expect_equal(got[columns], kept$rows[columns], ignore_attr = TRUE)
  base <- got[got$package == "base", ]
  # The parser's grammar is compiled code, whatever its name ends in, and Lapack is no package's.
  expect_equal(unlist(base[c("compiled_lines_total", "compiled_lines_covered", "compiled_examples_covered", "compiled_either_covered")],
                      use.names = FALSE), c(5, 2, 3, 4))
})

test_that("R code is not looked at: R's sources are not there, nor is the file of a joined package matched", {
  root <- withr::local_tempdir()
  joined <- fake_joined_package(root, joined_sources, "b()")
  kept <- kept_run()
  tests <- readRDS(file.path(kept$raw, "coverage-tests.rds"))
  attrs <- attributes(tests)
  both <- c(unclass(tests), unclass(joined))
  attributes(both) <- utils::modifyList(attrs, list(names = names(both)))
  saveRDS(both, file.path(kept$raw, "coverage-tests.rds"))
  expect_error(base_r_split(both, file.path(root, "none")), "R's sources")
  expect_equal(compiled_from_kept(kept$raw, kept$db)[.filled], kept$rows[.filled], ignore_attr = TRUE)
})

test_that("a release whose lines don't come out exactly as its shard has them is refused, and the packages are named", {
  other <- function(column, by) function(d) {
    d[[column]][d$package == "stats"] <- d[[column]][d$package == "stats"] + by
    d
  }
  refused <- function(kept, fault) {
    before <- tools::md5sum(kept$db)
    expect_error(compiled_from_kept(kept$raw, kept$db), paste0("^R 4.5.3: .* than its shard has for ", fault, "$"))
    expect_identical(tools::md5sum(kept$db), before)
  }
  refused(kept_run(change = other("compiled_lines_total", 1L)), "stats: 2 of 2 lines run, not 2 of 3")
  refused(kept_run(change = other("compiled_lines_covered", -1L)), "stats: 2 of 2 lines run, not 1 of 2")
  # No count at all is not the same as 0.
  refused(kept_run(change = function(d) { d$compiled_lines_total[d$package == "stats4"] <- NA; d }), "stats4: 0 of 0 lines run, not 0 of NA")
})

test_that("a package that covr did not instrument has no figures in the shard, and gets none", {
  kept <- kept_run(change = function(d) {
    d[d$package == "stats", c("compiled_lines_total", "compiled_lines_covered", "compiled_line_pct")] <- NA
    d$covr_status[d$package == "stats"] <- "covr_error"
    d
  })
  got <- compiled_from_kept(kept$raw, kept$db)
  expect_true(all(is.na(got[got$package == "stats", .filled])))
  expect_false(anyNA(got[got$package == "base", .filled]))
})

test_that("the figures are written into the shard, and nothing else in it changes", {
  kept <- kept_run()
  before <- lapply(c("coverage_summary", "coverage_file", "coverage_function"), .table, db = kept$db)
  figures <- compiled_from_kept(kept$raw, kept$db)
  expect_false(any(.filled %in% names(.table(kept$db))))          # reading writes nothing
  fill_shard(figures, kept$db)
  after <- lapply(c("coverage_summary", "coverage_file", "coverage_function"), .table, db = kept$db)
  expect_identical(after[[1]][names(before[[1]])], before[[1]])
  expect_identical(after[2:3], before[2:3])
  expect_equal(after[[1]][.filled], kept$rows[.filled], ignore_attr = TRUE)
  expect_true(all(is.na(after[[1]][c("example_pages", "example_pages_ok")])))
  expect_identical(base_r_shard_version(kept$db), "4.5.3")
  # Once more changes nothing.
  fill_shard(figures, kept$db)
  expect_identical(.table(kept$db), after[[1]])
})

test_that("a shard that is no longer the one the figures were worked out for is left as it was", {
  figures <- with(kept_run(), compiled_from_kept(raw, db))
  measured_again <- kept_run(change = function(d) transform(d, compiled_lines_covered = compiled_lines_covered + (package == "base")))
  for (db in c(measured_again$db, kept_run("4.5.2")$db)) {
    before <- tools::md5sum(db)
    expect_error(fill_shard(figures, db), "than its shard has for base: 2 of 5 lines run, not 3 of 5$|is of R 4.5.2, and the figures are of R 4.5.3$")
    expect_identical(tools::md5sum(db), before)
  }
})

test_that("the table has all packages together, then each package with compiled code, oldest release first", {
  figures <- lapply(c("4.10.0", "4.5.3"), function(v) with(kept_run(v), compiled_from_kept(raw, db)))
  md <- compiled_tables(do.call(rbind, figures))
  rows <- grep("^[|] [0-9]", md, value = TRUE)
  expect_identical(rows, c(
    "| 4.5.3 | 7 | 57.1% | 57.1% | 85.7% |", "| 4.10.0 | 7 | 57.1% | 57.1% | 85.7% |",
    "| 4.5.3 | base | 5 | 60.0% | 40.0% | 80.0% |", "| 4.5.3 | stats | 2 | 50.0% | 100.0% | 100.0% |",
    "| 4.10.0 | base | 5 | 60.0% | 40.0% | 80.0% |", "| 4.10.0 | stats | 2 | 50.0% | 100.0% | 100.0% |"))
})

.fill_workflow <- function() yaml::read_yaml(test_path("..", "..", ".github", "workflows", "compiled-by-examples.yml"))

#' Runs the step `name` of the workflow's `job` as GitHub runs it, with a stand-in for gh whose release is a folder
#' that holds `release`, files by the name of their asset. `files` are put in the step's folder first. An upload
#' whose files match `break_upload` fails. Gives the step's exit status and output, the release's folder after it, what
#' was uploaded, what the step wrote to GITHUB_OUTPUT, and its folder.
fill_step <- function(job, name, release, env = character(), files = list(), break_upload = "", envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  for (d in c("bin", "release", "figures")) dir.create(file.path(root, d))
  file.symlink(normalizePath(test_path("..", "..", "scripts")), file.path(root, "scripts"))
  for (f in names(release)) file.copy(release[[f]], file.path(root, "release", f))
  for (f in names(files)) file.copy(files[[f]], file.path(root, f))
  stub <- function(command, ...) {
    writeLines(c("#!/bin/bash", ...), file.path(root, "bin", command))
    Sys.chmod(file.path(root, "bin", command), "755")
  }
  stub("sleep", "exit 0")
  stub("Rscript", sprintf('exec "%s" "$@"', file.path(R.home("bin"), "Rscript")))
  stub("gh", 'command="$1 $2 $3"', "shift 3", 'case "$command" in',
       '  "release view internal")',
       '    listing=$(cd "$ROOT/release" && for f in *; do jq -n --arg n "$f" --argjson s "$(wc -c < "$f")" \'{name: $n, size: $s}\'; done | jq -s "{assets: .}")',
       '    if [ "${3:-}" = -q ]; then jq -r "$4" <<<"$listing"; else echo "$listing"; fi ;;',
       '  "release download internal")',
       '    want=()', '    while [ $# -gt 0 ]; do case "$1" in --pattern) want+=("$2"); shift ;; --dir) dir=$2; shift ;; esac; shift; done',
       '    for f in "${want[@]}"; do cp "$ROOT/release/$f" "$dir/" || exit 1; done ;;',
       '  "release upload internal")',
       '    if [ -n "$BREAK_UPLOAD" ] && [[ "$1" =~ $BREAK_UPLOAD ]]; then exit 1; fi',
       '    basename "$1" >> "$ROOT/uploads.txt"; cp "$1" "$ROOT/release/" ;;',
       '  *) echo "gh $command: not expected" >&2; exit 1 ;;', "esac")
  steps <- .fill_workflow()$jobs[[job]]$steps
  run <- Filter(function(s) identical(s$name, name), steps)[[1]]$run
  writeLines(run, file.path(root, "step.sh"))
  log <- withr::with_envvar(
    c(ROOT = root, BREAK_UPLOAD = break_upload, INTERNAL_TAG = "internal", GITHUB_OUTPUT = file.path(root, "output.txt"), SHARD_INDEX = NA,
      PATH = paste(file.path(root, "bin"), Sys.getenv("PATH"), sep = ":"), env),
    withr::with_dir(root, suppressWarnings(system2(
      "bash", c("--noprofile", "--norc", "-e", "-o", "pipefail", "step.sh"), stdout = TRUE, stderr = TRUE))))
  read <- function(f) if (file.exists(file.path(root, f))) readLines(file.path(root, f)) else character()
  list(status = c(attr(log, "status"), 0L)[1], log = as.character(log), release = file.path(root, "release"),
       uploads = read("uploads.txt"), output = read("output.txt"), root = root)
}

#' The raw file and the shard of a kept run, by their names on the internal release.
kept_assets <- function(kept, version, envir = parent.frame()) {
  raw <- withr::local_tempfile(fileext = ".tar.gz", .local_envir = envir)
  withr::with_dir(kept$raw, utils::tar(raw, files = list.files("."), compression = "gzip", tar = "internal"))
  stats::setNames(list(raw, kept$db), sprintf(c("base-r-raw-%s.tar.gz", "cran-coverage-shard-base-r-%s.db"), version))
}

test_that("every release from 3.0.0 on whose raw file was kept is read, or those asked for", {
  raw <- sprintf("base-r-raw-%s.tar.gz", c("4.5.3", "3.0.0", "3.10.0", "3.2.5", "2.15.3"))
  asset <- withr::local_tempfile(lines = "x")
  release <- stats::setNames(rep(list(asset), 7), c(raw, "cran-coverage-shard-base-r-4.6.2.db", "base-r-summary-4.5.3.md"))
  asked <- function(releases) fill_step("releases", "The releases to read", release, c(ASKED = releases))
  expect_identical(asked("")$output, 'list=["3.0.0","3.2.5","3.10.0","4.5.3"]')
  expect_identical(asked("4.5.3 3.0.0")$output, 'list=["3.0.0","4.5.3"]')
  for (wrong in c("4.5.3 4.6.2", "2.15.3", "4.5", "4.5.*")) {
    got <- asked(wrong)
    expect_identical(got$status, 1L, info = wrong)
    expect_length(got$output, 0L)
  }
  expect_match(asked("4.5.3 4.6.2")$log, "the raw file of R 4.6.2 is not on internal", all = FALSE)
})

test_that("a release is read from its raw file, and one that doesn't fit its shard gives no figures", {
  kept <- kept_run()
  got <- fill_step("read", "The release's figures", kept_assets(kept, "4.5.3"), c(RELEASE = "4.5.3"))
  expect_identical(got$status, 0L, info = got$log)
  expect_equal(utils::read.csv(file.path(got$root, "out/4.5.3.csv")), compiled_from_kept(kept$raw, kept$db), ignore_attr = TRUE)
  expect_length(got$uploads, 0L)

  kept <- kept_run(change = function(d) transform(d, compiled_lines_covered = compiled_lines_covered + (package == "base")))
  got <- fill_step("read", "The release's figures", kept_assets(kept, "4.5.3"), c(RELEASE = "4.5.3"))
  expect_identical(got$status, 1L)
  expect_match(got$log, "than its shard has for base: 2 of 5 lines run, not 3 of 5", all = FALSE)
  expect_length(list.files(file.path(got$root, "out")), 0L)
})

test_that("the figures go into each release's own shard, and a release that can't be written back costs no other", {
  here <- environment()
  runs <- lapply(c("4.5.2" = "4.5.2", "4.5.3" = "4.5.3", "4.6.2" = "4.6.2"), kept_run, envir = here)
  figures <- lapply(runs[1:2], function(kept) {
    csv <- withr::local_tempfile(fileext = ".csv", .local_envir = here)
    utils::write.csv(compiled_from_kept(kept$raw, kept$db), csv, row.names = FALSE)
    csv
  })
  names(figures) <- sprintf("figures/%s.csv", names(figures))
  release <- do.call(c, unname(Map(kept_assets, runs, names(runs), MoreArgs = list(envir = here))))
  shard <- function(got, version) file.path(got$release, sprintf("cran-coverage-shard-base-r-%s.db", version))
  step <- "Write the figures into the shards on the internal release"

  got <- fill_step("publish", step, release, files = figures)
  expect_identical(got$status, 0L, info = got$log)
  expect_identical(got$uploads, basename(c(shard(got, "4.5.2"), shard(got, "4.5.3"))))
  expect_setequal(list.files(got$release), names(release))
  for (version in c("4.5.2", "4.5.3")) {
    rows <- .table(shard(got, version))
    expect_equal(rows[.filled], runs[[version]]$rows[.filled], ignore_attr = TRUE)
    expect_identical(unique(rows$version), version)
  }
  expect_identical(tools::md5sum(shard(got, "4.6.2"))[[1]], tools::md5sum(runs[["4.6.2"]]$db)[[1]])

  # 4.5.2 was measured again after its figures were worked out.
  again <- kept_run("4.5.2", change = function(d) transform(d, compiled_lines_total = compiled_lines_total + (package == "stats")))
  release[["cran-coverage-shard-base-r-4.5.2.db"]] <- again$db
  got <- fill_step("publish", step, release, files = figures)
  expect_identical(got$status, 1L)
  expect_identical(got$uploads, basename(shard(got, "4.5.3")))
  expect_match(got$log, "::error::not written back: 4.5.2$", all = FALSE)
  expect_identical(tools::md5sum(shard(got, "4.5.2"))[[1]], tools::md5sum(again$db)[[1]])

  got <- fill_step("publish", step, release[-4], files = figures, break_upload = "4.5.3")
  expect_identical(got$status, 1L)
  expect_match(got$log, "::error::not written back: 4.5.2 4.5.3$", all = FALSE)
  expect_length(got$uploads, 0L)
})

test_that("only a run asked to publish can write to a release, at most ten releases are read at once, and one costs no other", {
  workflow <- .fill_workflow()
  expect_identical(workflow$permissions, list(contents = "read"))
  rights <- lapply(workflow$jobs, `[[`, "permissions")
  expect_identical(Filter(Negate(is.null), rights), list(publish = list(contents = "write")))
  expect_match(workflow$jobs$publish[["if"]], "&& inputs.publish", fixed = TRUE)
  expect_identical(workflow$jobs$publish$concurrency$group, "cran-coverage-update")
  expect_identical(workflow$jobs$read$strategy[["max-parallel"]], 10L)
  expect_false(workflow$jobs$read$strategy[["fail-fast"]])
  writes <- vapply(workflow$jobs, function(j) any(grepl("publish_db|release upload", unlist(lapply(j$steps, `[[`, "run")))), NA)
  expect_identical(names(which(writes)), "publish")
})
