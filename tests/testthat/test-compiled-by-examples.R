# scripts/compiled_by_examples.R and its workflow: the four columns of R's compiled code for releases that were
# measured before base_r_rows() filled them, and the two of R's R code, from what their runs kept.

#' A run of R `version` as its raw file on the internal release has it, in a new folder, and its shard as it was
#' made before those columns. `compiled` holds the counts as fake_base_r() takes them, `r`, `tests` and `examples` the R
#' code and what runs it, and `change` changes the rows. `src` is R's source.
kept_run <- function(version = "4.5.3", compiled = list("src/main/eval.c" = list(examples = c(1, 1, 0, 0), tests = c(0, 1, 1, 0)),
                                                        "src/library/stats/src/a.c" = list(examples = c(0, 1), tests = c(1, 1)),
                                                        "src/main/gram.y" = list(examples = 1, tests = 0),
                                                        "src/modules/lapack/Lapack.c" = list(examples = 1, tests = 1)),
                     change = identity, r = list("src/library/stats/R/f.R" = "f <- function(x) x + 1\n"), tests = "f(1)", examples = "1",
                     envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  run <- fake_base_r(file.path(root, "src"), r = r, tests = tests, examples = examples, compiled = compiled)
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
  before <- rows$summary[setdiff(names(rows$summary), names(R_OWN_COLUMNS))]
  DBI::dbWriteTable(con, "coverage_summary", .coerce_logicals(change(before)))
  for (child in c("file", "func")) {
    DBI::dbWriteTable(con, c(file = "coverage_file", func = "coverage_function")[[child]], rows[[child]])
  }
  list(raw = raw, db = db, rows = rows$summary, src = file.path(root, "src"))
}
.filled <- names(R_OWN_COLUMNS)[1:4]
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
  # Once more changes nothing, not even the file.
  filled <- tools::md5sum(kept$db)
  fill_shard(figures, kept$db)
  expect_identical(tools::md5sum(kept$db), filled)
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

#' A kept run whose examples and tests ran different lines of stats and tools, with the compiled code's columns filled, as
#' every shard on the internal release has them. Two files of stats have six lines of R code: the examples ran lines 2, 3, 4
#' and 1, and the tests 2, 3 and 6. tools has one line, which the tests ran.
kept_r_code <- function(version = "4.5.3", ..., envir = parent.frame()) {
  kept <- kept_run(version, ..., r = list(
    "src/library/stats/R/f.R" = c("f <- function(x) {", "  y <- x", "  if (y)", "    c(y)", "  else", "    -y", "}"),
    "src/library/stats/R/g.R" = "g <- function(x) c(x)", "src/library/stats/R/h.R" = "h <- function(x) x",
    "src/library/tools/R/t.R" = "t2 <- function(x) x"), tests = "f(0); t2(1)", examples = "f(1); g(1)", envir = envir)
  fill_shard(compiled_from_kept(kept$raw, kept$db), kept$db)
  kept
}
.r_columns <- c("lines_examples_covered", "lines_either_covered")

test_that("what a run kept gives how much of R's R code its examples ran, and how much either ran", {
  kept <- kept_r_code()
  got <- r_code_from_kept(kept$raw, kept$db, kept$src)
  expect_identical(got$package, BASE_R_PACKAGES)
  of <- function(p) unlist(got[got$package == p, c("lines_total", "lines_covered", .r_columns)], use.names = FALSE)
  expect_identical(of("stats"), c(6L, 3L, 4L, 5L))
  expect_identical(of("tools"), c(1L, 1L, 0L, 1L))
  # No R code is 0 lines, as lines_total is.
  expect_identical(of("datasets"), c(0L, 0L, 0L, 0L))
  # The rest is what the shard has, so that a row's other figures are of the same counts.
  others <- setdiff(names(got), c("version", .r_columns))
  expect_true(all(c("line_pct", "expr_covered", "compiled_either_pct", "coverage_examples_pct") %in% others))
  expect_equal(got[others], .table(kept$db)[others], ignore_attr = TRUE)
})

test_that("R code's figures are refused when one other figure of a row would not come out as it is", {
  one <- function(column, by) function(d) {
    d[[column]][d$package == "stats"] <- d[[column]][d$package == "stats"] + by
    d
  }
  refused <- function(change, fault) {
    kept <- kept_r_code(change = change)
    before <- tools::md5sum(kept$db)
    expect_error(r_code_from_kept(kept$raw, kept$db, kept$src), fault, fixed = TRUE)
    expect_identical(tools::md5sum(kept$db), before)
  }
  refused(one("lines_covered", 1L), "R 4.5.3: what its run kept gives other figures than its shard has: stats lines_covered 3, not 4")
  refused(one("lines_total", -1L), "stats lines_total 6, not 5")
  refused(one("coverage_examples_pct", 0.001), "stats coverage_examples_pct")
  refused(one("expr_covered", 1L), "stats expr_covered")
  # A package without covr's counters has none of these.
  kept <- kept_r_code(change = function(d) {
    d[d$package == "tools", c("line_pct", "expr_pct", "lines_total", "lines_covered", "lines_missed", "expr_total", "expr_covered", "expr_missed", "compiled_line_pct",
                              "compiled_lines_total", "compiled_lines_covered", "coverage_tests_pct", "coverage_examples_pct")] <- NA
    d$covr_status[d$package == "tools"] <- "covr_error"
    d
  })
  got <- r_code_from_kept(kept$raw, kept$db, kept$src)
  expect_true(all(is.na(got[got$package == "tools", .r_columns])))
  expect_false(anyNA(got[got$package != "tools", .r_columns]))
})

test_that("R code's figures are written into two columns, and nothing else in the shard changes", {
  kept <- kept_r_code()
  tables <- c("coverage_summary", "coverage_file", "coverage_function")
  before <- lapply(tables, .table, db = kept$db)
  expect_true(all(is.na(before[[1]][.r_columns])))
  figures <- r_code_from_kept(kept$raw, kept$db, kept$src)
  fill_shard(figures, kept$db)
  after <- lapply(tables, .table, db = kept$db)
  others <- setdiff(names(before[[1]]), .r_columns)
  expect_identical(names(after[[1]]), names(before[[1]]))
  expect_identical(after[[1]][others], before[[1]][others])
  expect_identical(after[2:3], before[2:3])
  expect_equal(after[[1]][.r_columns], figures[.r_columns], ignore_attr = TRUE)
  filled <- tools::md5sum(kept$db)
  fill_shard(figures, kept$db)
  expect_identical(tools::md5sum(kept$db), filled)
  # The other figures of the run are still accepted, and other ones of R code aren't.
  fill_shard(compiled_from_kept(kept$raw, kept$db), kept$db)
  expect_identical(tools::md5sum(kept$db), filled)
  other <- figures
  other$lines_examples_covered[other$package == "stats"] <- 5L
  expect_error(fill_shard(other, kept$db), "its shard already has other figures: stats lines_examples_covered 4, not 5$")
  # Measured again meanwhile.
  again <- kept_r_code(change = function(d) transform(d, lines_covered = lines_covered + (package == "tools")))
  expect_error(fill_shard(figures, again$db), "tools lines_covered 1, not 2", fixed = TRUE)
})

test_that("a shard of which writing would change another column is left as it was", {
  kept <- kept_r_code()
  figures <- r_code_from_kept(kept$raw, kept$db, kept$src)
  con <- DBI::dbConnect(RSQLite::SQLite(), kept$db)
  DBI::dbExecute(con, "CREATE TRIGGER also AFTER UPDATE OF lines_either_covered ON coverage_summary BEGIN UPDATE coverage_summary SET attempts = 2 WHERE package = 'stats'; END")
  DBI::dbDisconnect(con)
  before <- .table(kept$db)
  expect_error(fill_shard(figures, kept$db), "R 4.5.3: writing its figures would change attempts", fixed = TRUE)
  expect_identical(.table(kept$db), before)
})

test_that("the table of R code has the same shape", {
  kept <- kept_r_code()
  md <- compiled_tables(r_code_from_kept(kept$raw, kept$db, kept$src))
  expect_identical(md[1], "# R code that R's examples and R's tests ran")
  expect_identical(grep("^[|] [0-9]", md, value = TRUE), c(
    "| 4.5.3 | 7 | 57.1% | 57.1% | 85.7% |", "| 4.5.3 | stats | 6 | 66.7% | 50.0% | 83.3% |", "| 4.5.3 | tools | 1 | 0.0% | 100.0% | 100.0% |"))
})

.fill_workflow <- function() yaml::read_yaml(test_path("..", "..", ".github", "workflows", "compiled-by-examples.yml"))

#' Runs the step `name` of the workflow's `job` as GitHub runs it, with a stand-in for gh whose release is a folder
#' that holds `release`, files by the name of their asset. `files` are put in the step's folder first. As gh does, it
#' deletes the old asset before it uploads the new one, and then an upload whose file matches `break_upload` fails.
#' The count of a shard's rows that is the `break_count`th fails too. With `after`, what this gave for an earlier step,
#' the step runs where that one did. An upload whose file matches `hold_upload` waits, with the old asset deleted, until
#' the step's folder has a file `go`. With `background` the step is only started. Gives the step's exit status and output, the release's folder after it, what was
#' uploaded and what was tried, what the step wrote to GITHUB_OUTPUT and to the summary, its folder, and its process.
fill_step <- function(job, name, release = list(), given = character(), files = list(), break_upload = "", break_count = 0L, after = NULL,
                      hold_upload = "", background = FALSE, envir = parent.frame()) {
  root <- if (is.null(after)) withr::local_tempdir(.local_envir = envir) else after$root
  stub <- function(command, ...) {
    writeLines(c("#!/bin/bash", ...), file.path(root, "bin", command))
    Sys.chmod(file.path(root, "bin", command), "755")
  }
  if (is.null(after)) {
    for (d in c("bin", "release", "figures")) dir.create(file.path(root, d))
    file.symlink(normalizePath(test_path("..", "..", "scripts")), file.path(root, "scripts"))
    for (f in names(release)) file.copy(release[[f]], file.path(root, "release", f))
    for (f in names(files)) file.copy(files[[f]], file.path(root, f))
  }
  stub("sleep", "exit 0")
  # CRAN has R's source, if there is a folder for it.
  stub("curl", 'while [ $# -gt 1 ]; do if [ "$1" = -o ]; then to=$2; fi; shift; done', 'echo "$1" >> "$ROOT/asked.txt"',
       'r=$(basename "$1" .tar.gz); tar -czf "$to" -C "$ROOT/cran" "$r"')
  stub("Rscript", 'if [[ "$*" == *summary_row_count* ]]; then', '  echo x >> "$ROOT/counts.txt"',
       '  if [ "$(grep -c x "$ROOT/counts.txt")" -eq "$BREAK_COUNT" ]; then exit 1; fi', "fi",
       sprintf('exec "%s" "$@"', file.path(R.home("bin"), "Rscript")))
  stub("gh", 'command="$1 $2 $3"', "shift 3", 'case "$command" in',
       '  "release view internal")',
       '    listing=$(cd "$ROOT/release" && for f in *; do jq -n --arg n "$f" --argjson s "$(wc -c < "$f")" \'{name: $n, size: $s}\'; done | jq -s "{assets: .}")',
       '    if [ "${3:-}" = -q ]; then jq -r "$4" <<<"$listing"; else echo "$listing"; fi ;;',
       '  "release download internal")',
       '    want=()', '    while [ $# -gt 0 ]; do case "$1" in --pattern) want+=("$2"); shift ;; --dir) dir=$2; shift ;; esac; shift; done',
       '    for f in "${want[@]}"; do cp "$ROOT/release/$f" "$dir/" || exit 1; done ;;',
       '  "release upload internal")',
       '    f=$(basename "$1"); echo "$f" >> "$ROOT/tried.txt"; rm -f "$ROOT/release/$f"',
       '    if [ -n "$BREAK_UPLOAD" ] && [[ "$f" =~ $BREAK_UPLOAD ]]; then exit 1; fi',
       '    if [ -n "$HOLD_UPLOAD" ] && [[ "$f" =~ $HOLD_UPLOAD ]]; then',
       '      echo $$ > "$ROOT/gh.pid"; for n in {1..600}; do if [ -e "$ROOT/go" ]; then break; fi; /bin/sleep 0.1; done', "    fi",
       '    echo "$f" >> "$ROOT/uploads.txt"; cp "$1" "$ROOT/release/" ;;',
       '  *) echo "gh $command: not expected" >&2; exit 1 ;;', "esac")
  writeLines(.fill_named(job, name)$run, file.path(root, "step.sh"))
  env <- c(ROOT = root, BREAK_UPLOAD = break_upload, HOLD_UPLOAD = hold_upload, BREAK_COUNT = break_count, INTERNAL_TAG = "internal", SHARD_INDEX = NA,
           GITHUB_OUTPUT = file.path(root, "output.txt"), GITHUB_STEP_SUMMARY = file.path(root, "summary.md"),
           CODE = "compiled code", GITHUB_RUN_ID = "77", GITHUB_RUN_ATTEMPT = "2", PATH = paste(file.path(root, "bin"), Sys.getenv("PATH"), sep = ":"))
  env <- c(env[!names(env) %in% names(given)], given)
  args <- c("--noprofile", "--norc", "-e", "-o", "pipefail", "step.sh")
  process <- log <- NULL
  if (background) {
    withr::with_envvar(env, process <- callr::process$new("bash", args, wd = root, stdout = NULL, stderr = NULL, cleanup_tree = TRUE))
  } else {
    log <- withr::with_envvar(env, withr::with_dir(root, suppressWarnings(system2("bash", args, stdout = TRUE, stderr = TRUE))))
  }
  read <- function(f) if (file.exists(file.path(root, f))) readLines(file.path(root, f)) else character()
  list(status = c(attr(log, "status"), 0L)[1], log = as.character(log), release = file.path(root, "release"), uploads = read("uploads.txt"),
       tried = read("tried.txt"), output = read("output.txt"), summary = read("summary.md"), root = root, process = process)
}
.fill_named <- function(job, name) Filter(function(s) identical(s$name, name), .fill_workflow()$jobs[[job]]$steps)[[1]]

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

test_that("asked for R code, a release is read with its source from CRAN, and another release's source is no good", {
  kept <- kept_r_code()
  read <- function(release = kept_assets(kept, "4.5.3"), as = "R-4.5.3") {
    root <- withr::local_tempdir(.local_envir = parent.frame())
    for (d in c("bin", "release", "figures", "cran")) dir.create(file.path(root, d))
    file.symlink(normalizePath(test_path("..", "..", "scripts")), file.path(root, "scripts"))
    for (f in names(release)) file.copy(release[[f]], file.path(root, "release", f))
    dir.create(file.path(root, "cran", as))
    file.copy(file.path(kept$src, "src"), file.path(root, "cran", as), recursive = TRUE)
    fill_step("read", "The release's figures", given = c(RELEASE = "4.5.3", CODE = "R code"), after = list(root = root))
  }
  got <- read()
  expect_identical(got$status, 0L, info = got$log)
  expect_identical(readLines(file.path(got$root, "asked.txt")), "https://cloud.r-project.org/src/base/R-4/R-4.5.3.tar.gz")
  expect_equal(utils::read.csv(file.path(got$root, "out/4.5.3.csv")), r_code_from_kept(kept$raw, kept$db, kept$src), ignore_attr = TRUE)
  got <- read(as = "R-4.5.2")
  expect_false(got$status == 0L)
  expect_length(list.files(file.path(got$root, "out")), 0L)
  # Nothing is asked of CRAN for compiled code.
  got <- fill_step("read", "The release's figures", kept_assets(kept, "4.5.3"), c(RELEASE = "4.5.3", CODE = "compiled code"))
  expect_identical(got$status, 0L, info = got$log)
  expect_false(file.exists(file.path(got$root, "asked.txt")))
  # Which of the two is asked for reaches the steps.
  workflow <- .fill_workflow()
  expect_identical(workflow[["TRUE"]]$workflow_dispatch$inputs$code[c("type", "default", "options")],
                   list(type = "choice", default = "compiled code", options = c("compiled code", "R code")))
  expect_identical(.fill_named("read", "The release's figures")$env$CODE, "${{ inputs.code }}")
  expect_identical(.fill_named("publish", "Say what was not written, and what is missing")$env$CODE, "${{ inputs.code }}")
})

.write_step <- "Write the figures into the shards on the internal release"
.end_step <- "End what still writes"
.say_step <- "Say what was not written, and what is missing"
.shard_of <- function(version) sprintf("cran-coverage-shard-base-r-%s.db", version)

#' What the publish job finds: a kept run of each of `versions`, their files on the release, and the figures of `of`.
publish_job <- function(versions, of = versions, envir = parent.frame()) {
  runs <- lapply(stats::setNames(versions, versions), kept_run, envir = envir)
  figures <- lapply(runs[of], function(kept) {
    csv <- withr::local_tempfile(fileext = ".csv", .local_envir = envir)
    utils::write.csv(compiled_from_kept(kept$raw, kept$db), csv, row.names = FALSE)
    csv
  })
  list(runs = runs, figures = stats::setNames(figures, sprintf("figures/%s.csv", of)),
       release = do.call(c, unname(Map(kept_assets, runs, versions, MoreArgs = list(envir = envir)))))
}
.md5 <- function(file) tools::md5sum(file)[[1]]

test_that("the figures go into each release's own shard, and a release that can't be written back costs no other", {
  job <- publish_job(c("4.5.2", "4.5.3", "4.6.2"), of = c("4.5.2", "4.5.3"))
  shard <- function(got, version) file.path(got$release, .shard_of(version))

  got <- fill_step("publish", .write_step, job$release, files = job$figures)
  expect_identical(got$status, 0L, info = got$log)
  expect_identical(got$uploads, .shard_of(c("4.5.2", "4.5.3")))
  expect_setequal(list.files(got$release), names(job$release))
  for (version in c("4.5.2", "4.5.3")) {
    rows <- .table(shard(got, version))
    expect_equal(rows[.filled], job$runs[[version]]$rows[.filled], ignore_attr = TRUE)
    expect_identical(unique(rows$version), version)
  }
  expect_identical(.md5(shard(got, "4.6.2")), .md5(job$runs[["4.6.2"]]$db))

  # 4.5.2 was measured again after its figures were worked out.
  again <- kept_run("4.5.2", change = function(d) transform(d, compiled_lines_total = compiled_lines_total + (package == "stats")))
  release <- utils::modifyList(job$release, stats::setNames(list(again$db), .shard_of("4.5.2")))
  got <- fill_step("publish", .write_step, release, files = job$figures)
  expect_identical(got$status, 1L)
  expect_identical(got$uploads, .shard_of("4.5.3"))
  expect_identical(.md5(shard(got, "4.5.2")), .md5(again$db))
  said <- fill_step("publish", .say_step, after = got)
  expect_match(said$log, "::error::not written back: R 4.5.2$", all = FALSE)
  expect_false(any(grepl("missing", said$log)))
  expect_match(said$summary, '-f releases="4.5.2"$', all = FALSE)

})

test_that("a shard that has its figures already is not sent again, as each upload deletes it first", {
  job <- publish_job(c("4.5.2", "4.5.3"))
  fill_shard(compiled_from_kept(job$runs[["4.5.2"]]$raw, job$runs[["4.5.2"]]$db), job$runs[["4.5.2"]]$db)
  before <- .md5(job$runs[["4.5.2"]]$db)
  got <- fill_step("publish", .write_step, job$release, files = job$figures)
  expect_identical(got$status, 0L, info = got$log)
  expect_identical(got$tried, .shard_of("4.5.3"))
  expect_identical(.md5(file.path(got$release, .shard_of("4.5.2"))), before)
  expect_match(got$log, paste(.shard_of("4.5.2"), "has the figures of R 4.5.2 already"), all = FALSE)
  # It counts as written when another one fails.
  failed <- fill_step("publish", .write_step, job$release, files = job$figures, break_upload = "4[.]5[.]3")
  expect_false(any(grepl("4.5.2", fill_step("publish", .say_step, after = failed)$log)))
  # What is to be typed to try again says which code it was.
  for (code in c("compiled code", "R code")) {
    said <- fill_step("publish", .say_step, job$release, c(CODE = code), job$figures)$summary
    expect_true(sprintf("    gh workflow run compiled-by-examples.yml -f publish=true -f code=\"%s\" -f releases=\"4.5.2 4.5.3\"", code) %in% said)
  }
  # A shard with some of its figures is filled and sent.
  partly <- compiled_from_kept(job$runs[["4.5.3"]]$raw, job$runs[["4.5.3"]]$db)
  partly[partly$package == "stats", .filled] <- NA
  fill_shard(partly, job$runs[["4.5.3"]]$db)
  expect_identical(fill_step("publish", .write_step, job$release, files = job$figures)$uploads, .shard_of("4.5.3"))
})

test_that("figures of R code go into the shards by the same step", {
  kept <- kept_r_code()
  csv <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(r_code_from_kept(kept$raw, kept$db, kept$src), csv, row.names = FALSE)
  got <- fill_step("publish", .write_step, kept_assets(kept, "4.5.3"), files = list("figures/4.5.3.csv" = csv))
  expect_identical(got$status, 0L, info = got$log)
  expect_identical(got$uploads, .shard_of("4.5.3"))
  rows <- .table(file.path(got$release, .shard_of("4.5.3")))
  expect_identical(rows$lines_either_covered[rows$package %in% c("stats", "tools")], c(5L, 1L))
  before <- .table(kept$db)
  expect_identical(rows[setdiff(names(rows), .r_columns)], before[setdiff(names(before), .r_columns)])
})

test_that("the first upload that fails ends the job: that shard is kept and named, and no later one is touched", {
  job <- publish_job(c("4.5.2", "4.5.3", "4.6.2"))
  got <- fill_step("publish", .write_step, job$release, files = job$figures, break_upload = "4[.]5[.]3")
  expect_identical(got$status, 1L)
  expect_identical(got$uploads, .shard_of("4.5.2"))
  expect_identical(unique(got$tried), .shard_of(c("4.5.2", "4.5.3")))
  expect_false(file.exists(file.path(got$release, .shard_of("4.5.3"))))           # gh had deleted it
  expect_identical(.md5(file.path(got$release, .shard_of("4.6.2"))), .md5(job$runs[["4.6.2"]]$db))

  # What the artifact takes has the shard that is gone, with its figures.
  keep <- .fill_named("publish", "Keep the shards")
  kept <- Sys.glob(file.path(got$root, keep$with$path))
  expect_true(.shard_of("4.5.3") %in% basename(kept))
  expect_equal(.table(kept[basename(kept) == .shard_of("4.5.3")])[.filled], job$runs[["4.5.3"]]$rows[.filled], ignore_attr = TRUE)
  expect_identical(keep[["if"]], "failure() || cancelled()")
  expect_identical(keep$with[["retention-days"]], 90L)

  said <- fill_step("publish", .say_step, after = got)
  expect_match(said$log, paste0("^::error::", .shard_of("4.5.3"), " may be missing from internal"), all = FALSE)
  expect_match(said$log, "^::error::not written back: R 4.6.2$", all = FALSE)
  artifact <- sub("${{ github.run_attempt }}", "2", keep$with$name, fixed = TRUE)
  for (text in list(said$log, said$summary)) {
    expect_true(paste("    gh run download 77 -n", artifact, "-D unsent") %in% text)
    expect_true(paste0("    gh release upload internal unsent/", .shard_of("4.5.3"), " --clobber") %in% text)
    expect_match(text, '-f publish=true -f code="compiled code" -f releases="4.6.2"$', all = FALSE)
  }
  # The job can be run again alone, and then takes every artifact of this name for figures.
  takes <- Filter(function(s) grepl("download-artifact", s$uses %||% ""), .fill_workflow()$jobs$publish$steps)[[1]]$with$pattern
  expect_false(grepl(utils::glob2rx(takes), artifact))
})

test_that("a script that goes on after its step was cut off is ended with its gh before the shards are kept", {
  job <- publish_job(c("4.5.2", "4.5.3", "4.6.2"))
  running <- fill_step("publish", .write_step, job$release, files = job$figures, hold_upload = "4[.]5[.]3", background = TRUE)
  gh <- file.path(running$root, "gh.pid")
  for (i in 1:600) if (file.exists(gh) && file.size(gh) > 0) break else Sys.sleep(0.1)
  expect_identical(readLines(file.path(running$root, "out", "pid")), as.character(running$process$get_pid()))
  ended <- fill_step("publish", .end_step, after = running)
  expect_identical(ended$status, 0L, info = ended$log)
  # A process that has ended can stay listed as Z when nobody asks how it ended.
  state <- function(pid) suppressWarnings(system2("ps", c("-o", "stat=", "-p", pid), stdout = TRUE))
  expect_match(c("", state(readLines(gh))), "^(Z.*)?$")
  expect_false(running$process$is_alive())
  # Had they gone on, the upload would end now and the next shard be deleted.
  file.create(file.path(running$root, "go"))
  running$process$wait(20000)
  said <- fill_step("publish", .say_step, after = running)
  expect_identical(said$tried, .shard_of(c("4.5.2", "4.5.3")))
  expect_identical(said$uploads, .shard_of("4.5.2"))
  expect_identical(.md5(file.path(said$release, .shard_of("4.6.2"))), .md5(job$runs[["4.6.2"]]$db))
  expect_match(said$log, paste0("^::error::", .shard_of("4.5.3"), " may be missing"), all = FALSE)
  expect_match(said$log, "^::error::not written back: R 4.6.2$", all = FALSE)

  steps <- vapply(.fill_workflow()$jobs$publish$steps, function(s) s$name %||% "", "")
  expect_identical(steps[match(.write_step, steps) + 0:3], c(.write_step, .end_step, "Keep the shards", .say_step))
  expect_identical(.fill_named("publish", .end_step)[["if"]], "failure() || cancelled()")
})

test_that("there is nothing to end when the script ended by itself, or never began", {
  job <- publish_job("4.5.3")
  failed <- fill_step("publish", .write_step, job$release, files = job$figures, break_upload = "4[.]5[.]3")
  expect_identical(failed$status, 1L)
  expect_identical(fill_step("publish", .end_step, after = failed)$status, 0L)
  expect_identical(fill_step("publish", .end_step)$status, 0L)
})

test_that("a job that is cut off in an upload names that shard, and one that had not begun names none as missing", {
  job <- publish_job("4.5.3")
  got <- fill_step("publish", .say_step, job$release, files = job$figures)
  expect_match(got$log, "^::error::not written back: R 4.5.3$", all = FALSE)
  expect_false(any(grepl("missing", got$log)))
  writeLines(.shard_of("4.5.3"), file.path(got$root, "out", "uploading.txt"))
  expect_match(fill_step("publish", .say_step, after = got)$log, paste(.shard_of("4.5.3"), "may be missing"), all = FALSE)
  expect_identical(.fill_named("publish", .say_step)[["if"]], "failure() || cancelled()")
  # The step is cut off before the job is, so that the two after it have time.
  expect_lt(.fill_named("publish", .write_step)[["timeout-minutes"]], .fill_workflow()$jobs$publish[["timeout-minutes"]])
})

test_that("a shard that is not sent, as its rows could not be counted, is not reported as written", {
  job <- publish_job(c("4.5.2", "4.5.3"))
  # The first count is of the shard as it comes from the release, the second is publish_db's.
  got <- fill_step("publish", .write_step, job$release, files = job$figures, break_count = 2L)
  expect_match(got$log, "refusing to publish shard DB", all = FALSE)
  expect_identical(got$status, 1L)
  expect_identical(got$uploads, .shard_of("4.5.3"))
  expect_false(any(grepl("has the figures of R 4.5.2", got$log)))
  expect_identical(.md5(file.path(got$release, .shard_of("4.5.2"))), .md5(job$runs[["4.5.2"]]$db))
  said <- fill_step("publish", .say_step, after = got)
  expect_match(said$log, "^::error::not written back: R 4.5.2$", all = FALSE)
  expect_false(any(grepl("missing", said$log)))
})

test_that("a shard that can't be read is named and not filled", {
  job <- publish_job(c("4.5.2", "4.5.3"))
  job$release[[.shard_of("4.5.2")]] <- withr::local_tempfile(lines = "not a database")
  got <- fill_step("publish", .write_step, job$release, files = job$figures)
  expect_identical(got$status, 1L)
  expect_identical(got$uploads, .shard_of("4.5.3"))
  expect_identical(grep("4.5.2", got$log, value = TRUE), paste(.shard_of("4.5.2"), "on internal could not be read"))
  expect_false(any(grepl("^Error", got$log)))
  expect_match(fill_step("publish", .say_step, after = got)$log, "^::error::not written back: R 4.5.2$", all = FALSE)
})

test_that("a shard that is not on the release is not said to be as it was: it points to the copy an earlier attempt kept", {
  job <- publish_job(c("4.5.2", "4.5.3"))
  # As when the job is run again before the shard was put back.
  got <- fill_step("publish", .write_step, job$release[names(job$release) != .shard_of("4.5.2")], files = job$figures)
  expect_identical(got$status, 1L)
  expect_identical(got$uploads, .shard_of("4.5.3"))
  expect_identical(grep("4.5.2", got$log, value = TRUE), paste(.shard_of("4.5.2"), "is not on internal"))
  said <- fill_step("publish", .say_step, after = got)
  expect_match(said$log, paste0("^::error::", .shard_of("4.5.2"), " is not on internal"), all = FALSE)
  for (text in list(said$log, said$summary)) {
    expect_true("    gh run download 77 -p 'shards-unsent-attempt-*' -D unsent" %in% text)
    expect_true(paste0("    gh release upload internal unsent/*/", .shard_of("4.5.2"), " --clobber") %in% text)
    expect_false(any(grepl("as they were|releases=|may be missing", text)))
  }
})

test_that("a shard that already has other figures is left as it was, and they are named", {
  kept <- kept_run()
  figures <- compiled_from_kept(kept$raw, kept$db)
  other <- figures
  other[other$package == "stats", c("compiled_examples_covered", "compiled_examples_pct")] <- list(2L, 100)
  other[other$package == "base", .filled] <- NA
  fill_shard(other, kept$db)
  before <- .md5(kept$db)
  expect_error(fill_shard(figures, kept$db), paste0(
    "^R 4.5.3: its shard already has other figures: stats compiled_examples_covered 2, not 1; stats compiled_examples_pct 100, not 50$"))
  expect_identical(.md5(kept$db), before)
  # Nor are figures taken away.
  none <- figures
  none[none$package == "stats", .filled] <- NA
  done <- kept_run()
  fill_shard(figures, done$db)
  expect_error(fill_shard(none, done$db), "stats compiled_either_covered 2, not NA")

  job <- publish_job(c("4.5.2", "4.5.3"))
  job$release[[.shard_of("4.5.3")]] <- kept$db
  got <- fill_step("publish", .write_step, job$release, files = job$figures)
  expect_identical(got$status, 1L)
  expect_identical(got$uploads, .shard_of("4.5.2"))
  expect_match(got$log, "its shard already has other figures: stats", all = FALSE)
  expect_identical(.md5(file.path(got$release, .shard_of("4.5.3"))), before)
})

test_that("only a run asked to publish can write to a release, at most ten releases are read at once, and one costs no other", {
  workflow <- .fill_workflow()
  expect_identical(workflow$permissions, list(contents = "read"))
  rights <- lapply(workflow$jobs, `[[`, "permissions")
  expect_identical(Filter(Negate(is.null), rights), list(publish = list(contents = "write")))
  expect_match(workflow$jobs$publish[["if"]], "&& inputs.publish", fixed = TRUE)
  # YAML reads the key `on` as true. A run that nobody starts by hand has no inputs.
  expect_identical(names(workflow[["TRUE"]]), "workflow_dispatch")
  expect_identical(workflow[["TRUE"]]$workflow_dispatch$inputs$publish[c("type", "default")], list(type = "boolean", default = FALSE))
  # It neither runs beside update.yml, which merges the shards, nor ends a run of it.
  expect_identical(workflow$jobs$publish$concurrency, list(group = "cran-coverage-update", "cancel-in-progress" = FALSE))
  expect_identical(workflow$jobs$read$strategy[["max-parallel"]], 10L)
  expect_false(workflow$jobs$read$strategy[["fail-fast"]])
  writes <- vapply(workflow$jobs, function(j) any(grepl("publish_db|release upload", unlist(lapply(j$steps, `[[`, "run")))), NA)
  expect_identical(names(which(writes)), "publish")
})
