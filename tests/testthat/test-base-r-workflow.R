# base-r.yml's measuring steps, run as GitHub runs them (`shell: bash` is bash -e -o pipefail) with
# stand-ins for make and R that fail. A failing check keeps the figures, so a step must live to
# record the exit code of the command it ran, and the shard step decides from the codes.

workflow_step <- function(name) {
  x <- readLines(test_path("..", "..", ".github", "workflows", "base-r.yml"))
  at <- which(trimws(x) == paste("- name:", name))
  stopifnot(length(at) == 1L)
  run <- at + which(trimws(x[-seq_len(at)]) == "run: |")[1]
  indent <- attr(regexpr("^ *", x[run]), "match.length") + 2L
  body <- x[-seq_len(run)]
  inside <- body == "" | startsWith(body, strrep(" ", indent))
  substring(body[seq_len(which(c(!inside, TRUE))[1] - 1L)], indent + 1L)
}

run_step <- function(name, code) {
  root <- withr::local_tempdir()
  for (d in c("bin", "src", "build/bin", "build/tests", "traces", "out")) dir.create(file.path(root, d), recursive = TRUE)
  stub <- function(path, ...) {
    writeLines(c("#!/bin/bash", ...), file.path(root, path))
    Sys.chmod(file.path(root, path), "755")
  }
  stub("bin/make", 'if [ "$1" = -s ]; then cat > /dev/null; echo Packages; exit 0; fi', 'echo "$*" >> "$ROOT/make.txt"',
       paste("exit", code))
  stub("bin/timeout", "shift", 'exec "$@"')
  stub("bin/xvfb-run", "shift", 'exec "$@"')
  stub("build/bin/Rscript", paste("exit", if (name == "R's examples") 0L else code))
  stub("src/configure", "exit 0")
  script <- file.path(root, "step.sh")
  writeLines(gsub("/opt/r/", paste0(root, "/"), workflow_step(name), fixed = TRUE), script)
  status <- withr::with_envvar(
    c(ROOT = root, SRC = file.path(root, "src"), BUILD = file.path(root, "build"), TRACES = file.path(root, "traces"),
      STEPS = file.path(root, "steps.tsv"), GITHUB_ENV = file.path(root, "env"),
      PATH = paste(file.path(root, "bin"), Sys.getenv("PATH"), sep = ":")),
    withr::with_dir(root, suppressWarnings(system2(
      "bash", c("--noprofile", "--norc", "-e", "-o", "pipefail", script), stdout = FALSE, stderr = FALSE))))
  read <- function(f) if (file.exists(file.path(root, f))) readLines(file.path(root, f)) else character()
  list(status = status, steps = read("steps.tsv"), env = read("env"), make = read("make.txt"),
       out_steps = read("out/steps.tsv"))
}

test_that("a failing check in R's tests is recorded, and the step goes on to the collection", {
  got <- run_step("R's tests", 2L)
  expect_identical(got$status, 0L)
  expect_identical(got$env, "TESTS_CODE=2")
  expect_match(got$steps, "^tests [0-9]+ 2$")
})

test_that("a failing check in R's examples is recorded, and their compiled coverage is still read", {
  got <- run_step("R's examples", 2L)
  expect_identical(got$status, 0L)
  expect_identical(got$env, "EXAMPLES_CODE=2")
  expect_match(got$steps[1], "^examples [0-9]+ 2$")
})

test_that("a build, an instrumentation or a collection that fails leaves its exit code for the summary", {
  for (s in list(c("Build R with gcov", "BUILD_CODE", "build"), c("Instrument the base packages", "INSTRUMENT_CODE", "instrument"),
                 c("Collect", "COLLECT_CODE", "collect"))) {
    got <- run_step(s[1], 3L)
    expect_identical(got$status, 3L, info = s[1])
    expect_identical(got$env, paste0(s[2], "=3"), info = s[1])
    expect_match(got$steps, paste0("^", s[3], " [0-9]+ 3$"), info = s[1])
  }
})

test_that("a package's tests go on after the first that fails, in every release of R", {
  # R CMD check stops at the first by default, and the files after it would count as code no test ran.
  # R's makefiles hold the command in R3 up to R 4.3, and in RCHK from 4.4 on.
  make <- run_step("R's tests", 0L)$make
  options <- "--no-examples --no-manual --no-stop-on-test-error"
  command <- paste("R_LIBS_USER=NULL $(top_builddir)/bin/R CMD check", options)
  expect_match(make, paste0(" R3=", command, " RCHK=", command), fixed = TRUE)
})

test_that("the steps' own limits leave the job time to report", {
  jobs <- yaml::read_yaml(test_path("..", "..", ".github", "workflows", "base-r.yml"))$jobs
  run <- unlist(lapply(jobs$measure$steps, `[[`, "run"))
  limits <- unlist(regmatches(run, gregexpr("(?<=timeout )[0-9]+(?=m )", run, perl = TRUE)))
  expect_identical(as.integer(limits), c(40L, 30L, 30L, 15L, 200L, 25L))   # build, instrument, examples and their C code, tests, collect
  expect_lte(sum(as.integer(limits)), 340)
  expect_identical(jobs$measure[["timeout-minutes"]], 360L)
})

#' The artifacts the measure job keeps, by name: each with the condition it is kept under, whether it
#' comes after the shard is made, and its files.
kept_artifacts <- function() {
  steps <- yaml::read_yaml(test_path("..", "..", ".github", "workflows", "base-r.yml"))$jobs$measure$steps
  name <- vapply(steps, function(s) c(s$name, "")[1], character(1))
  uploads <- which(vapply(steps, function(s) grepl("^actions/upload-artifact@", c(s$uses, "")[1]), logical(1)))
  kept <- lapply(uploads, function(i) list(condition = steps[[i]][["if"]], after_shard = i > which(name == "The base-R shard"),
                                           files = strsplit(trimws(steps[[i]]$with$path), "\\s+")[[1]]))
  stats::setNames(kept, vapply(steps[uploads], function(s) s$with$name, character(1)))
}

test_that("the artifact that is published is kept only when every step before it succeeded", {
  kept <- kept_artifacts()
  expect_null(kept[["base-r"]]$condition)                    # GitHub's default: success()
  expect_true(kept[["base-r"]]$after_shard)
  # All that the publish job puts on the release: the shard, and what its rows were made of.
  expect_setequal(kept[["base-r"]]$files, file.path("out", c("cran-coverage.db", "base-r-summary.md", "coverage-examples.rds",
                                                             "coverage-tests.rds", "info.rds", "failures.rds", "steps.tsv")))
})

test_that("a run that stops keeps what it measured in an artifact of its own, which nothing publishes", {
  stopped <- kept_artifacts()[["base-r-stopped"]]
  expect_identical(stopped$condition, "${{ !success() }}")
  expect_true(stopped$after_shard)
  # What the collect step leaves beside its rows, as test-base-r.R shows, and the steps' times and exit codes.
  expect_setequal(stopped$files, file.path("out", c("coverage-examples.rds", "coverage-tests.rds", "info.rds",
                                                    "failures.rds", "steps.tsv")))
  jobs <- yaml::read_yaml(test_path("..", "..", ".github", "workflows", "base-r.yml"))$jobs
  taken <- Filter(function(s) grepl("^actions/download-artifact@", c(s$uses, "")[1]), jobs$publish$steps)
  expect_identical(vapply(taken, function(s) s$with$name, character(1)), "base-r")
})

test_that("a collection that stops leaves every step's time and exit code beside the coverage", {
  got <- run_step("Collect", 1L)
  expect_identical(got$status, 1L)
  expect_match(got$out_steps, "^collect [0-9]+ 1$")
})

#' Runs a step of the due or the publish job with a stand-in for gh, whose release is a folder: gives
#' the step's exit status and output, the release's files after it, the commands gh got in their
#' order, and what the step wrote to GITHUB_OUTPUT. `release` holds the assets the release has, as
#' files or as text, and `out` the artifact's. An upload whose files match `break_upload` fails. R's
#' current release is `current`, and covr's version is 4.1.0.
release_step <- function(name, env = character(), release = list(), out = list(), break_upload = "", current = "4.6.2") {
  root <- withr::local_tempdir()
  for (d in c("bin", "release", "out")) dir.create(file.path(root, d))
  file.symlink(normalizePath(test_path("..", "..", "scripts")), file.path(root, "scripts"))
  put <- function(files, dir) for (n in names(files)) {
    if (file.exists(files[[n]])) file.copy(files[[n]], file.path(root, dir, n)) else writeLines(files[[n]], file.path(root, dir, n))
  }
  put(release, "release")
  put(out, "out")
  stub <- function(command, ...) {
    writeLines(c("#!/bin/bash", ...), file.path(root, "bin", command))
    Sys.chmod(file.path(root, "bin", command), "755")
  }
  stub("sleep", "exit 0")
  stub("curl", 'if [[ "$*" != *rversions/r-release* ]]; then exit 1; fi', sprintf("echo '{\"version\":\"%s\"}'", current))
  stub("Rscript", 'if [[ "$*" == *available.packages* ]]; then printf 4.1.0; exit 0; fi',
       sprintf('exec "%s" "$@"', file.path(R.home("bin"), "Rscript")))
  stub("gh", 'echo "$*" >> "$ROOT/calls.txt"', 'command=$2; shift 3', 'case "$command" in',
       '  view) ls "$ROOT/release" ;;',
       '  download) [ "$1 $3" = "--pattern --dir" ] && cp "$ROOT/release/$2" "$4/" ;;',
       '  upload) for f in "$@"; do',
       '      if [ "$f" = --clobber ]; then continue; fi',
       '      if [ -n "$BREAK_UPLOAD" ] && [[ "$f" =~ $BREAK_UPLOAD ]]; then exit 1; fi',
       '      cp "$f" "$ROOT/release/" || exit 1; done ;;',
       '  *) exit 1 ;;', 'esac')
  writeLines(workflow_step(name), file.path(root, "step.sh"))
  log <- withr::with_envvar(
    c(ROOT = root, BREAK_UPLOAD = break_upload, INTERNAL_TAG = "internal", GITHUB_OUTPUT = file.path(root, "output.txt"),
      SHARD_INDEX = NA, PATH = paste(file.path(root, "bin"), Sys.getenv("PATH"), sep = ":"), env),
    withr::with_dir(root, suppressWarnings(system2(
      "bash", c("--noprofile", "--norc", "-e", "-o", "pipefail", "step.sh"), stdout = TRUE, stderr = TRUE))))
  read <- function(f) if (file.exists(file.path(root, f))) readLines(file.path(root, f)) else character()
  unpacked <- withr::local_tempdir()
  for (raw in list.files(file.path(root, "release"), "[.]tar[.]gz$", full.names = TRUE)) utils::untar(raw, exdir = unpacked)
  holds <- list.files(unpacked, recursive = TRUE)
  released <- list.files(file.path(root, "release"))
  shard_rows <- lapply(stats::setNames(nm = grep("[.]db$", released, value = TRUE)), function(f) {
    con <- DBI::dbConnect(RSQLite::SQLite(), file.path(root, "release", f))
    on.exit(DBI::dbDisconnect(con))
    DBI::dbGetQuery(con, "SELECT DISTINCT version FROM coverage_summary")$version
  })
  list(status = c(attr(log, "status"), 0L)[1], log = as.character(log), release = released, versions = shard_rows,
       raw = stats::setNames(lapply(holds, function(f) readLines(file.path(unpacked, f))), holds),
       uploads = sub(" --clobber$", "", sub("^release upload internal ", "", grep("^release upload", read("calls.txt"), value = TRUE))),
       downloads = grep("^release download", read("calls.txt"), value = TRUE), output = read("output.txt"))
}

due_step <- function(asked, release, ...) release_step("Is this R release still to be measured with this covr?",
                                                       c(ASKED_VERSION = asked, FORCE = "false"), release, ...)
shard_of <- function(version, envir = parent.frame()) {
  stats::setNames(list(base_r_db(version, envir = envir)), sprintf("cran-coverage-shard-base-r-%s.db", version))
}

test_that("a release of R is due until its own shard says it was measured, whatever others say", {
  current <- shard_of("4.6.2")
  earlier <- c(shard_of("4.5.3"), shard_of("4.5.2"))
  due <- function(...) {
    got <- due_step(...)
    expect_identical(got$status, 0L, info = got$log)
    got$output[1:2]
  }
  # The weekly run asks for no version, and gets the current one.
  expect_identical(due("", c(current, earlier)), c("due=false", "r_version=4.6.2"))
  expect_identical(due("", earlier), c("due=true", "r_version=4.6.2"))
  expect_identical(due("", current), c("due=false", "r_version=4.6.2"))
  expect_identical(due("", list()), c("due=true", "r_version=4.6.2"))
  expect_identical(due("", c(current, earlier), current = "4.7.0"), c("due=true", "r_version=4.7.0"))
  expect_identical(due("4.5.3", current), c("due=true", "r_version=4.5.3"))
  expect_identical(due("4.5.3", c(current, earlier)), c("due=false", "r_version=4.5.3"))
})

test_that("the due check reads the shard of the release asked for, and no other", {
  release <- c(shard_of("4.6.2"), shard_of("4.5.3"))
  expect_identical(due_step("4.5.3", release)$downloads,
                   "release download internal --pattern cran-coverage-shard-base-r-4.5.3.db --dir shard --clobber")
  expect_length(due_step("4.5.2", release)$downloads, 0L)
})

test_that("a release before 4.1.0, or after the current one, is not measured", {
  for (version in c("4.0.5", "4.7.0", "4.5", "latest")) {
    got <- due_step(version, list())
    expect_identical(got$status, 1L, info = version)
    expect_length(got$output, 0L)
  }
})

#' The artifact of a run that measured `version`. One from before the last three files were kept has none of them.
artifact_of <- function(version, summary = identity, envir = parent.frame()) {
  shard <- base_r_db(version, summary, envir = envir)
  list("cran-coverage.db" = shard, "base-r-summary.md" = paste("the summary of", version), "coverage-examples.rds" = "the examples",
       "coverage-tests.rds" = "the tests", "info.rds" = "the info", "failures.rds" = "the failures", "steps.tsv" = "build 1 0")
}
publish_step <- function(out, ...) release_step("Put the shard and what it was made of on the internal release",
                                                c(R_VERSION = "4.6.2", ASKED_VERSION = ""), out = out, ...)

test_that("what is published is named by the release that was measured, not by the one asked for", {
  current <- shard_of("4.6.2")
  got <- publish_step(artifact_of("4.5.3"), release = c(current, "base-r-summary-4.6.2.md" = "4.6.2's own"))
  expect_identical(got$status, 0L, info = got$log)
  # The rows go up last but one: a shard on the release always has its coverage objects there.
  expect_identical(got$uploads, file.path("out", c("base-r-raw-4.5.3.tar.gz", "cran-coverage-shard-base-r-4.5.3.db",
                                                   "base-r-summary-4.5.3.md")))
  expect_identical(got$versions, list("cran-coverage-shard-base-r-4.5.3.db" = "4.5.3", "cran-coverage-shard-base-r-4.6.2.db" = "4.6.2"))
  expect_setequal(got$release, c(basename(got$uploads), "cran-coverage-shard-base-r-4.6.2.db", "base-r-summary-4.6.2.md"))
  expect_mapequal(got$raw, artifact_of("4.5.3")[-1])
})

test_that("an artifact from before the last three files were kept is published without them", {
  got <- publish_step(artifact_of("4.5.3")[1:4])
  expect_identical(got$status, 0L, info = got$log)
  expect_length(got$uploads, 3L)
  expect_setequal(names(got$raw), c("base-r-summary.md", "coverage-examples.rds", "coverage-tests.rds"))
  expect_true(any(grepl("no info.rds", got$log)))
})

test_that("nothing is uploaded when the shard is bad or a coverage object is missing", {
  refused <- function(out, fault) {
    got <- publish_step(out)
    expect_false(got$status == 0L, info = fault)
    expect_true(any(grepl(fault, got$log)), info = fault)
    expect_length(got$uploads, 0L)
    expect_length(got$release, 0L)
  }
  refused(artifact_of("4.5.3", function(d) rbind(d, transform(d, version = "4.6.2"))), "rows of R 4.5.3 and 4.6.2")
  refused(artifact_of("4.5.3", function(d) d[-1, ]), "no row of base")
  refused(artifact_of("4.5.3", function(d) rbind(d, transform(d[1, ], package = "ggplot2", catalogue = NA))), "a row of ggplot2")
  good <- artifact_of("4.5.3")
  for (f in c("coverage-examples.rds", "coverage-tests.rds", "base-r-summary.md")) {
    refused(good[names(good) != f], paste("no", f))
  }
})

test_that("a shard is not put up when what it was made of can't be", {
  got <- publish_step(artifact_of("4.5.3"), break_upload = "raw")
  expect_false(got$status == 0L)
  expect_length(got$release, 0L)
  expect_match(got$uploads, "base-r-raw-4.5.3.tar.gz$")
  got <- publish_step(artifact_of("4.5.3"), break_upload = "shard")
  expect_false(got$status == 0L)
  expect_identical(got$release, "base-r-raw-4.5.3.tar.gz")
})

test_that("no job names a shard before it knows the release of R", {
  workflow <- yaml::read_yaml(test_path("..", "..", ".github", "workflows", "base-r.yml"))
  steps <- unlist(lapply(workflow$jobs, `[[`, "steps"), recursive = FALSE)
  set <- c(names(workflow$env), unlist(lapply(c(unname(workflow$jobs), unname(steps)), function(x) names(x$env))))
  expect_false("SHARD_INDEX" %in% set)
})

#' Runs the step that unpacks R's source, with `source` for what CRAN has as R `version`, and gives its
#' exit status, its output and the folder the source is in.
source_step <- function(version, source, envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  for (d in c("bin", "src", "download", "served")) dir.create(file.path(root, d))
  file.symlink(normalizePath(test_path("..", "..", "scripts")), file.path(root, "scripts"))
  file.copy(source, file.path(root, "served"), recursive = TRUE)
  file.rename(file.path(root, "served", basename(source)), file.path(root, "served", paste0("R-", version)))
  writeLines(c("#!/bin/bash", 'while [ "$1" != -o ]; do shift; done', sprintf('tar -czf "$2" -C "$ROOT/served" "R-%s"', version)),
             file.path(root, "bin/curl"))
  Sys.chmod(file.path(root, "bin/curl"), "755")
  writeLines(gsub("/opt/r/", paste0(root, "/"), workflow_step("R's source"), fixed = TRUE), file.path(root, "step.sh"))
  log <- withr::with_envvar(
    c(ROOT = root, SRC = file.path(root, "src"), R_VERSION = version, PATH = paste(file.path(root, "bin"), Sys.getenv("PATH"), sep = ":")),
    withr::with_dir(root, suppressWarnings(system2(
      "bash", c("--noprofile", "--norc", "-e", "-o", "pipefail", "step.sh"), stdout = TRUE, stderr = TRUE))))
  list(status = c(attr(log, "status"), 0L)[1], log = as.character(log), src = file.path(root, "src"))
}

test_that("R's source is changed where its release needs it before R is built, and the log says how", {
  got <- source_step("4.2.3", fake_r_source())
  expect_identical(got$status, 0L, info = got$log)
  expect_length(grep("^(configure|tests/Makefile.common): ", got$log), 2L)
  expect_identical(readLines(file.path(got$src, "tests/Makefile.common"))[2], "\t  $(R3) --install=skip --no-build-vignettes \\")
  got <- source_step("4.6.2", fake_r_source(libcurl = "exit(0);", checks = rep("$(RCHK)", 2)))
  expect_identical(got$status, 0L, info = got$log)
  expect_identical(got$log, "nothing to change in the source of R 4.6.2")
})

test_that("a source that can't be changed as expected stops the run before R is built", {
  got <- source_step("4.2.3", fake_r_source(libcurl = "exit(0);"))
  expect_identical(got$status, 1L)
  expect_match(got$log, "R 4.2.3's configure has", all = FALSE)
})
