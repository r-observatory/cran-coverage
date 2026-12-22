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

test_that("a package's tests go on after the first that fails", {
  # R CMD check stops at the first by default, and the files after it would count as code no test ran.
  expect_match(run_step("R's tests", 0L)$make, "--no-stop-on-test-error", fixed = TRUE)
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
  expect_identical(kept[["base-r"]]$files, file.path("out", c("cran-coverage.db", "base-r-summary.md",
                                                              "coverage-examples.rds", "coverage-tests.rds")))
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
