# earliest-r.yml: who may write, and its steps that decide what is measured and what is published, run as GitHub runs
# them with a stand-in for gh.

workflow <- function() yaml::read_yaml(test_path("..", "..", ".github", "workflows", "earliest-r.yml"))

test_that("only the last job can write, and only when asked to publish", {
  w <- workflow()
  expect_identical(w$permissions, list(contents = "read"))
  writers <- Filter(function(j) !is.null(j$permissions), w$jobs)
  expect_named(writers, "publish")
  expect_identical(writers$publish$permissions$contents, "write")
  expect_match(writers$publish$`if`, "inputs.publish", fixed = TRUE)
  inputs <- w[["TRUE"]]$workflow_dispatch$inputs
  expect_false(inputs$publish$default)
  expect_false(inputs$build_image$default)
  # By hand only: these releases don't change.
  expect_named(w[["TRUE"]], "workflow_dispatch")
  expect_lte(w$jobs$measure$strategy$`max-parallel`, 13L)
  for (step in Filter(function(s) grepl("^actions/checkout", c(s$uses, "")[1]), unlist(lapply(w$jobs, `[[`, "steps"), recursive = FALSE))) {
    expect_false(step$with$`persist-credentials`)
  }
})

#' Runs a step of earliest-r.yml in a new folder: `out` are files in its out folder and `release` those on the internal
#' release, each a path to copy or text. `artifacts` has the files of each artifact of the run that measured.
earliest_step <- function(job, name, env = character(), out = list(), release = list(), artifacts = list(), break_upload = "", config = "") {
  root <- withr::local_tempdir()
  for (d in c("bin", "release", "out", "scripts", "artifacts")) dir.create(file.path(root, d))
  file.copy(list.files(test_path("..", "..", "scripts"), full.names = TRUE), file.path(root, "scripts"))
  write(config, file.path(root, "scripts", "config.R"), append = TRUE)
  put <- function(files, dir) for (n in names(files)) {
    dir.create(dirname(file.path(root, dir, n)), recursive = TRUE, showWarnings = FALSE)
    if (file.exists(files[[n]])) file.copy(files[[n]], file.path(root, dir, n)) else writeLines(files[[n]], file.path(root, dir, n))
  }
  put(release, "release")
  put(out, "out")
  for (a in names(artifacts)) put(artifacts[[a]], file.path("artifacts", a))
  stub <- function(command, ...) {
    writeLines(c("#!/bin/bash", ...), file.path(root, "bin", command))
    Sys.chmod(file.path(root, "bin", command), "755")
  }
  stub("sleep", "exit 0")
  stub("Rscript", sprintf('exec "%s" "$@"', file.path(R.home("bin"), "Rscript")))
  if (!nzchar(Sys.which("sha256sum"))) stub("sha256sum", 'exec shasum -a 256 "$@"')
  stub("gh", 'echo "$*" >> "$ROOT/calls.txt"', 'if [ "$1" = api ]; then ls "$ROOT/artifacts"; exit; fi',
       'if [ "$1 $2" = "run download" ]; then mkdir -p "$7"; cp "$ROOT/artifacts/$5/"* "$7/"; exit; fi',
       'command=$2; shift 3', 'case "$command" in',
       '  view) cd "$ROOT/release"; for f in *; do [ -e "$f" ] && echo "{\\"name\\":\\"$f\\",\\"size\\":$(($(wc -c < "$f"))),\\"digest\\":\\"sha256:$(sha256sum < "$f" | cut -d" " -f1)\\"}"; done |',
       '    jq -s "{assets: .}" ;;',
       '  download) cp "$ROOT/release/$2" "$4/" ;;',
       '  upload) for f in "$@"; do',
       '      if [ "$f" = --clobber ]; then continue; fi',
       '      if [ -n "$BREAK_UPLOAD" ] && [[ "$f" =~ $BREAK_UPLOAD ]]; then exit 1; fi',
       '      cp "$f" "$ROOT/release/" || exit 1; done ;;',
       '  *) exit 1 ;;', 'esac')
  steps <- workflow()$jobs[[job]]$steps
  step <- Filter(function(s) identical(s$name, name), steps)
  stopifnot(length(step) == 1L)
  writeLines(step[[1]]$run, file.path(root, "step.sh"))
  log <- withr::with_envvar(
    c(ROOT = root, BREAK_UPLOAD = break_upload, INTERNAL_TAG = "internal", GH_REPO = "a/b", MEASURED_BY = "7",
      GITHUB_OUTPUT = file.path(root, "output.txt"), GITHUB_STEP_SUMMARY = file.path(root, "summary.md"), SHARD_INDEX = NA,
      PATH = paste(file.path(root, "bin"), Sys.getenv("PATH"), sep = ":"), env),
    withr::with_dir(root, suppressWarnings(system2(
      "bash", c("--noprofile", "--norc", "-e", "-o", "pipefail", "step.sh"), stdout = TRUE, stderr = TRUE))))
  read <- function(f) if (file.exists(file.path(root, f))) readLines(file.path(root, f)) else character()
  shard <- file.path(root, "release", "cran-coverage-shard-earliest-r.db")
  status <- c(attr(log, "status"), 0L)[1]
  list(status = status, log = as.character(log), release = list.files(file.path(root, "release")),
       out = list.files(file.path(root, "out")), versions = if (status == 0L && file.exists(shard)) earliest_r_versions(shard),
       uploads = sub(" --clobber$", "", sub("^release upload internal ", "", grep("^release upload", read("calls.txt"), value = TRUE))),
       output = read("output.txt"), summary = read("summary.md"))
}

test_that("the plan has a job for each release asked for, with its file, and refuses any other", {
  plan <- function(asked, build = "true", ...) earliest_step("plan", "Which releases?", c(ASKED = asked, BUILD_IMAGE = build), ...)
  got <- plan("0.49 1.0")
  expect_identical(got$status, 0L, info = got$log)
  expect_identical(got$output[1:2], c('jobs=[{"release":"0.49","archive":"R-0/R-0.49.tgz"},{"release":"1.0","archive":"R-1/R-1.0.0.tgz"}]',
                                      "releases=0.49 1.0"))
  expect_match(got$output[3], "^base_image=debian/eol@sha256:[0-9a-f]{64}$")
  expect_length(strsplit(sub("^releases=", "", plan("")$output[2]), " ")[[1]], 90L)
  got <- plan("1.0 3.1.0")
  expect_false(got$status == 0L)
  expect_match(got$log, "3.1.0", all = FALSE)
  # Without an image on the release there is nothing to measure in.
  none <- plan("1.0", "false", config = 'EARLIEST_R_IMAGE_SHA256 <- ""')
  expect_false(none$status == 0L)
  expect_match(none$log, "run this with build_image", all = FALSE)
  expect_identical(plan("1.0", "false", config = 'EARLIEST_R_IMAGE_SHA256 <- "abc"')$output[4], "image_sha256=abc")
})

collect <- function(releases, out, ...) {
  earliest_step("collect", "The rows of every release, and what must not be published", c(RELEASES = releases), out, ...)
}

test_that("the collection keeps the rows and the table, and fails for a release that isn't there", {
  raw <- list("earliest-r-raw-1.3.1.tar.gz" = earliest_r_raw("1.3.1"), "earliest-r-raw-1.3.tar.gz" = earliest_r_raw("1.3"))
  got <- collect("1.3 1.3.1", raw)
  expect_identical(got$status, 0L, info = got$log)
  expect_setequal(got$out, c(names(raw), "earliest-r.db", "earliest-r-summary.md"))
  expect_true("# The compiled code of R before 3.0.0" %in% got$summary)
  got <- collect("1.3 1.3.1 1.4", raw)
  expect_identical(got$status, 1L)
  expect_true("::error::R 1.4: it was not measured to its end; its job's log says why" %in% got$log)
  expect_true("## Not to be published" %in% got$summary)
  expect_true("earliest-r.db" %in% got$out)
})

test_that("the collection fails when R 3.0.0 measured this way is far from its published figures", {
  raw <- list("earliest-r-raw-1.3.1.tar.gz" = earliest_r_raw("1.3.1"), "earliest-r-raw-3.0.0.tar.gz" = earliest_r_raw("3.0.0"))
  here <- environment()
  shard <- function(run) {
    list("cran-coverage-shard-base-r-3.0.0.db" = earliest_r_run_db("3.0.0", function(d) transform(d, compiled_lines_covered = run), here))
  }
  got <- collect("1.3.1 3.0.0", raw, shard(30L))
  expect_identical(got$status, 0L, info = got$log)
  got <- collect("1.3.1 3.0.0", raw, shard(28L))
  expect_identical(got$status, 1L)
  expect_match(got$log, "::error::.*R 3.0.0 measured this way is more than 1.5 points from its published figures: tests [+]5.0", all = FALSE)
})

publish <- function(...) earliest_step("publish", "Put the image, the releases' results and the shard on the internal release", ...)
measured_run <- function(releases, envir = parent.frame()) {
  c(list("earliest-r.db" = earliest_r_run_db(releases, envir = envir)),
    stats::setNames(as.list(paste("raw of", releases)), sprintf("earliest-r-raw-%s.tar.gz", releases)))
}
image <- list("earliest-r-image" = list("earliest-r-image.tar.zst" = "an image", "earliest-r-image-packages.txt" = "gcc 4.3.2"))
its_sum <- sprintf('EARLIEST_R_IMAGE_SHA256 <- "%s"', strsplit(system2("shasum", c("-a", "256"), input = "an image", stdout = TRUE), " ")[[1]][1])

test_that("the image goes up first, then one file per release, then the shard", {
  got <- publish(out = measured_run(c("0.49", "1.0")), artifacts = image, config = its_sum)
  expect_identical(got$status, 0L, info = got$log)
  expect_identical(got$uploads, c("image/earliest-r-image.tar.zst image/earliest-r-image-packages.txt",
                                  "out/earliest-r-raw-0.49.tar.gz out/earliest-r-raw-1.0.tar.gz",
                                  "out/cran-coverage-shard-earliest-r.db", "out/earliest-r-summary.md"))
  expect_identical(got$versions, c("0.49", "1.0"))
})

test_that("a later run adds its releases to the shard, and takes the image that is there", {
  there <- c(list("cran-coverage-shard-earliest-r.db" = earliest_r_run_db(c("0.49", "1.0"))), image[[1]])
  got <- publish(out = measured_run(c("1.0", "2.0.0")), release = there, config = its_sum)
  expect_identical(got$status, 0L, info = got$log)
  expect_identical(got$uploads[1], "out/earliest-r-raw-1.0.tar.gz out/earliest-r-raw-2.0.0.tar.gz")
  expect_identical(got$versions, c("0.49", "1.0", "2.0.0"))
  # A run that built the same image puts it up once only.
  got <- publish(out = measured_run("1.0"), release = there, artifacts = image, config = its_sum)
  expect_identical(got$uploads[1], "out/earliest-r-raw-1.0.tar.gz")
})

test_that("nothing is uploaded for another image, a shard that can't be read, a wrong release or a missing file", {
  refused <- function(fault, ...) {
    got <- publish(...)
    expect_false(got$status == 0L, info = fault)
    expect_match(got$log, fault, all = FALSE)
    expect_length(got$uploads, 0L)
  }
  run <- measured_run("1.0")
  refused("another image than the one of EARLIEST_R_IMAGE_SHA256", out = run, artifacts = image, config = 'EARLIEST_R_IMAGE_SHA256 <- "abc"')
  refused("has another image", out = run, artifacts = image, config = its_sum, release = list("earliest-r-image.tar.zst" = "one more"))
  refused("could not read the cran-coverage-shard-earliest-r.db", out = run, config = its_sum,
          release = list("cran-coverage-shard-earliest-r.db" = "no database"))
  refused("has rows of 3.0.0", out = measured_run(c("1.0", "3.0.0")), config = its_sum)
  refused("has no earliest-r.db", out = run[-1], config = its_sum)
  refused("earliest-r-raw-1.0.tar.gz", out = run[1], config = its_sum)
})

test_that("the shard is not put up when what its rows were made of can't be", {
  got <- publish(out = measured_run("1.0"), config = its_sum, break_upload = "raw")
  expect_false(got$status == 0L)
  expect_length(got$release, 0L)
})
