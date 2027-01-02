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
#' release, each a path to copy or text. `artifacts` has the files of each artifact of the run that measured. The stand-in
#' for gh is as gh 2.45, which the jobs have: it lists no digests, and deletes an old file before it uploads the new one.
#' An upload of a file that matches `break_upload` then fails, and one of `hold_upload` waits until the folder has a file
#' `go`. With `no_count` the rows of a shard can't be counted after the first time. `run` is what GitHub says of a run. With `after`, what this gave for an
#' earlier step, the step runs where that one did. With `background` it is only started.
earliest_step <- function(job, name, env = character(), out = list(), release = list(), artifacts = list(), break_upload = "", config = "",
                          hold_upload = "", no_count = FALSE, run = "{}", after = NULL, background = FALSE, envir = parent.frame()) {
  root <- if (is.null(after)) withr::local_tempdir(.local_envir = envir) else after$root
  put <- function(files, dir) for (n in names(files)) {
    dir.create(dirname(file.path(root, dir, n)), recursive = TRUE, showWarnings = FALSE)
    if (file.exists(files[[n]])) file.copy(files[[n]], file.path(root, dir, n)) else writeLines(files[[n]], file.path(root, dir, n))
  }
  if (is.null(after)) {
    for (d in c("bin", "release", "out", "scripts", "artifacts")) dir.create(file.path(root, d))
    file.copy(list.files(test_path("..", "..", "scripts"), full.names = TRUE), file.path(root, "scripts"))
    write(config, file.path(root, "scripts", "config.R"), append = TRUE)
    put(release, "release")
    put(out, "out")
    for (a in names(artifacts)) put(artifacts[[a]], file.path("artifacts", a))
  }
  stub <- function(command, ...) {
    writeLines(c("#!/bin/bash", ...), file.path(root, "bin", command))
    Sys.chmod(file.path(root, "bin", command), "755")
  }
  stub("sleep", "exit 0")
  stub("Rscript", 'if [ -n "$NO_COUNT" ] && [[ "$*" == *summary_row_count* ]]; then', '  if [ -e "$ROOT/counted" ]; then exit 1; fi',
       '  touch "$ROOT/counted"', "fi", sprintf('exec "%s" "$@"', file.path(R.home("bin"), "Rscript")))
  if (!nzchar(Sys.which("sha256sum"))) stub("sha256sum", 'exec shasum -a 256 "$@"')
  stub("gh", 'echo "$*" >> "$ROOT/calls.txt"',
       "assets() {", '  for f in "$ROOT"/release/*; do', '    if [ ! -e "$f" ]; then continue; fi',
       '    jq -n --arg n "${f##*/}" --argjson s "$(wc -c < "$f")" --arg d "sha256:$(sha256sum < "$f" | cut -d" " -f1)" "$1"',
       '  done | jq -s "{assets: .}"', "}",
       'case "$1 $2" in',
       '  "api repos/a/b/releases/tags/internal") assets "{name: \\$n, state: \\"uploaded\\", digest: \\$d}" | jq -r "$4"; exit ;;',
       '  "api repos/a/b/actions/runs/7") jq -r "$4" <<< "$RUN"; exit ;;',
       '  "api --paginate") ls "$ROOT/artifacts"; exit ;;',
       '  "run download") mkdir -p "$7"; cp "$ROOT/artifacts/$5/"* "$7/"; exit ;;', 'esac',
       'command=$2; shift 3', 'case "$command" in',
       '  view) assets "{name: \\$n, size: \\$s}" ;;',
       '  download) files=()',
       '      while [ "$1" = --pattern ]; do files+=("$ROOT/release/$2"); shift 2; done',
       '      cp "${files[@]}" "$2/" ;;',
       '  upload) for f in "$@"; do',
       '      if [ "$f" = --clobber ]; then continue; fi',
       '      rm -f "$ROOT/release/${f##*/}"',
       '      if [ -n "$BREAK_UPLOAD" ] && [[ "$f" =~ $BREAK_UPLOAD ]]; then exit 1; fi',
       '      if [ -n "$HOLD_UPLOAD" ] && [[ "$f" =~ $HOLD_UPLOAD ]]; then',
       '        echo $$ > "$ROOT/gh.pid"; for n in {1..600}; do if [ -e "$ROOT/go" ]; then break; fi; /bin/sleep 0.1; done', "      fi",
       '      cp "$f" "$ROOT/release/" || exit 1; done ;;',
       '  *) exit 1 ;;', 'esac')
  steps <- workflow()$jobs[[job]]$steps
  step <- Filter(function(s) identical(s$name, name), steps)
  stopifnot(length(step) == 1L)
  writeLines(step[[1]]$run, file.path(root, "step.sh"))
  env <- c(ROOT = root, BREAK_UPLOAD = break_upload, HOLD_UPLOAD = hold_upload, NO_COUNT = if (no_count) "1" else "", RUN = run, INTERNAL_TAG = "internal",
           GH_REPO = "a/b", MEASURED_BY = "7", GITHUB_RUN_ID = "77", GITHUB_RUN_ATTEMPT = "2", SHARD_INDEX = NA,
           GITHUB_OUTPUT = file.path(root, "output.txt"), GITHUB_STEP_SUMMARY = file.path(root, "summary.md"),
           PATH = paste(file.path(root, "bin"), Sys.getenv("PATH"), sep = ":"), env)
  args <- c("--noprofile", "--norc", "-e", "-o", "pipefail", "step.sh")
  process <- log <- NULL
  if (background) {
    withr::with_envvar(env, process <- callr::process$new("bash", args, wd = root, stdout = NULL, stderr = NULL, cleanup_tree = TRUE))
  } else {
    log <- withr::with_envvar(env, withr::with_dir(root, suppressWarnings(system2("bash", args, stdout = TRUE, stderr = TRUE))))
  }
  read <- function(f) if (file.exists(file.path(root, f))) readLines(file.path(root, f)) else character()
  shard <- file.path(root, "release", "cran-coverage-shard-earliest-r.db")
  status <- c(attr(log, "status"), 0L)[1]
  list(status = status, log = as.character(log), release = list.files(file.path(root, "release")),
       out = list.files(file.path(root, "out")), versions = if (status == 0L && file.exists(shard)) earliest_r_versions(shard),
       uploads = gsub(" --clobber$", "", sub("^release upload internal ", "", grep("^release upload", read("calls.txt"), value = TRUE))),
       output = read("output.txt"), summary = read("summary.md"), root = root, process = process)
}

test_that("the plan has a job for each release asked for, with its file, and refuses any other", {
  plan <- function(asked, build = "true", publish = "false", ...) {
    earliest_step("plan", "Which releases?", c(ASKED = asked, BUILD_IMAGE = build, PUBLISH = publish), ...)
  }
  got <- plan("0.49 1.0")
  expect_identical(got$status, 0L, info = got$log)
  both <- function(release, archive) sprintf('{"release":"%s","archive":"%s","part":"%s"}', release, archive, c("compiled code", "R code"))
  expect_identical(got$output[1:3], c(sprintf("jobs=[%s]", paste(c(both("0.49", "R-0/R-0.49.tgz"), both("1.0", "R-1/R-1.0.0.tgz")), collapse = ",")),
                                      "releases=0.49 1.0", "kept="))
  expect_match(got$output[4], "^base_image=debian/eol@sha256:[0-9a-f]{64}$")
  expect_length(strsplit(sub("^releases=", "", plan("")$output[2]), " ")[[1]], 90L)
  # What is to be published needs the check.
  expect_identical(plan("1.0", publish = "true")$output[2], "releases=1.0 3.0.0")
  got <- plan("1.0 3.1.0")
  expect_false(got$status == 0L)
  expect_match(got$log, "3.1.0", all = FALSE)
  # Without an image on the release there is nothing to measure in.
  none <- plan("1.0", build = "false", config = 'EARLIEST_R_IMAGE_SHA256 <- ""')
  expect_false(none$status == 0L)
  expect_match(none$log, "run this with build_image", all = FALSE)
  expect_identical(plan("1.0", build = "false", config = 'EARLIEST_R_IMAGE_SHA256 <- "abc"')$output[5], "image_sha256=abc")
  # From 1.2.0 on the published counts of the compiled code stay, unless there is a new image.
  later <- plan("1.0 2.15.3", build = "false", config = 'EARLIEST_R_IMAGE_SHA256 <- "abc"')
  expect_identical(later$output[1:3], c(sprintf("jobs=[%s]", paste(c(both("1.0", "R-1/R-1.0.0.tgz"), both("2.15.3", "R-2/R-2.15.3.tar.gz")[2]), collapse = ",")),
                                        "releases=1.0 2.15.3", "kept=2.15.3"))
  expect_identical(plan("2.15.3 1.0")$output[3], "kept=")
})

test_that("the limits of a job's steps together are less than the job's, so that one cut short says which", {
  measure <- workflow()$jobs$measure
  limits <- unlist(lapply(measure$steps, `[[`, "timeout-minutes"))
  expect_length(limits, 9L)
  expect_lt(sum(limits), measure$`timeout-minutes`)
  # What runs in the release's own R has a limit, each of them.
  run <- vapply(measure$steps, function(s) c(s$run, "")[1], "")
  limited <- vapply(measure$steps, function(s) !is.null(s$`timeout-minutes`), NA)
  expect_true(all(limited[grepl("^[$]step|docker exec today", run)]))
  # covr's counts of 3.0.0 are of the source as it was, so they come before the counters are put into it.
  expect_lt(grep("r_code_run.R by-covr", run), grep("r_code_run.R mark", run))
  expect_lt(grep("r_code_run.R mark", run), grep("^[$]step build", run))
  # The compiled code's published figures are without the checks of R's own packages.
  expect_identical(measure$steps[[grep("step packages", run)]]$`if`, "matrix.part == 'R code'")
})

test_that("only the publish job writes to the release, when it was asked for and on main", {
  w <- workflow()
  expect_match(w$jobs$publish$`if`, "inputs.publish && github.ref == 'refs/heads/main'", fixed = TRUE)
  writes <- vapply(w$jobs, function(j) any(grepl("gh release (upload|delete|edit|create)|publish_db|upload_bundles", unlist(lapply(j$steps, `[[`, "run")))), NA)
  expect_identical(names(which(writes)), "publish")
})

#' The collection's two steps: what the internal release has, then the rows. `parts` are the files of the run's jobs.
collect <- function(releases, parts, release = list(), kept = "", ..., envir = parent.frame()) {
  env <- c(RELEASES = releases, KEPT = kept)
  got <- earliest_step("collect", "What the internal release has of the compiled code", env, c(parts, list(nothing = "")), release, ..., envir = envir)
  stopifnot(got$status == 0L)
  file.remove(file.path(got$root, "out", "nothing"))
  for (f in list.files(file.path(got$root, "out"), full.names = TRUE)) file.rename(f, file.path(got$root, "parts", basename(f)))
  earliest_step("collect", "The rows of every release, and what must not be published", env, after = got)
}
#' The files of a run's two jobs for each of `releases`, or for those of `only_code` of the job for its R code alone.
jobs_kept <- function(releases, only_code = character(), ..., envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  for (r in c(releases, only_code)) earliest_r_parts(r, dir, ...)
  file.remove(file.path(dir, sprintf("earliest-r-raw-%s.tar.gz", only_code)))
  as.list(stats::setNames(list.files(dir, full.names = TRUE), list.files(dir)))
}

test_that("the collection keeps the rows and the table, and fails for a release that isn't there", {
  parts <- jobs_kept(c("1.1", "1.1.1"))
  got <- collect("1.1 1.1.1", parts)
  expect_identical(got$status, 0L, info = got$log)
  expect_setequal(got$out, c("earliest-r-raw-1.1.tar.gz", "earliest-r-raw-1.1.1.tar.gz", "earliest-r.db", "earliest-r-summary.md"))
  expect_true("# R before 3.0.0" %in% got$summary)
  got <- collect("1.0 1.1 1.1.1", parts)
  expect_identical(got$status, 1L)
  expect_true("::error::R 1.0: its compiled code was not measured to its end; its job's log says why" %in% got$log)
  expect_true("::error::R 1.0: its R code was not measured to its end; its job's log says why" %in% got$log)
  expect_true("## Not to be published" %in% got$summary)
  expect_true("earliest-r.db" %in% got$out)
})

test_that("the collection takes the published counts of compiled code from the release, and compares with its shard", {
  there <- list("earliest-r-raw-2.0.0.tar.gz" = earliest_r_raw("2.0.0"),
                "cran-coverage-shard-earliest-r.db" = earliest_r_run_db(c("1.1", "2.0.0"), function(d) transform(d, compiled_lines_covered = 25L), code = FALSE))
  parts <- jobs_kept("1.1", only_code = "2.0.0")
  got <- collect("1.1 2.0.0", parts, there, kept = "2.0.0")
  expect_identical(got$status, 0L, info = got$log)
  expect_setequal(earliest_r_versions(file.path(got$root, "out", "earliest-r.db")), c("1.1", "2.0.0"))
  # 30 of 40 lines instead of 25 by the tests: to be accepted by name, and said at the top.
  expect_true("## To accept before they are published" %in% got$summary)
  expect_match(got$summary, 'accept_changes="1.1', all = FALSE)
  got <- collect("1.1 2.0.0", parts, there[2], kept = "2.0.0")
  expect_identical(got$status, 1L)
  expect_true("::error::R 2.0.0: the internal release has no results of its compiled code" %in% got$log)
})

test_that("the collection fails when R 3.0.0 measured this way is far from its published figures", {
  by_covr <- function(tests = 30L) list(by_covr = data.frame(package = "base", lines_total = 40L, examples_covered = 20L, tests_covered = tests, either_covered = 30L))
  here <- environment()
  shard <- function(run) {
    list("cran-coverage-shard-base-r-3.0.0.db" = earliest_r_run_db("3.0.0", function(d) transform(d, compiled_lines_covered = run), here))
  }
  both <- function(...) c(jobs_kept("1.1.1", envir = here), jobs_kept("3.0.0", code = by_covr(...), envir = here))
  got <- collect("1.1.1 3.0.0", both(), shard(30L))
  expect_identical(got$status, 0L, info = got$log)
  got <- collect("1.1.1 3.0.0", both(), shard(28L))
  expect_identical(got$status, 1L)
  expect_match(got$log, "::error::.*R 3.0.0 measured this way is more than 1.5 points from its published figures: tests [+]5.0", all = FALSE)
  got <- collect("1.1.1 3.0.0", both(tests = 29L), shard(30L))
  expect_identical(got$status, 1L)
  expect_match(got$log, "::error::.*R 3.0.0's R code measured this way is too far from covr's figures: All packages by tests [+]2.5, base by tests [+]2.5", all = FALSE)
})

.put_step <- "Put the image, the releases' results and the shard on the internal release"
.from_step <- "Is it a run to publish?"
.end_step <- "End what still writes"
.say_step <- "Say what is missing"
.shard <- "cran-coverage-shard-earliest-r.db"
.shard_3 <- "cran-coverage-shard-base-r-3.0.0.db"
# R 3.0.0's own shard is on the release too.
check_db <- function(envir = parent.frame()) {
  path <- earliest_r_run_db("3.0.0", envir = envir)
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbWriteTable(con, "by_covr", data.frame(package = "base", lines_total = 40L, examples_covered = 20L, tests_covered = 30L, either_covered = 30L))
  path
}
publish <- function(..., release = list(), published = function(d) d, envir = parent.frame()) {
  earliest_step("publish", .put_step, ..., release = c(stats::setNames(list(earliest_r_run_db("3.0.0", published, envir)), .shard_3), release), envir = envir)
}
measured_run <- function(releases, envir = parent.frame(), ...) {
  c(list("earliest-r.db" = earliest_r_run_db(releases, envir = envir, ...), "check-3.0.0.db" = check_db(envir = envir)),
    stats::setNames(as.list(paste("raw of", releases)), sprintf("earliest-r-raw-%s.tar.gz", releases)))
}
image <- list("earliest-r-image" = list("earliest-r-image.tar.zst" = "an image", "earliest-r-image-packages.txt" = "gcc 4.3.2"))
its_sum <- sprintf('EARLIEST_R_IMAGE_SHA256 <- "%s"', strsplit(system2("shasum", c("-a", "256"), input = "an image", stdout = TRUE), " ")[[1]][1])

test_that("the image goes up first, then one file per release, then the shard", {
  got <- publish(out = measured_run(c("0.49", "1.0")), artifacts = image, config = its_sum)
  expect_identical(got$status, 0L, info = got$log)
  expect_identical(got$uploads, c("image/earliest-r-image-packages.txt", "image/earliest-r-image.tar.zst",
                                  "raw/earliest-r-raw-0.49.tar.gz raw/earliest-r-raw-1.0.tar.gz",
                                  paste0("out/", .shard), "out/earliest-r-summary.md"))
  expect_identical(got$versions, c("0.49", "1.0"))
})

test_that("a later run adds its releases to the shard, and sends nothing that is there already", {
  raw <- measured_run(c("0.49", "1.0"))[-(1:2)]
  there <- c(stats::setNames(list(earliest_r_run_db(c("0.49", "1.0"))), .shard), raw, image[[1]])
  got <- publish(out = measured_run(c("1.0", "2.0.0")), release = there, artifacts = image, config = its_sum)
  expect_identical(got$status, 0L, info = got$log)
  expect_identical(got$uploads, c("raw/earliest-r-raw-2.0.0.tar.gz", paste0("out/", .shard), "out/earliest-r-summary.md"))
  expect_identical(got$versions, c("0.49", "1.0", "2.0.0"))
  # Each upload deletes the old file first, so the same run published twice doesn't send the shard again.
  got <- publish(out = measured_run("1.0"), release = there, artifacts = image, config = its_sum)
  expect_identical(got$status, 0L, info = got$log)
  expect_identical(got$uploads, "out/earliest-r-summary.md")
})

test_that("nothing is uploaded for another image, a shard that can't be read or is lost, a wrong release or a missing file", {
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
          release = stats::setNames(list("no database"), .shard))
  # Without the shard, this run's would hold 1.0 alone.
  refused("lacks cran-coverage-shard-earliest-r.db, but has results of other releases: earliest-r-raw-0.49.tar.gz earliest-r-raw-2.0.0.tar.gz",
          out = run, config = its_sum, release = measured_run(c("0.49", "1.0", "2.0.0"))[-(1:2)])
  refused("has rows of 3.0.0", out = measured_run(c("1.0", "3.0.0")), config = its_sum)
  refused("has no earliest-r.db", out = run[-1], config = its_sum)
  refused("earliest-r-raw-1.0.tar.gz", out = run[1:2], config = its_sum)
  there <- stats::setNames(list(earliest_r_run_db(c("0.49", "1.0"), run = "8")), .shard)
  refused("another image than 0.49 in the shard", out = measured_run("1.0", run = "9", image = "def"), config = its_sum, release = there)
  refused("newer run's rows of 1.0", out = run, config = its_sum, release = there)
})

test_that("nothing is published without R 3.0.0 measured the same way, and compared in all three shares", {
  refused <- function(fault, ...) {
    got <- publish(config = its_sum, ...)
    expect_identical(got$status, 1L, info = fault)
    expect_match(got$log, fault, all = FALSE)
    expect_length(got$uploads, 0L)
  }
  run <- measured_run("1.0")
  refused("didn't measure R 3.0.0", out = run[-2])
  refused("tests [+]5.0", out = run, published = function(d) transform(d, compiled_lines_covered = 28L))
  refused("no published figure to compare with for: examples, either", out = run,
          published = function(d) transform(d, compiled_examples_covered = NA_integer_, compiled_either_covered = NA_integer_))
})

test_that("published figures of compiled code change only as far as was accepted", {
  there <- stats::setNames(list(earliest_r_run_db(c("1.0", "1.1.1", "2.0.0"), function(d) transform(d, compiled_lines_covered = 25L), code = FALSE)), .shard)
  run <- measured_run(c("1.0", "1.1.1"))
  for (accepted in c("", "1.0=75")) {
    got <- publish(c(ACCEPTED = accepted), out = run, config = its_sum, release = there)
    expect_identical(got$status, 1L)
    expect_match(got$log, "would change published figures of compiled code: .*R 1.1.1 [(]tests from 62.5 to 75.0[)]", all = FALSE)
    expect_length(got$uploads, 0L)
  }
  got <- publish(c(ACCEPTED = "1.0=75, 1.1.1=75"), out = run, config = its_sum, release = there)
  expect_identical(got$status, 0L, info = got$log)
  expect_identical(got$versions, c("1.0", "1.1.1", "2.0.0"))
  # A name that is no release is a slip of the hand.
  got <- publish(c(ACCEPTED = "1.0=75 9.9=75"), out = run, config = its_sum, release = there)
  expect_match(got$log, "no release to accept changes of: 9.9", all = FALSE)
  # So is a name alone, and another share than the run has.
  expect_match(publish(c(ACCEPTED = "1.0 1.1.1"), out = run, config = its_sum, release = there)$log, 'accept_changes has "1.0 1.1.1"', all = FALSE)
  expect_match(publish(c(ACCEPTED = "1.0=70 1.1.1=75"), out = run, config = its_sum, release = there)$log, "and not the 70.0 that were accepted", all = FALSE)
  # What is to be typed to go on has them too.
  got <- publish(c(ACCEPTED = "1.0=75 1.1.1=75"), out = run, config = its_sum, release = there, break_upload = "raw/")
  expect_true('    gh workflow run earliest-r.yml -f from_run=7 -f publish=true -f accept_changes="1.0=75 1.1.1=75"' %in%
                earliest_step("publish", .say_step, c(ACCEPTED = "1.0=75 1.1.1=75"), after = got)$summary)
})

test_that("an earlier run is published only when it is one of this workflow, from here, that ended well", {
  from <- function(...) {
    run <- utils::modifyList(list(path = ".github/workflows/earliest-r.yml", head_repository = list(full_name = "a/b"), head_branch = "main",
                                  status = "completed", conclusion = "success"), list(...))
    earliest_step("publish", .from_step, run = jsonlite::toJSON(run, auto_unbox = TRUE))
  }
  expect_identical(from()$status, 0L)
  for (other in list(list(path = ".github/workflows/base-r.yml"), list(head_repository = list(full_name = "c/b")), list(head_branch = "r-code-before-3"),
                     list(conclusion = "failure"), list(status = "in_progress", conclusion = NA))) {
    got <- do.call(from, other)
    expect_identical(got$status, 1L, info = names(other)[1])
    expect_match(got$log, "run 7 can't be published", all = FALSE)
  }
  got <- earliest_step("publish", .from_step, c(MEASURED_BY = "../7"))
  expect_identical(got$status, 1L)
  # It is looked at before anything of it is read.
  steps <- workflow()$jobs$publish$steps
  at <- function(what) which(vapply(steps, what, NA))
  expect_lt(at(function(s) identical(s$name, .from_step)), at(function(s) startsWith(c(s$uses, "")[1], "actions/download-artifact")))
  expect_identical(steps[[at(function(s) identical(s$name, .from_step))]]$`if`, "inputs.from_run")
})

test_that("the shard is not touched when what its rows were made of can't be put up", {
  got <- publish(out = measured_run("1.0"), config = its_sum, break_upload = "raw/", release = stats::setNames(list(earliest_r_run_db("0.49")), .shard))
  expect_identical(got$status, 1L)
  expect_match(got$log, "could not put the releases' results on internal", all = FALSE)
  expect_identical(got$release, c(.shard_3, .shard))
  said <- earliest_step("publish", .say_step, after = got)
  expect_false(any(grepl("may be missing", said$log)))
  expect_true("    gh workflow run earliest-r.yml -f from_run=7 -f publish=true" %in% said$summary)
  # A run that both measured and published didn't end well, so only its own job can go on.
  expect_true("    gh run rerun 77 --failed" %in% earliest_step("publish", .say_step, c(MEASURED_BY = "77"), after = got)$summary)
})

test_that("a shard whose upload failed is kept with all its releases, and named with what puts it back", {
  there <- c(stats::setNames(list(earliest_r_run_db(c("0.49", "1.0"))), .shard), measured_run(c("0.49", "1.0"))[-(1:2)])
  got <- publish(out = measured_run("2.0.0"), release = there, config = its_sum, break_upload = "shard")
  expect_identical(got$status, 1L)
  expect_false(.shard %in% got$release)           # gh had deleted it
  steps <- workflow()$jobs$publish$steps
  keep <- Filter(function(s) identical(s$name, "Keep the shard"), steps)[[1]]
  expect_identical(earliest_r_versions(file.path(got$root, keep$with$path)), c("0.49", "1.0", "2.0.0"))
  said <- earliest_step("publish", .say_step, after = got)
  expect_match(said$log, paste0("^::error::", .shard, " may be missing from internal"), all = FALSE)
  artifact <- sub("${{ github.run_attempt }}", "2", keep$with$name, fixed = TRUE)
  for (text in list(said$log, said$summary)) {
    expect_true(paste("    gh run download 77 -n", artifact, "-D unsent") %in% text)
    expect_true(paste0("    gh release upload internal unsent/", .shard, " --clobber") %in% text)
  }
  # The same run published again finds the shard gone, and stops before it could make one without the others.
  again <- publish(out = measured_run("2.0.0"), release = c(there[-1], measured_run("2.0.0")[-(1:2)]), config = its_sum)
  expect_match(again$log, "has results of other releases", all = FALSE)
  # With all releases in the run it is made anew.
  expect_identical(publish(out = measured_run(c("0.49", "1.0")), release = there[-1], config = its_sum)$versions, c("0.49", "1.0"))
})

test_that("a shard that is not sent, as its rows could not be counted, makes the job fail", {
  there <- stats::setNames(list(earliest_r_run_db("1.0")), .shard)
  got <- publish(out = measured_run("2.0.0"), release = there, config = its_sum, no_count = TRUE)
  expect_match(got$log, "refusing to publish shard DB", all = FALSE)
  expect_identical(got$status, 1L)
  expect_identical(earliest_r_versions(file.path(got$root, "release", .shard)), "1.0")
  expect_false(any(grepl("may be missing", earliest_step("publish", .say_step, after = got)$log)))
})

test_that("a script that goes on after its step was cut off is ended with its gh, and the shard is named", {
  there <- stats::setNames(list(earliest_r_run_db("1.0")), .shard)
  running <- publish(out = measured_run("2.0.0"), release = there, config = its_sum, hold_upload = "shard", background = TRUE)
  gh <- file.path(running$root, "gh.pid")
  for (i in 1:600) if (file.exists(gh) && file.size(gh) > 0) break else Sys.sleep(0.1)
  ended <- earliest_step("publish", .end_step, after = running)
  expect_identical(ended$status, 0L, info = ended$log)
  # A process that has ended can stay listed as Z when nobody asks how it ended.
  state <- suppressWarnings(system2("ps", c("-o", "stat=", "-p", readLines(gh)), stdout = TRUE))
  expect_match(c("", state), "^(Z.*)?$")
  expect_false(running$process$is_alive())
  expect_match(earliest_step("publish", .say_step, after = running)$log, "may be missing from internal", all = FALSE)
  # And there is nothing to end when the script ended by itself, or never began.
  expect_identical(earliest_step("publish", .end_step, after = publish(out = measured_run("1.0"), config = its_sum))$status, 0L)
  expect_identical(earliest_step("publish", .end_step)$status, 0L)
})

test_that("the publish job runs beside no other that writes to the release, and has time left for what follows a step cut off", {
  w <- workflow()
  other <- function(file) yaml::read_yaml(test_path("..", "..", ".github", "workflows", file))
  expect_identical(w$jobs$publish$concurrency, list(group = "cran-coverage-update", "cancel-in-progress" = FALSE))
  for (same in list(other("update.yml"), other("base-r.yml")$jobs$publish, other("compiled-by-examples.yml")$jobs$publish)) {
    expect_identical(same$concurrency, w$jobs$publish$concurrency)
  }
  steps <- w$jobs$publish$steps
  at <- match(c(.put_step, .end_step, "Keep the shard", .say_step), vapply(steps, function(s) c(s$name, "")[1], ""))
  expect_identical(at, at[1] + 0:3)
  expect_identical(vapply(steps[at[-1]], `[[`, "", "if"), rep("failure() || cancelled()", 3))
  expect_lt(steps[[at[1]]]$`timeout-minutes`, w$jobs$publish$`timeout-minutes`)
})
