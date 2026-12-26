# scripts/leg_release.sh: how a collect leg takes its work from a release and
# puts it back. gh is a stand-in here whose release is a folder. GH_BREAK holds
# "<subcommand> <times>": that subcommand fails that many times first, a
# download by leaving half a file, an upload after deleting the old asset.
leg <- function(code, release = list(), prior = NULL, break_gh = "", env = character(0)) {
  root <- tempfile("leg_")
  for (d in c("bin", "release", "out", "unsent")) dir.create(file.path(root, d), recursive = TRUE)
  file.symlink(file.path(.PIPELINE_ROOT, "scripts"), file.path(root, "scripts"))
  for (n in names(release)) {
    if (file.exists(release[[n]])) file.copy(release[[n]], file.path(root, "release", n))
    else writeLines(release[[n]], file.path(root, "release", n))
  }
  if (!is.null(prior)) file.copy(prior, file.path(root, "out", "cran-coverage.db"))
  writeLines(c("#!/usr/bin/env bash", "exit 0"), file.path(root, "bin", "sleep"))
  writeLines(c(
    "#!/usr/bin/env bash",
    "echo \"$*\" >> calls.log",
    "broken=0; read -r what times <<<\"${GH_BREAK:-none 0}\"",
    "if [ \"$2\" = \"$what\" ]; then",
    "  n=$(cat broken.n 2>/dev/null || echo 0); if [ \"$n\" -lt \"$times\" ]; then broken=1; echo $((n + 1)) > broken.n; fi",
    "fi",
    "if [ \"$1\" = api ]; then for f in release/*; do echo \"$(basename \"$f\") sha256:$(sha256sum < \"$f\" | cut -d' ' -f1)\"; done; exit 0; fi",
    "case \"$2\" in",
    "  view) [ $broken = 1 ] && exit 1",
    "    for f in release/*; do [ -e \"$f\" ] && jq -n --arg n \"$(basename \"$f\")\" --argjson s \"$(wc -c < \"$f\")\" '{name: $n, size: $s}'; done | jq -s '{assets: .}' | jq -r \"${7:-.}\" ;;",
    "  download) f=release/$5; [ -e \"$f\" ] || exit 1; mkdir -p \"$7\"",
    "    if [ $broken = 1 ]; then head -c 100 \"$f\" > \"$7/$5\"; else cp \"$f\" \"$7/$5\"; fi ;;",
    "  upload) shift 3; for f in \"$@\"; do [ \"$f\" = --clobber ] && continue",
    "      rm -f \"release/$(basename \"$f\")\"; [ $broken = 1 ] && [ \"$f\" = \"${@: -2:1}\" ] && exit 1; cp \"$f\" release/; done ;;",
    "esac"), file.path(root, "bin", "gh"))
  Sys.chmod(file.path(root, "bin", c("gh", "sleep")), "755")
  script <- file.path(root, "run.sh")
  writeLines(c("set -euo pipefail", "source scripts/leg_release.sh", code), script)
  out <- withr::with_dir(root, withr::with_envvar(
    c(PATH = paste(file.path(root, "bin"), Sys.getenv("PATH"), sep = ":"), GH_BREAK = break_gh,
      INTERNAL_TAG = "copy", GH_REPO = "o/r", SHARD_INDEX = "1", env),
    suppressWarnings(system2("bash", script, stdout = TRUE, stderr = "err.log"))))
  calls <- file.path(root, "calls.log")
  list(out = out, failed = !is.null(attr(out, "status")), root = root,
       calls = if (file.exists(calls)) readLines(calls) else character(0))
}
released_rows <- function(l) summary_row_count(file.path(l$root, "release", "cran-coverage-shard-1.db"))
shard_db <- function(n) cov_db(sprintf("p%03d", seq_len(n)), "1.0", "4.1.0")
fetch <- "json=$(gh release view copy --json assets); fetch_shard_db \"$json\""

test_that("a shard database that downloads short is fetched again", {
  l <- leg(fetch, list("cran-coverage-shard-1.db" = shard_db(30)), break_gh = "download 2")
  expect_identical(l$out, "30")
  expect_identical(summary_row_count(file.path(l$root, "out", "cran-coverage.db")), 30L)
})

test_that("a shard database that never downloads whole counts as no rows, and is not used", {
  l <- leg(fetch, list("cran-coverage-shard-1.db" = shard_db(30)), break_gh = "download 9")
  expect_identical(l$out, "0")
  expect_false(file.exists(file.path(l$root, "out", "cran-coverage.db")))
})

test_that("a release without this leg's shard database gives no rows and is not asked for it", {
  l <- leg(fetch, list("cran-coverage-shard-11.db" = shard_db(3)))
  expect_identical(l$out, "0")
  expect_false(any(grepl("download", l$calls)))
})

test_that("a leg knows when the release holds work of its own", {
  has <- function(...) {
    leg("json=$(gh release view copy --json assets); if has_prior_work \"$json\"; then echo yes; else echo no; fi",
        list(...))$out
  }
  expect_identical(has("cran-coverage-shard-1.db" = "x"), "yes")
  expect_identical(has("covr-raw-s1-a.tar.gz" = "x"), "yes")      # its database was lost
  expect_identical(has("cran-coverage-shard-11.db" = "x", "covr-raw-s11-a.tar.gz" = "x"), "no")
  expect_identical(has(), "no")
})

test_that("a command is tried again until it works, and no more than it may", {
  ok <- leg("with_retries 3 1 gh release view copy --json assets", break_gh = "view 2")
  expect_false(ok$failed)
  expect_length(ok$calls, 3L)
  no <- leg("with_retries 3 1 gh release view copy --json assets", break_gh = "view 9")
  expect_true(no$failed)
  expect_length(no$calls, 3L)
})

test_that("a shard database is published at most every ten minutes", {
  l <- leg(c("PRIOR_ROWS=0; SECONDS=1000", "publish_db", "publish_db", "publish_db now",
             "SECONDS=$((SECONDS + 601))", "publish_db", "echo failed=$db_failed"),
           prior = shard_db(5))
  expect_identical(sum(grepl("release upload", l$calls)), 3L)
  expect_identical(utils::tail(l$out, 1L), "failed=0")
  expect_identical(released_rows(l), 5L)
})

test_that("a database that could not be uploaded is tried again two minutes later", {
  l <- leg(c("PRIOR_ROWS=0; SECONDS=1000", "publish_db", "echo failed=$db_failed",
             "SECONDS=$((SECONDS + 60)); publish_db", "SECONDS=$((SECONDS + 61)); publish_db",
             "echo failed=$db_failed"),
           list("cran-coverage-shard-1.db" = shard_db(3)), prior = shard_db(5), break_gh = "upload 3")
  expect_identical(grep("^failed", l$out, value = TRUE), c("failed=1", "failed=0"))
  expect_identical(sum(grepl("release upload", l$calls)), 4L)
  expect_identical(released_rows(l), 5L)
})

test_that("a database with fewer rows than the leg started from is not published", {
  l <- leg(c("PRIOR_ROWS=30", "publish_db now", "echo failed=$db_failed"),
           list("cran-coverage-shard-1.db" = shard_db(30)), prior = shard_db(5))
  expect_identical(released_rows(l), 30L)
  expect_false(any(grepl("upload", l$calls)))
})

test_that("raw bundles go up in one command, and only the missing ones again", {
  files <- "for x in a b c; do echo $x > unsent/covr-raw-s1-$x.tar.gz; done"
  once <- leg(c(files, "upload_bundles unsent"))
  expect_identical(sum(grepl("release upload", once$calls)), 1L)
  expect_length(list.files(file.path(once$root, "unsent")), 0L)

  # The first try puts a and b up and fails on c.
  again <- leg(c(files, "upload_bundles unsent"), break_gh = "upload 1")
  up <- grep("release upload", again$calls, value = TRUE)
  expect_length(up, 2L)
  expect_false(grepl("s1-a|s1-b", up[2]))
  expect_length(list.files(file.path(again$root, "release")), 3L)
})

test_that("raw bundles that never go up are kept, and the leg is told", {
  l <- leg(c("echo a > unsent/covr-raw-s1-a.tar.gz", "upload_bundles unsent || echo failed"),
           break_gh = "upload 9")
  expect_identical(l$out, "failed")
  expect_identical(list.files(file.path(l$root, "unsent")), "covr-raw-s1-a.tar.gz")
})

test_that("the shard of each release of R is one the merge folds in, after CRAN's", {
  for (version in c("4.1.0", "4.5.3", "4.10.0")) {
    got <- leg('echo "$SHARD_ASSET"', env = c(SHARD_INDEX = paste0("base-r-", version)))
    expect_identical(got$out, sprintf("cran-coverage-shard-base-r-%s.db", version))
    expect_match(got$out, "^cran-coverage-shard-.*\\.db$")
    shards <- c(got$out, sprintf("cran-coverage-shard-%d.db", 0:7))
    expect_identical(tail(sort(shards, method = "radix"), 1), got$out)
  }
})

test_that("a shard has no name before its leg says which it is", {
  got <- leg('echo "$SHARD_ASSET"', env = c(SHARD_INDEX = NA))
  expect_true(got$failed)
  expect_length(got$out, 0L)
})

# The step of collect.yml that finds what a leg starts from. A leg without a shard database takes its
# part of the public one, and only where there never was one does it start from nothing.
first_state <- function(release) {
  l <- leg(workflow_script("Download this runner's prior state", "collect.yml"), release,
           env = c(PUBLIC_TAG = "current", SHARD_COUNT = "1", SHARD_INDEX = "0"))
  l$log <- readLines(file.path(l$root, "err.log"))
  rows <- file.path(l$root, "out", ".prior_rows")
  l$rows <- if (file.exists(rows)) readLines(rows) else NA_character_
  l
}

test_that("a leg without a shard database starts from the public one", {
  # It takes the rows of the covr that is installed.
  public <- cov_db(sprintf("p%03d", 1:30), "1.0", as.character(utils::packageVersion("covr")))
  expect_identical(first_state(list("cran-coverage.db" = public, "manifest.json" = "{}"))$rows, "30")
  expect_identical(first_state(list())$rows, "0")
})

test_that("a leg without a shard database does not start from nothing while the public one is gone", {
  for (left in list(list(), list("incoming-cran-coverage.db.0123456789abcdef.part" = "whole"))) {
    l <- first_state(c(list("manifest.json" = "{}"), left))
    expect_true(l$failed)
    expect_identical(l$rows, NA_character_)
    expect_match(c(l$out, l$log), "::error::'current' has had a cran-coverage.db and lacks it now",
                 fixed = TRUE, all = FALSE)
  }
  # With a shard database of its own a leg does not need it.
  own <- list("manifest.json" = "{}", "cran-coverage-shard-0.db" = shard_db(3))
  expect_identical(first_state(own)$rows, "3")
})
