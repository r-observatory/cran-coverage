# How update.yml's merge job puts the public database and its manifest on the release. The steps run
# as GitHub runs them, against stand-ins for the two releases.

.versions <- function(path) from_db(path, "SELECT version FROM coverage_summary ORDER BY version")$version

test_that("the merged database takes the place of the published one", {
  got <- publish_coverage(cov_db("a", "2.0", "4.1.0"), cov_db("a", "1.0", "3.6.5"), public = list("manifest.json" = "{}"))
  expect_identical(got$status, 0L)
  expect_identical(uploads(got$gh$calls()), "cran-coverage.db")
  expect_setequal(got$gh$names(), c("cran-coverage.db", "manifest.json"))
  expect_identical(.versions(got$db), c("1.0", "2.0"))
  expect_equal(got$gh$text("manifest.json"), "{}")
})

test_that("the next merge publishes the rows of covr 3 without a count of compiled code that nobody made", {
  prior <- shard_with(data.frame(package = "a", version = "1.0", covr_status = "test_error", covr_version = "3.6.5",
                                 line_pct = 40, compiled_lines_total = 0L, compiled_lines_covered = 0L))
  got <- publish_coverage(cov_db("a", "2.0", "4.1.0"), prior)
  expect_identical(got$status, 0L)
  expect_match(got$log, "merged rows: 2 (prior canonical: 1)", fixed = TRUE, all = FALSE)
  old <- from_db(got$db, "SELECT * FROM coverage_summary WHERE version = '1.0'")
  expect_equal(old$line_pct, 40)
  expect_identical(old$compiled_lines_total, NA_integer_)
  expect_identical(old$compiled_lines_covered, NA_integer_)
})

test_that("an upload that fails leaves the published database on the release and fails the job", {
  got <- publish_coverage(cov_db("a", "2.0", "4.1.0"), cov_db("a", "1.0", "3.6.5"), fail = "upload")
  expect_identical(got$status, 1L)
  expect_identical(got$gh$names(), "cran-coverage.db")
  expect_identical(.versions(got$db), "1.0")
})

# The shards hold nothing of what covr 3 measured: a merge that starts without the published database
# gives one that lacks those rows.
test_that("a published database that is gone from the release is never replaced by the shards alone", {
  for (public in list(list("manifest.json" = "{}"),
                      c(list("manifest.json" = "{}"), leftover("cran-coverage.db", "the whole database")))) {
    got <- publish_coverage(cov_db("a", "2.0", "4.1.0"), public = public)
    expect_identical(got$status, 1L)
    expect_setequal(got$gh$names(), names(public))
    expect_length(uploads(got$gh$calls()), 0L)
    expect_match(got$log, "::error::'current' has had a cran-coverage.db and lacks it now", fixed = TRUE, all = FALSE)
    expect_match(got$log, "covr 3 are also in the shard databases on the 'internal' release", fixed = TRUE, all = FALSE)
  }
})

# The merge step above is the second net: the step before it has put the file in place.
test_that("a database left under its temporary name is back before the merge reads the release", {
  jobs <- yaml::read_yaml(test_path("..", "..", ".github", "workflows", "update.yml"))$jobs
  runs <- lapply(jobs, function(j) vapply(j$steps, function(s) if (is.null(s$run)) "" else s$run, ""))
  # The legs write to the internal release side by side, so only the public one gets this.
  finish <- which(runs$merge == "Rscript scripts/publish.R --finish \"$PUBLIC_TAG\"")
  expect_equal(finish, grep("merge_shards", runs$merge) - 1L)
  # In a job before the collection a passing failure would cost five hours of measuring.
  expect_false(any(grepl("publish.R", unlist(runs[names(runs) != "merge"]), fixed = TRUE)))

  whole <- cov_db("a", "1.0", "3.6.5")
  left <- leftover("cran-coverage.db", "")
  names(left) <- sprintf("incoming-cran-coverage.db.%s.part", substr(file_sha256(whole), 1, 16))
  left[[1]] <- whole
  gh <- local_fake_gh(c(list("manifest.json" = "{}"), left))
  step <- jobs$merge$steps[[finish]]$name
  expect_identical(withr::with_envvar(c(PUBLIC_TAG = "current"), run_step(step, local_checkout()))$status, 0L)
  expect_setequal(gh$names(), c("cran-coverage.db", "manifest.json"))
  expect_identical(.versions(gh$path("cran-coverage.db")), "1.0")
})

test_that("a release that never had a database gets its first one", {
  got <- publish_coverage(cov_db("a", "2.0", "4.1.0"))
  expect_identical(got$status, 0L)
  expect_identical(got$gh$names(), "cran-coverage.db")
  expect_identical(.versions(got$db), "2.0")
})

# The summary step, whose R code asks CRAN for its packages: here it only leaves what that code writes.
.summary_step <- function(gh, env = parent.frame()) {
  root <- local_checkout(env = env)
  file.create(file.path(root, "out-cran-coverage.db"))
  dir.create(file.path(root, "bin"))
  writeLines(c("#!/usr/bin/env bash",
               "if [ \"$1\" = -e ]; then echo notes > notes.md; printf new > manifest.json; exit 0; fi",
               sprintf("exec '%s' \"$@\"", file.path(R.home("bin"), "Rscript"))), file.path(root, "bin", "Rscript"))
  Sys.chmod(file.path(root, "bin", "Rscript"), "755")
  withr::with_envvar(c(PUBLIC_TAG = "current"), withr::with_path(
    file.path(root, "bin"), action = "prefix", run_step("Publish collection summary", root)))
}

test_that("the manifest goes up as the database does, and a failure shows", {
  old <- list("cran-coverage.db" = "the database", "manifest.json" = "old")
  gh <- local_fake_gh(old)
  expect_identical(.summary_step(gh)$status, 0L)
  expect_identical(uploads(gh$calls()), "manifest.json")
  expect_length(grep("^release edit current --notes-file notes.md", gh$calls()), 1L)
  expect_equal(gh$text("manifest.json"), "new")

  gh <- local_fake_gh(old, fail = "upload")
  expect_gt(.summary_step(gh)$status, 0L)
  expect_equal(gh$text("manifest.json"), "old")
})

test_that("the notes and the manifest are left alone when the database did not go up", {
  steps <- yaml::read_yaml(test_path("..", "..", ".github", "workflows", "update.yml"))$jobs$merge$steps
  names <- vapply(steps, function(s) if (is.null(s$name)) "" else s$name, "")
  at <- match(c("Merge shard databases and publish the canonical database", "Publish collection summary"), names)
  expect_equal(diff(at), 1L)
  # Without a condition of its own a step runs only when the ones before it went well.
  expect_null(steps[[at[2]]][["if"]])
})
