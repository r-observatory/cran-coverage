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
