# scripts/next_run.sh decides, from what each leg reported, whether the covr 4
# copy starts another run. processed and remaining give one number per leg that
# reported.
next_run <- function(processed, remaining, legs = 8L) {
  d <- tempfile("reports_"); dir.create(d); on.exit(unlink(d, recursive = TRUE))
  for (i in seq_along(processed)) {
    r <- file.path(d, paste0("leg-report-", i - 1L)); dir.create(r)
    writeLines(sprintf('{"index":%d,"processed":%d,"remaining":%d}', i - 1L,
                       as.integer(processed[i]), as.integer(remaining[i])),
               file.path(r, "leg-report.json"))
  }
  out <- suppressWarnings(system2("bash",
    c(file.path(.PIPELINE_ROOT, "scripts", "next_run.sh"), d, legs), stdout = TRUE))
  list(word = out[1], failed = !is.null(attr(out, "status")))
}

test_that("the chain goes on while there is work and something was done", {
  expect_identical(next_run(rep(5, 8), rep(9, 8)), list(word = "go", failed = FALSE))
  expect_identical(next_run(c(5, rep(0, 7)), c(9, rep(0, 7)))$word, "go")   # one leg left
})

test_that("a leg that died without reporting may have work left", {
  expect_identical(next_run(rep(5, 7), rep(0, 7)), list(word = "go", failed = FALSE))
})

test_that("it ends when every leg has nothing left", {
  expect_identical(next_run(rep(0, 8), rep(0, 8)), list(word = "done", failed = FALSE))
  expect_identical(next_run(rep(5, 8), rep(0, 8))$word, "done")
})

test_that("it stops in red when no leg did anything", {
  expect_identical(next_run(rep(0, 8), rep(9, 8)), list(word = "stuck", failed = TRUE))
  expect_identical(next_run(integer(0), integer(0)), list(word = "stuck", failed = TRUE))
  expect_identical(next_run(rep(0, 7), rep(0, 7)), list(word = "stuck", failed = TRUE))
})
