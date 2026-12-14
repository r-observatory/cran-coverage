test_that("covr_major reads the major version and takes a missing one as covr 3", {
  expect_identical(covr_major(c("3.6.5", "4.1.0", NA, "")), c(3L, 4L, 3L, 3L))
  expect_identical(covr_major(), as.integer(unclass(packageVersion("covr"))[[1]][1]))
})

test_that("the covr these scripts are written for is installed", {
  # covr 3 has no allow_failures, and counts differently.
  expect_gte(covr_major(), 4L)
})
