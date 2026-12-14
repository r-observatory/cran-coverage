# Where dependencies are installed from: the dated CRAN snapshot, and the
# Bioconductor release that was current on that date.

test_that("bioc_version gives the release that was current at the snapshot", {
  expect_identical(bioc_version("2026-07-01"), "3.23")
  expect_identical(bioc_version("2026-11-25"), "3.23")
  expect_identical(bioc_version("2026-11-26"), "3.24")
  expect_identical(bioc_version("2026-12-12"), "3.24")
  expect_identical(bioc_version("latest"), "3.24")
})

test_that("bioc_version refuses a snapshot older than the releases it knows", {
  expect_error(bioc_version("2020-01-01"), "Bioconductor")
})

test_that("ppm_repos offers Bioconductor beside CRAN, from the same snapshot", {
  repos <- ppm_repos("2026-12-12")
  expect_identical(repos[["PPM"]], ppm_url("2026-12-12"))
  base <- "https://packagemanager.posit.co/bioconductor/__linux__/noble/2026-12-12/packages/3.24/"
  # The annotation packages too: GenomicRanges and its kin need GenomeInfoDbData.
  expect_setequal(unname(repos[names(repos) != "PPM"]),
                  paste0(base, c("bioc", "data/annotation", "data/experiment")))
})

test_that("use_ppm_source installs from every one of them", {
  old <- options("repos", "HTTPUserAgent", "bspm.MASTER")
  on.exit(options(old), add = TRUE)
  expect_identical(use_ppm_source("2026-12-12"), ppm_url("2026-12-12"))
  expect_identical(getOption("repos"), ppm_repos("2026-12-12"))
})

test_that(".ppm_db reads the system requirements of every repository's packages", {
  repo <- function(pkg, needs) {
    dir <- tempfile("repo_")
    contrib <- file.path(dir, "src", "contrib")
    dir.create(contrib, recursive = TRUE)
    writeLines(c(paste("Package:", pkg), "Version: 1.0",
                 paste("SystemRequirements:", needs)),
               file.path(contrib, "PACKAGES"))
    paste0("file://", normalizePath(dir))
  }
  saved <- .PPM_DB$db
  .PPM_DB$db <- NULL
  on.exit(.PPM_DB$db <- saved, add = TRUE)
  db <- .ppm_db(c(PPM = repo("oncran", "libxml2"), BioCsoft = repo("onbioc", "GNU make")))
  expect_identical(db[c("oncran", "onbioc"), "SystemRequirements"],
                   c(oncran = "libxml2", onbioc = "GNU make"))
})
