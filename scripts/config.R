# Pipeline-wide constants for the coverage stream.

SHARD_SIZE        <- 10L                 # units per shard; kept small so each shard finishes
                                         # and uploads well inside the job timeout, making
                                         # progress durable even when heavy packages are slow
DB_FILENAME       <- "cran-coverage.db"
PER_UNIT_TIMEOUT_S <- 1800L              # 30 min hard cap per covr pass; covr
                                         # instrumentation plus NOT_CRAN tests
                                         # make heavy suites (e.g. renv) exceed
                                         # 20 min
COVERAGE_SEED     <- 20260704L
COVR_TYPES        <- c("tests", "examples", "vignettes")

# Bounded retry of transient failures. A package that fails for a transient
# reason (a mid-run shared-object replacement -> covr_error, a one-off
# timeout, a flaky dependency install -> build_fail) is re-attempted on
# later runs, up to MAX_ATTEMPTS total, instead of being permanently skipped
# on its first failure. Genuinely-broken packages perma-skip once they hit
# the cap so the budget is not burned re-failing them forever. no_tests,
# test_error, and ok are terminal outcomes and are never re-attempted.
MAX_ATTEMPTS      <- 3L
RETRYABLE_STATUS  <- c("build_fail", "covr_error", "timeout")
# A "dependency not available" build failure is usually transient (a package
# index blip), so it stays retryable past MAX_ATTEMPTS. But some are permanent
# (a dependency on neither CRAN nor Bioconductor, or archived from them, is never
# in the index), so bound the transient retries too instead of cycling such a
# package forever. Higher than MAX_ATTEMPTS so genuinely-recoverable packages
# get the extra tries they need.
TRANSIENT_MAX_ATTEMPTS <- 6L

# Rows of data/requeue/requeue.tsv each collect leg re-measures per run, ahead
# of normal work. At ~85s a row, 30 add ~45 minutes to a leg, whose normal
# work usually takes under 30 of its 300 budgeted minutes.
REQUEUE_PER_RUN <- 30L
# Failed re-measures of one queued row before it is no longer tried. Kept apart
# from the attempts column, which a re-measure never changes.
REQUEUE_MAX_ATTEMPTS <- 3L

# Platform key for resolving a package's SystemRequirements to apt packages.
# Hardcoded because the collect container is pinned to rocker/r2u:noble
# (Ubuntu 24.04); revisit if the base image changes.
SYSREQS_PLATFORM  <- "ubuntu-24.04"

# Where to install R package dependencies from. "r2u" (default) uses the rolling
# rocker/r2u apt binaries via bspm. "ppm" pins install.packages to a dated Posit
# PPM Ubuntu-noble binary snapshot, so dependency binaries always match the
# running R and never drift out of ABI with it (the rolling-image failure mode).
# Env-overridable so a run can pick a source without a code change.
PACKAGE_SOURCE    <- Sys.getenv("PACKAGE_SOURCE", "r2u")
# Dated PPM snapshot ("YYYY-MM-DD" or "latest"); only used when PACKAGE_SOURCE=ppm.
PPM_SNAPSHOT      <- Sys.getenv("PPM_SNAPSHOT", "latest")

# The day each Bioconductor release came out, newest last, from release_dates in
# https://bioconductor.org/config.yaml. Over 500 CRAN packages need something
# from Bioconductor, and PPM keeps it by release, so a snapshot date has to be
# turned into one. Add a line when moving a snapshot past a new release.
BIOC_RELEASES     <- c("3.22" = "2025-10-30", "3.23" = "2026-04-29",
                       "3.24" = "2026-11-26")

#' The Bioconductor release that was current on the day of a PPM snapshot.
#'
#' @param snapshot "YYYY-MM-DD" or "latest".
#' @return The release, e.g. "3.24".
bioc_version <- function(snapshot = PPM_SNAPSHOT) {
  out <- if (identical(snapshot, "latest")) BIOC_RELEASES else
    BIOC_RELEASES[as.Date(BIOC_RELEASES) <= as.Date(snapshot)]
  if (!length(out)) stop("no Bioconductor release known for snapshot ", snapshot)
  names(out)[length(out)]
}

#' Major version of covr. Figures from two of them do not compare, so a runner
#' never resumes from another's rows (see subset_partition). Rows written before
#' covr_version was recorded everywhere are covr 3's.
#'
#' @param version covr version(s): the installed one, or a covr_version column.
#' @return Integer vector, one major version each.
covr_major <- function(version = utils::packageVersion("covr")) {
  v <- as.character(version)
  v[is.na(v) | !nzchar(v)] <- "3"
  as.integer(sub("[^0-9].*$", "", v))
}

# R's own packages, whose coverage is measured from R's sources (scripts/base_r.R): covr's
# base_r_packages() and datasets, which has data and no code, written out.
BASE_R_PACKAGES <- c("base", "compiler", "datasets", "graphics", "grDevices", "grid", "methods",
                     "parallel", "splines", "stats", "stats4", "tcltk", "tools", "utils")
# The folders of R's sources whose compiled code is base's: the interpreter, its maths and its
# platform code. Compiled code elsewhere outside a package folder belongs to no package.
BASE_R_CORE_DIRS <- c("src/main", "src/nmath", "src/appl", "src/unix")

# The earliest releases of R, which scripts/earliest_r.sh, scripts/r_code.R and scripts/earliest_r.R measure without covr.
# Named as R's own list of releases names them (r-hub's API), which has no .0 at the end up to 1.4. That list lacks
# 0.60.1, which CRAN has. CRAN has no source of a release before 0.49.
EARLIEST_R_RELEASES <- c(
  "0.49", "0.50-a1", "0.50-a4", "0.60", "0.60.1", "0.61", "0.61.1", "0.61.2", "0.61.3", "0.62", "0.62.1", "0.62.2",
  "0.62.3", "0.62.4", "0.63", "0.63.1", "0.63.2", "0.63.3", "0.64", "0.64.1", "0.64.2", "0.65", "0.65.1", "0.90",
  "0.90.1", "0.99", "1.0", "1.0.1", "1.1", "1.1.1", "1.2", "1.2.1", "1.2.2", "1.2.3", "1.3", "1.3.1", "1.4", "1.4.1",
  "1.5.0", "1.5.1", "1.6.0", "1.6.1", "1.6.2", "1.7.0", "1.7.1", "1.8.0", "1.8.1", "1.9.0", "1.9.1", "2.0.0", "2.0.1",
  "2.1.0", "2.1.1", "2.2.0", "2.2.1", "2.3.0", "2.3.1", "2.4.0", "2.4.1", "2.5.0", "2.5.1", "2.6.0", "2.6.1", "2.6.2",
  "2.7.0", "2.7.1", "2.7.2", "2.8.0", "2.8.1", "2.9.0", "2.9.1", "2.9.2", "2.10.0", "2.10.1", "2.11.0", "2.11.1",
  "2.12.0", "2.12.1", "2.12.2", "2.13.0", "2.13.1", "2.13.2", "2.14.0", "2.14.1", "2.14.2", "2.15.0", "2.15.1",
  "2.15.2", "2.15.3")
# Debian 5 of 2009, for 64-bit, the system they are built in (scripts/earliest_r_image.sh), and the sum of the file that
# holds it with what was installed in it, earliest-r-image.tar.zst on the internal release. Every release must be measured
# in the same image, or its figures can differ by the compiler alone. Empty: no image has been kept yet.
EARLIEST_R_BASE_IMAGE <- "debian/eol@sha256:3edc0f79ae379a67d37dc007daa3e45ebf3b3b29d9d128d4b50f60de22ef6549"
EARLIEST_R_IMAGE_SHA256 <- "e29af8a0c4d3b028518c6bf79370f7b3da3baf97f58c7369a7da464ec79074b6"
# R 3.0.0 is measured the same way too, as a check against its published figures. Its rows are never published.
EARLIEST_R_CHECK <- "3.0.0"
# From this release on the compiled code isn't measured again: its published figures stay, and what they were made of is
# taken from the internal release. Before it R has a fixed memory, and gets more of it than in the first run.
EARLIEST_R_KEPT <- "1.2.0"
# Packages that came with these releases and that R no longer has. Their code went into stats in R 1.9.0, but for lqs,
# which went to MASS, and mle, which became stats4.
EARLIEST_R_GONE <- c("ctest", "eda", "lqs", "mle", "modreg", "mva", "nls", "stepfun", "ts")
# Folders that hold what is in BASE_R_CORE_DIRS now: src/applc in 0.49, src/appl.c from 0.50 to 0.61.3, src/math up to
# 0.61.3, and src/graphics up to 0.62.4.
EARLIEST_R_CORE_DIRS <- c("src/math", "src/applc", "src/appl.c", "src/graphics")
# Packages of which neither R's examples nor R's tests run a line in these releases, and why: of their compiled code, or of
# their R code. Any other package like that stops a run, as its code may only have failed to load.
EARLIEST_R_NOT_RUN <- data.frame(
  code = c("compiled", "compiled", "R", "R", "R", rep("R", 7)),
  package = c("mva", "eda", "mva", "eda", "stepfun", "ctest", "lqs", "mle", "modreg", "mva", "nls", "stepfun"),
  first = c("0.49", "0.49", "0.49", "0.49", "0.60", rep("1.9.0", 7)),
  last = c("0.61.3", "0.50-a1", "0.61.3", "0.50-a1", "0.62.4", rep("1.9.1", 7)),
  why = c(rep("up to 0.62.4 R runs the examples of base's help pages alone, and none of them uses it", 5),
          rep("it is empty but for a few lines that say where its code went", 7)), stringsAsFactors = FALSE)
# R's tests of which R leaves out a part in these releases, with exit code 0, so that make takes them for passed. The run's
# summary names them, and any other one that a run finds. The README says the same of them.
EARLIEST_R_CUT_SHORT <- data.frame(
  release = c("0.90", "0.90.1"), test = "no-segfault",
  why = paste("it calls each function with nothing, with `NULL` and the like, and `read.fwf(NULL, NULL)` starts a Perl script without a file,",
              "which reads nearly all of the rest of the test as its own input. So the functions of base that come after it in the alphabet, and those of all other",
              "packages, are not called. R 0.99 leaves `read.fwf` out of this test"), stringsAsFactors = FALSE)
# Functions that are in the source and that a package drops or replaces while R is built, so that covr doesn't count them
# either. Any other ones with more than a hundredth of a package's lines stop a run.
EARLIEST_R_ONLY_IN_SOURCE <- list(
  methods = c(".addBasicGeneric", ".classEnv", ".extendsForS3", ".ff", ".isPrototype", ".mergeClassDefSlots", ".methodPackageSlots", ".addToMetaTable",
              ".onLoad", "...onLoad", ".requirePackage", "asMethodDefinition", "classGeneratorFunction", "makeGeneric", "newClassRepresentation",
              "possibleExtends"))
