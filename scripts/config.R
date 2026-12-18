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
