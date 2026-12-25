# What a step of base-r.yml asks about the release of R it measures, in R_VERSION. Sourced by those steps before they turn
# bash's -e off, so that a step doesn't go on without it; tested by tests/testthat/test-base-r-workflow.R.

# older_than <release>: is R_VERSION a release before that one? By their numbers: 3.2.10 is not before 3.2.5.
older_than() {
  : "${R_VERSION:?is not set}"
  ! printf '%s\n' "$1" "$R_VERSION" | sort -V -C
}
