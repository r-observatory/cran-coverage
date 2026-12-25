# What scripts/coverage.R and scripts/base_r.R take from base R that older releases don't have or do otherwise. Read by
# scripts/base_r_run.R, which runs in the R that is measured.
if (getRversion() < "4.0.0") options(stringsAsFactors = FALSE)
if (getRversion() < "3.3.0") {
  startsWith <- function(x, prefix) substring(x, 1L, nchar(prefix)) == prefix
  validUTF8 <- function(x) !is.na(iconv(x, "UTF-8", "UTF-8"))
}
if (getRversion() < "3.2.0") {
  dir.exists <- function(paths) { is <- file.info(paths)$isdir; !is.na(is) & is }
  file.size <- function(...) file.info(...)$size
  lengths <- function(x, use.names = TRUE) vapply(x, length, 1L, USE.NAMES = use.names)
  trimws <- function(x) sub("[ \t\r\n]+$", "", sub("^[ \t\r\n]+", "", x))
}
