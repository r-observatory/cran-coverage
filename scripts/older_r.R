# Functions that releases of R before 4.0.0 don't have, or have with fewer arguments, as today's base R defines them.
# It is used twice, for the two that call them in the R that is measured: scripts/base_r_run.R reads it before the other
# scripts, and scripts/covr_for_older_r.R puts a copy in covr's R code. From R 4.0.0 on it defines nothing.

# unlink() has `expand` since R 4.0.0, and reads a name with a wildcard as a pattern before. No name that covr gives has one.
if (getRversion() < "4.0.0") {
  unlink <- function(x, recursive = FALSE, force = FALSE, expand = TRUE) base::unlink(x, recursive, force)
}

if (getRversion() < "3.5.0") {
  isFALSE <- function(x) is.logical(x) && length(x) == 1L && !is.na(x) && !x
}

if (getRversion() < "3.3.0") {
  startsWith <- function(x, prefix) {
    if (!length(x) || !length(prefix)) return(logical())
    substring(x, 1L, nchar(prefix)) == prefix
  }
  endsWith <- function(x, suffix) {
    if (!length(x) || !length(suffix)) return(logical())
    substring(x, nchar(x) - nchar(suffix) + 1L, nchar(x)) == suffix
  }
  # R's own also refuses an encoded surrogate and a byte past U+10FFFF, which iconv() can let through.
  validUTF8 <- function(x) is.na(x) | !is.na(iconv(x, "UTF-8", "UTF-8"))
}

if (getRversion() < "3.2.0") {
  dir.exists <- function(paths) file.info(paths)$isdir %in% TRUE
  file.size <- function(...) file.info(...)$size
  lengths <- function(x, use.names = TRUE) {
    n <- vapply(x, length, 1L, USE.NAMES = FALSE)
    if (use.names) names(n) <- names(x)
    n
  }
  trimws <- function(x, which = c("both", "left", "right")) {
    which <- match.arg(which)
    if (which != "right") x <- sub("^[ \t\r\n]+", "", x)
    if (which != "left") x <- sub("[ \t\r\n]+$", "", x)
    x
  }
  get0 <- function(x, envir = parent.frame(), mode = "any", inherits = TRUE, ifnotfound = NULL) {
    if (!exists(x, envir = envir, mode = mode, inherits = inherits)) return(ifnotfound)
    get(x, envir = envir, mode = mode, inherits = inherits)
  }
}

# is.na(NULL) gives a warning in these releases.
if (getRversion() < "3.1.0") {
  anyNA <- function(x) length(x) > 0L && any(is.na(x))
}
