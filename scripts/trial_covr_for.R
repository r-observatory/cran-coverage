# Trial: covr and what it needs, for a release of R older than covr asks for. Run by the image's own R, which can
# download over https: Rscript trial_covr_for.R <R version> <folder>. Writes the unpacked sources, covr's patched, and
# order.txt, the order to install them in.
a <- commandArgs(TRUE); r <- numeric_version(a[1]); to <- a[2]; dir.create(to, recursive = TRUE, showWarnings = FALSE)
snapshots <- c("2026-12-12", "2024-06-03", "2023-01-03", "2022-01-04", "2021-06-01", "2020-06-01", "2019-06-03", "2018-06-01")
repos <- sprintf("https://packagemanager.posit.co/cran/%s", snapshots)
known <- lapply(repos, function(u) available.packages(contriburl = contrib.url(u, "source"), filters = list()))
base <- c("R", rownames(installed.packages(priority = "base")))
needs <- function(row, fields = c("Depends", "Imports", "LinkingTo")) {
  x <- unlist(strsplit(paste(na.omit(row[fields]), collapse = ","), ",")); x <- trimws(gsub("\\s+", " ", x)); x[nzchar(x)] }
r_needed <- function(row) { x <- grep("^R ?\\(", needs(row, "Depends"), value = TRUE)
  if (length(x)) max(numeric_version(sub(".*>=? ?([0-9.]+).*", "\\1", x))) else numeric_version("0.0") }
order <- character(); from <- character()
# covr writes its messages with cli, and asks rlang two things. Neither runs in R before 3.2.0, so there small packages
# of the same name have the functions covr calls.
if (r < "3.2.0") {
  # covr uses digest for packages and reports, not for R itself, and its C code does not load in R 3.0.
  if (r < "3.1.0") later <- function() {
    stand_in("digest", "0.6.15", "digest <- function(...) stop(\"digest is a stand-in\")")
    stand_in("yaml", "2.3.0", "read_yaml <- function(...) stop(\"yaml is a stand-in\")")
  } else later <- function() NULL
  stand_in <- function(pkg, version, code) { d <- file.path(to, pkg); dir.create(file.path(d, "R"), recursive = TRUE)
    writeLines(c(paste("Package:", pkg), paste("Version:", version), "Title: Stand-In", "Description: Stand-in.", "Author: x",
                 "Maintainer: x <x@example.org>", "License: GPL-2", "Depends: R (>= 3.0.0)"), file.path(d, "DESCRIPTION"))
    writeLines('exportPattern("^[a-z]")', file.path(d, "NAMESPACE")); writeLines(code, file.path(d, "R", "code.R"))
    order <<- c(order, pkg); from <<- c(from, paste(pkg, "stand-in")) }
  same <- "function(message, ...) paste(unlist(message), collapse = \"\\n\")"
  stand_in("cli", "3.1.0", c(paste(c("format_message", "format_error", "format_warning", "format_inline", "pluralize"), "<-", same),
    paste(c("style_bold", "col_yellow", "col_red", "col_green"), "<- function(...) paste0(...)"),
    "make_ansi_style <- function(...) function(...) paste0(...)"))
  stand_in("rlang", "0.3.4", c("is_interactive <- function() interactive()",
    "check_installed <- function(pkg, ...) if (!requireNamespace(pkg, quietly = TRUE)) stop(pkg, \" is not installed\")"))
  later()
}
take <- function(pkg) {
  if (pkg %in% order) return(invisible())
  has <- Filter(function(i) pkg %in% rownames(known[[i]]), seq_along(known))
  asks <- lapply(has, function(i) r_needed(known[[i]][pkg, ]))
  fits <- vapply(asks, function(x) pkg == "covr" || x <= r, NA)
  # Where none fits, the newest of those that ask for the least, with the question taken out.
  least <- Reduce(function(x, y) if (y < x) y else x, asks)
  for (i in if (any(fits)) has[fits] else has[vapply(asks, function(x) x == least, NA)]) {
    row <- known[[i]][pkg, ]
    deps <- sub(" ?\\(.*", "", needs(row)); if (pkg == "covr") deps <- setdiff(deps, c("httr2", "curl"))
    for (d in setdiff(deps, base)) take(d)
    order <<- c(order, pkg); from <<- c(from, sprintf("%s %s from %s", pkg, row["Version"], snapshots[i]))
    f <- download.packages(pkg, to, available = known[[i]], contriburl = contrib.url(repos[i], "source"), type = "source", quiet = TRUE)[1, 2]
    untar(f, exdir = to); unlink(f)
    if (!any(fits)) { g <- file.path(to, pkg, "DESCRIPTION"); l <- readLines(g)
      writeLines(sub("R \\(>= ?[0-9.]+\\)", "R (>= 3.0.0)", l), g); from[length(from)] <<- paste0(tail(from, 1), ", R requirement lifted") }
    return(invisible())
  }
  stop("no snapshot has a ", pkg, " for R ", r)
}
take("covr")
d <- file.path(to, "covr", "DESCRIPTION"); x <- read.dcf(d, keep.white = "Authors@R")
x[, "Depends"] <- "methods, R (>= 3.0.0)"
x[, "Imports"] <- "cli, digest, grDevices, jsonlite, rex, rlang, stats, sys, utils, withr, yaml"
x <- x[, setdiff(colnames(x), c("Suggests", "VignetteBuilder", "MD5sum", "Collate")), drop = FALSE]; write.dcf(x, d, keep.white = "Authors@R")
unlink(file.path(to, "covr", c("vignettes", "build", "tests", "MD5")), recursive = TRUE)
writeLines(c("# What covr takes from base that older releases of R don't have.",
  'if (getRversion() < "4.0.0") unlink <- function(x, recursive = FALSE, force = FALSE, expand = TRUE) base::unlink(x, recursive, force)',
  'if (getRversion() < "3.5.0") isFALSE <- function(x) is.logical(x) && length(x) == 1L && !is.na(x) && !x',
  'if (getRversion() < "3.3.0") { startsWith <- function(x, prefix) substring(x, 1L, nchar(prefix)) == prefix',
  '  endsWith <- function(x, suffix) substring(x, nchar(x) - nchar(suffix) + 1L, nchar(x)) == suffix }',
  'if (getRversion() < "3.2.0") { dir.exists <- function(paths) { i <- file.info(paths)$isdir; !is.na(i) & i }',
  '  file.size <- function(...) file.info(...)$size',
  '  lengths <- function(x, use.names = TRUE) vapply(x, length, 1L, USE.NAMES = use.names)',
  '  trimws <- function(x, which = c("both", "left", "right")) { which <- match.arg(which)',
  '    if (which != "right") x <- sub("^[ \\t\\r\\n]+", "", x); if (which != "left") x <- sub("[ \\t\\r\\n]+$", "", x); x }',
  '  get0 <- function(x, envir = pos.to.env(-1L), mode = "any", inherits = TRUE, ifnotfound = NULL)',
  '    if (exists(x, envir = envir, mode = mode, inherits = inherits)) get(x, envir = envir, mode = mode, inherits = inherits) else ifnotfound }',
  'if (getRversion() < "3.1.0") anyNA <- function(x, recursive = FALSE) any(is.na(x))'), file.path(to, "covr", "R", "aaa-older-r.R"))
if (r < "3.2.0") { f <- file.path(to, "covr", "R", "base_r.R"); l <- readLines(f)
  l <- sub("if (!dir.exists(dir)) dir.create", "if (!file.exists(dir)) dir.create", l, fixed = TRUE); writeLines(l, f) }
# Before R 3.1.0, list() and mget() copy the functions put in them, and covr changes functions in place: its record of a
# function is an environment there, and the addresses are asked of the functions themselves.
if (r < "3.1.0") {
  change <- function(file, from, to_) { f <- file.path(to, "covr", "R", file); l <- paste(readLines(f), collapse = "\n")
    stopifnot(length(gregexpr(from, l, fixed = TRUE)[[1L]]) == 1L, grepl(from, l, fixed = TRUE)); writeLines(sub(from, to_, l, fixed = TRUE), f) }
  change("replace.R", "    list(\n      env = env,", "    record(\n      env = env,")
  change("base_r.R", "vcapply(mget(names[skip], envir = env), address)", "vcapply(names[skip], function(name) address(env[[name]]))")
  cat("record <- function(env, name, orig_value, target_value, new_value) {",
      "  force(env); force(name); force(orig_value); force(target_value); force(new_value); environment()", "}",
      file = file.path(to, "covr", "R", "aaa-older-r.R"), sep = "\n", append = TRUE)
}
# The loader script of base has other words where it reads an environment, up to R 4.0.0 at least.
f <- file.path(to, "covr", "R", "base_r.R"); l <- readLines(f); i <- grep('key_line <- grep("key <- env[[n]]", lines, fixed = TRUE)', l, fixed = TRUE)
stopifnot(length(i) == 1L)
l[i] <- '  key_line <- grep("^ *key <- (env\\\\[\\\\[n\\\\]\\\\]|getFromFrame\\\\(n, env\\\\)) *$", lines)'; writeLines(l, f)
# R 3.3.0 has the first SHALLOW_DUPLICATE_ATTRIB().
f <- file.path(to, "covr", "src", "reassign.c"); l <- readLines(f); i <- grep("#include <Rversion.h>", l, fixed = TRUE); stopifnot(length(i) == 1L)
writeLines(append(l, c("#if R_VERSION < R_Version(3, 3, 0)", "#define SHALLOW_DUPLICATE_ATTRIB(to, from) DUPLICATE_ATTRIB(to, from)", "#endif",
  "#if R_VERSION < R_Version(3, 0, 3)", "#define MARK_NOT_MUTABLE(x) SET_NAMED(x, 2)", "#endif"), max(grep("^#include", l))), f)
writeLines(order, file.path(to, "order.txt")); writeLines(from)
