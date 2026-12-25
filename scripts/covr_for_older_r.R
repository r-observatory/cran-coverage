# covr, and the packages it needs, for a release of R from 3.0.0 to 4.0.5. covr 4 asks for R 4.1.0, and today's versions
# of some of those packages ask for more than these releases are. The image's own R runs this, since the oldest of them
# can't download over https:
#   Rscript scripts/covr_for_older_r.R <R version> <covr version> <folder>
# It writes the unpacked sources to the folder, covr's changed by covr_adapt(), and order.txt, which names the packages in
# the order to install them. Run from the repository root.
#
# covr is the version every other release is measured with. Which lines there are, and which of them ran, is worked out
# by code of covr's that this leaves as it is.

if (identical(sys.nframe(), 0L)) source(file.path("scripts", "config.R"))

# The days of the copies of CRAN that packages are taken from, newest first: the snapshot everything else is measured
# with, and one of each year back to 2018, for the versions that still ran in the older releases.
CRAN_COPIES_URL <- "https://packagemanager.posit.co/cran"
CRAN_COPIES <- c(PPM_SNAPSHOT, "2024-06-03", "2023-01-03", "2022-01-04", "2021-06-01", "2020-06-01", "2019-06-03", "2018-06-01")

# The stand-ins for base R's own functions. By its full path: the tests run in another folder.
OLDER_R <- normalizePath(file.path("scripts", "older_r.R"))

# What covr imports and only its uploads to coverage services use. httr2 asks for R 4.1 by itself.
COVR_LEFT_OUT <- c("httr2", "curl")

# Small packages in place of ones that don't run in releases before `before`, with the functions covr calls. covr writes
# its messages with cli and asks rlang two things. It uses digest and yaml for packages and reports, not for R itself,
# so those two stop if they are called. The versions are ones that covr, and what else it needs, accept.
COVR_STAND_INS <- list(
  cli = list(before = "3.2.0", version = "3.1.0", code = c(
    "format_message <- function(message, ...) paste(unlist(message), collapse = \"\\n\")",
    "format_error <- format_warning <- format_inline <- pluralize <- format_message",
    "style_bold <- function(...) paste0(...)",
    "col_yellow <- col_red <- col_green <- style_bold",
    "make_ansi_style <- function(...) style_bold")),
  rlang = list(before = "3.2.0", version = "0.3.4", code = c(
    "is_interactive <- function() interactive()",
    "check_installed <- function(pkg, ...) {",
    "  if (!requireNamespace(pkg, quietly = TRUE)) stop(pkg, \" is not installed\")",
    "}")),
  digest = list(before = "3.1.0", version = "0.6.15", code = "digest <- function(...) stop(\"digest is a stand-in\")"),
  yaml = list(before = "3.1.0", version = "2.3.0", code = "read_yaml <- function(...) stop(\"yaml is a stand-in\")"))

#' The address of the sources in the copy of CRAN of `date`, among the copies at `cran`.
covr_copy_url <- function(date, cran) sprintf("%s/%s/src/contrib", cran, date)

#' The index of each copy of CRAN, as available.packages() gives it, named by the copies' dates. Stops where a copy can't
#' be read, and names it: available.packages() only warns, and older versions would be taken without a word.
covr_read_copies <- function(dates = CRAN_COPIES, cran = CRAN_COPIES_URL) {
  lapply(stats::setNames(nm = dates), function(date) {
    refuse <- function(...) stop("can't read the copy of CRAN of ", date, ": ", ..., call. = FALSE)
    index <- tryCatch(utils::available.packages(contriburl = covr_copy_url(date, cran), filters = list()),
                      warning = identity, error = identity)
    if (inherits(index, "condition")) refuse(conditionMessage(index))
    if (!nrow(index)) refuse("it has no packages")
    index
  })
}

#' The packages that a row of an index names as needed to install its package, without those that come with R.
covr_needs <- function(row) {
  listed <- trimws(unlist(strsplit(stats::na.omit(row[c("Depends", "Imports", "LinkingTo")]), ",")))
  setdiff(sub("[[:space:](].*$", "", listed), c("R", BASE_R_PACKAGES, ""))
}

#' The release of R that a row of an index asks for, or "0" where it asks for none.
covr_r_asked <- function(row) {
  listed <- gsub("[[:space:]]", "", unlist(strsplit(stats::na.omit(row["Depends"]), ",")))
  asked <- sub("^R\\(>=?(.*)\\)$", "\\1", grep("^R\\(>", listed, value = TRUE))
  as.character(max(numeric_version(c("0", asked))))
}

#' covr and all it needs for R `r`, one row per package in the order to install them: `package`, `version`, `copy`, the
#' date of the copy of CRAN it is from, or NA for a stand-in, and `lifted`, whether it asks for a newer R than `r`.
#'
#' `known` is what covr_read_copies() gives, newest first. A package is the newest one that allows `r`. Where none does it
#' is the newest of those that ask for the least. covr is always the first copy's, without COVR_LEFT_OUT. Stops where a
#' copy lacks a package that an older one has, since that would pass for a version that asks too much.
covr_choose <- function(r, known) {
  r <- numeric_version(r)
  stand_ins <- Filter(function(s) r < s$before, COVR_STAND_INS)
  row <- function(package, version, copy, lifted) data.frame(package, version, copy, lifted, stringsAsFactors = FALSE)
  add <- function(chosen, package) {
    if (package %in% chosen$package) return(chosen)
    if (package %in% names(stand_ins)) return(rbind(chosen, row(package, stand_ins[[package]]$version, NA_character_, FALSE)))
    copies <- if (package == "covr") known[1] else known
    has <- vapply(copies, function(index) package %in% rownames(index), NA)
    if (package == "covr" && !has) stop("the copy of CRAN of ", names(copies), " has no covr", call. = FALSE)
    if (!any(has)) stop("no copy of CRAN has ", package, ", which covr needs", call. = FALSE)
    rows <- lapply(copies[has], function(index) index[package, ])
    asked <- numeric_version(vapply(rows, covr_r_asked, ""))
    lifted <- !any(asked <= r)
    copy <- names(rows)[if (lifted) asked == min(asked) else asked <= r][1]
    without <- names(copies)[!has & seq_along(copies) < match(copy, names(copies))]
    if (length(without)) {
      stop("the copy of CRAN of ", without[1], " has no ", package, ", which covr needs, and the one of ", copy, " has",
           call. = FALSE)
    }
    needs <- setdiff(covr_needs(rows[[copy]]), if (package == "covr") COVR_LEFT_OUT)
    rbind(Reduce(add, needs, chosen), row(package, rows[[copy]][["Version"]], copy, lifted))
  }
  add(NULL, "covr")
}

#' `text`, which is `file`'s, with `to` in place of `from`, a pattern unless `fixed`. Stops, and names the file, unless
#' `from` is there just once.
change_once <- function(text, from, to, file, fixed = TRUE) {
  found <- sum(gregexpr(from, text, fixed = fixed, perl = !fixed, useBytes = TRUE)[[1]] > 0L)
  if (found != 1L) stop(file, " has '", from, "' ", found, " times, not once", call. = FALSE)
  sub(from, to, text, fixed = fixed, perl = !fixed, useBytes = TRUE)
}
read_text <- function(path) readChar(path, file.size(path), useBytes = TRUE)
write_text <- function(text, path) writeBin(charToRaw(text), path)

#' Writes the small package that takes the place of `package` to a folder of that name in `dir`.
covr_stand_in <- function(package, dir) {
  stand_in <- COVR_STAND_INS[[package]]
  dir.create(file.path(dir, package, "R"), recursive = TRUE)
  writeLines(c(paste("Package:", package), paste("Version:", stand_in$version), paste("Title: Stands in for", package),
               "Description: Has the functions that covr calls.", "Author: R Observatory",
               "Maintainer: R Observatory <nobody@example.org>", "License: MIT", "Depends: R (>= 3.0.0)"),
             file.path(dir, package, "DESCRIPTION"))
  writeLines("exportPattern(\"^[a-z]\")", file.path(dir, package, "NAMESPACE"))
  writeLines(stand_in$code, file.path(dir, package, "R", "code.R"))
}

#' Puts the unpacked source of each package that covr_choose() gives into `dir`, from the copies `known`, with what it
#' asks of R lifted where that is to be. covr's own requirement is covr_adapt()'s to lift.
covr_fetch <- function(chosen, known, dir, cran = CRAN_COPIES_URL) {
  downloads <- tempfile("covr_for_older_r_")
  dir.create(downloads)
  on.exit(unlink(downloads, recursive = TRUE))
  for (i in seq_len(nrow(chosen))) {
    package <- chosen$package[i]
    copy <- chosen$copy[i]
    if (is.na(copy)) {
      covr_stand_in(package, dir)
      next
    }
    # It only warns when a download fails.
    got <- utils::download.packages(package, downloads, available = known[[copy]], contriburl = covr_copy_url(copy, cran),
                                    type = "source", quiet = TRUE)
    if (nrow(got) != 1L || utils::untar(got[1, 2], exdir = dir) != 0L) {
      stop("can't download ", package, " ", chosen$version[i], " from the copy of CRAN of ", copy, call. = FALSE)
    }
    if (chosen$lifted[i] && package != "covr") {
      path <- file.path(dir, package, "DESCRIPTION")
      write_text(change_once(read_text(path), "\\bR\\s*\\(>=\\s*[0-9.]+\\)", "R (>= 3.0.0)", paste0(package, "'s DESCRIPTION"),
                             fixed = FALSE), path)
    }
  }
}

# What takes the place of `list(` where covr makes its record of a function, before R 3.1.0.
COVR_RECORD <- "# An environment, since R before 3.1.0 copies what is put in a list.
record <- function(env, name, orig_value, target_value, new_value) {
  force(env); force(name); force(orig_value); force(target_value); force(new_value)
  environment()
}

"

# Two macros that covr's C code takes from R's headers, as R defined them before it had these names.
COVR_MACROS <- "#if R_VERSION < R_Version(3, 3, 0)
#define SHALLOW_DUPLICATE_ATTRIB(to, from) DUPLICATE_ATTRIB(to, from)
#endif
#if R_VERSION < R_Version(3, 0, 3)
#define MARK_NOT_MUTABLE(x) SET_NAMED(x, 2)
#endif
"

#' Changes covr's unpacked source in `dir` so that it installs and runs in R `r`, and gives what it changed as text, for
#' the log. Each text it changes must be there just once: else this stops, names the file, and changes none.
covr_adapt <- function(dir, r) {
  r <- numeric_version(r)
  texts <- new.env()
  change <- function(file, from, to, why, ...) {
    if (!file.exists(file.path(dir, file))) stop("covr has no ", file, call. = FALSE)
    text <- if (is.null(texts[[file]])) read_text(file.path(dir, file)) else texts[[file]]
    texts[[file]] <- change_once(text, from, to, paste0("covr's ", file), ...)
    paste0(file, ": ", why)
  }

  field <- function(name) sprintf("\n%s:[^\n]*(\n[ \t][^\n]*)*", name)
  did <- c(
    change("DESCRIPTION", "R (>= 4.1.0)", "R (>= 3.0.0)", "it asks for R 3.0.0"),
    change("DESCRIPTION", " curl,", "", "it doesn't ask for curl"),
    change("DESCRIPTION", " httr2 (>= 1.0.4),", "", "it doesn't ask for httr2"),
    change("DESCRIPTION", field("Suggests"), "", "it has no Suggests", fixed = FALSE),
    change("DESCRIPTION", field("VignetteBuilder"), "", "it has no VignetteBuilder", fixed = FALSE),
    # The loader script of base reads an environment in other words up to R 4.0.0.
    change("R/base_r.R", "grep(\"key <- env[[n]]\", lines, fixed = TRUE)",
           r"---(grep("^ *key <- (env\\[\\[n\\]\\]|getFromFrame\\(n, env\\)) *$", lines))---",
           "it knows the loader script of base in R before 4.0.1"),
    # This is in a line that covr adds to the loader script of base, which the stand-ins don't reach.
    if (r < "3.2.0") change("R/base_r.R", "if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)",
                            "if (!file.exists(dir)) dir.create(dir, recursive = TRUE)",
                            "the loader script of base does without dir.exists()"),
    # Before R 3.1.0, list() and mget() copy the functions put in them, and covr changes functions in place, by their
    # addresses. So its record of a function is an environment, and each address is asked of the function itself.
    if (r < "3.1.0") c(
      change("R/base_r.R", "vcapply(mget(names[skip], envir = env), address)",
             "vcapply(names[skip], function(name) address(env[[name]]))", "it asks the functions for their addresses, not copies"),
      change("R/replace.R", "    list(\n      env = env,", "    record(\n      env = env,", "its record of a function is an environment"),
      change("R/replace.R", "replacement <- function(\n", paste0(COVR_RECORD, "replacement <- function(\n"), "record() makes it")),
    # After its last #include.
    change("src/reassign.c", "#include <stdint.h> // for uint64_t\n", paste0("#include <stdint.h> // for uint64_t\n", COVR_MACROS),
           "it has two macros that R before 3.3.0 and before 3.0.3 lacks"))
  # Over a copy from an earlier run into the same folder.
  if (!file.copy(OLDER_R, file.path(dir, "R/aaa-older-r.R"), overwrite = TRUE)) {
    stop("can't copy ", OLDER_R, " to covr's R/aaa-older-r.R", call. = FALSE)
  }
  for (file in ls(texts)) write_text(texts[[file]], file.path(dir, file))
  # For covr's own tests and vignettes, and the checksums of the files as they were.
  unlink(file.path(dir, c("tests", "vignettes", "build", "MD5")), recursive = TRUE)
  c(did, "R/aaa-older-r.R: stand-ins for functions that base R did not have yet")
}

#' Writes the sources of covr and what it needs for R `r` into `dir`, and last their order. Stops unless covr is of
#' `covr_version`, by which the rows will name it.
covr_for_older_r <- function(r, covr_version, dir, known = covr_read_copies(cran = cran), cran = CRAN_COPIES_URL) {
  chosen <- covr_choose(r, known)
  got <- chosen$version[chosen$package == "covr"]
  if (got != covr_version) stop("the copy of CRAN of ", names(known)[1], " has covr ", got, ", not ", covr_version, call. = FALSE)
  writeLines(paste0(chosen$package, " ", chosen$version, ifelse(is.na(chosen$copy), ", a stand-in", paste(" from", chosen$copy)),
                    ifelse(chosen$lifted, ", which asks for a newer R", "")))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  covr_fetch(chosen, known, dir, cran)
  writeLines(paste0("covr's ", covr_adapt(file.path(dir, "covr"), r)))
  writeLines(chosen$package, file.path(dir, "order.txt"))
}

if (identical(sys.nframe(), 0L)) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 3L) stop("usage: Rscript scripts/covr_for_older_r.R <R version> <covr version> <folder>", call. = FALSE)
  covr_for_older_r(args[1L], args[2L], args[3L])
}
