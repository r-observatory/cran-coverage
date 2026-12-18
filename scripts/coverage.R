# Run covr under a fixed deterministic environment and extract metrics.

COVR_STATUS <- c("ok", "no_tests", "build_fail", "sysreq_fail",
                 "test_error", "timeout", "covr_error")

# Repository root (absolute), captured the moment this file is sourced. By
# convention every entry point in this pipeline (tests/testthat.R, scripts/
# update.R) sources scripts/*.R with relative paths from the repo root, so
# the working directory is the repo root at that moment. run_unit_dir uses
# this to tell its callr subprocess (see .covr_subprocess) where to find
# config.R/sources.R/coverage.R, since the working directory when
# run_unit_dir actually runs is not reliable: testthat::test_dir() changes
# it to each test file's own directory while that file's tests execute.
.PIPELINE_ROOT <- normalizePath(getwd())

#' Apply the deterministic environment. Idempotent. Returns fingerprint fields.
apply_determinism <- function(seed = COVERAGE_SEED) {
  Sys.setenv(
    LC_ALL = "en_US.UTF-8", LANG = "en_US.UTF-8", TZ = "UTC",
    NOT_CRAN = "true", OMP_NUM_THREADS = "1", R_COVR = "true",
    TESTTHAT_CPUS = "1", `_R_CHECK_LIMIT_CORES_` = "true",
    # Compile the instrumented target in parallel (make -j) to use the runner's
    # extra cores on heavy compiled packages. This is independent of test
    # execution, which stays single-threaded above (OMP/mc.cores) so covr does
    # not lose coverage from forked workers. Capped at 2 for memory headroom
    # under the container cap on RcppEigen-heavy compiles.
    MAKEFLAGS = "-j2"
  )
  options(mc.cores = 1L, Ncpus = 1L, covr.gcov = Sys.which("gcov"))
  suppressWarnings(try(Sys.setlocale("LC_ALL", "en_US.UTF-8"), silent = TRUE))
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  set.seed(seed)
  coverage_fingerprint(seed)
}

coverage_fingerprint <- function(seed = COVERAGE_SEED) {
  list(
    r_version   = as.character(getRversion()),
    covr_version = tryCatch(as.character(utils::packageVersion("covr")),
                            error = function(e) NA_character_),
    gcov_version = tryCatch(system2(Sys.which("gcov"), "--version",
                            stdout = TRUE)[1], error = function(e) NA_character_),
    locale = Sys.getlocale("LC_ALL"),
    seed   = seed
  )
}

#' URL of the dated Posit PPM Ubuntu-noble repository for a snapshot.
ppm_url <- function(snapshot = PPM_SNAPSHOT)
  sprintf("https://packagemanager.posit.co/cran/__linux__/noble/%s", snapshot)

#' Every repository dependencies come from at a snapshot: CRAN, and the
#' Bioconductor release of that day. Its annotation and experiment packages are
#' there because its software packages need some of them.
ppm_repos <- function(snapshot = PPM_SNAPSHOT) {
  bioc <- sprintf(
    "https://packagemanager.posit.co/bioconductor/__linux__/noble/%s/packages/%s/%s",
    snapshot, bioc_version(snapshot), c("bioc", "data/annotation", "data/experiment"))
  c(PPM = ppm_url(snapshot),
    stats::setNames(bioc, c("BioCsoft", "BioCann", "BioCexp")))
}

#' Point install.packages at a dated Posit PPM Ubuntu-noble binary snapshot so
#' dependency binaries are built against the running R and cannot drift out of
#' ABI with it. The HTTPUserAgent header is what makes PPM serve binaries (for
#' this exact R) rather than source; bspm is turned off so it cannot divert the
#' install back to the rolling apt repo. Returns the URL of the CRAN one.
use_ppm_source <- function(snapshot = PPM_SNAPSHOT) {
  url <- ppm_url(snapshot)
  options(
    repos = ppm_repos(snapshot),
    HTTPUserAgent = sprintf(
      "R/%s R (%s)", getRversion(),
      paste(getRversion(), R.version$platform, R.version$arch, R.version$os))
  )
  options(bspm.MASTER = FALSE)
  suppressMessages(try(bspm::disable(), silent = TRUE))
  invisible(url)
}

.is_compiled_file <- function(filename) {
  grepl("^src/", filename) |
    grepl("\\.(c|cc|cpp|cxx|h|hpp|f|f90|f95)$", filename, ignore.case = TRUE)
}

.cov_df <- function(cov) {
  df <- as.data.frame(cov)
  df$covered <- df$value > 0
  df$is_compiled <- .is_compiled_file(df$filename)
  df
}

#' Per-physical-line tally for the R portion of a coverage object: one row
#' per line (not per traced expression), via covr::tally_coverage(by =
#' "line"), with the compiled (src/*.c etc.) files filtered out.
.r_line_tally <- function(cov) {
  tl <- covr::tally_coverage(cov, by = "line")
  tl[!.is_compiled_file(tl$filename), , drop = FALSE]
}

#' A per-line tally with each physical line once. covr's tally has a row for
#' every function on a line, while its own percentages count the line once, with
#' the smallest count of its functions, so line_pct matches these counts.
.physical_lines <- function(tl) {
  if (nrow(tl) == 0L) return(tl)
  stats::aggregate(value ~ filename + line, tl, min)
}

#' One-row summary. True line counts (from a per-line tally), true expression
#' counts (from the traced-expression data frame), line/expression
#' percentages, and the compiled split.
summarise_coverage <- function(cov) {
  df <- .cov_df(cov)
  r  <- df[!df$is_compiled, , drop = FALSE]
  cc <- df[df$is_compiled, , drop = FALSE]
  pct <- function(x) if (nrow(x) == 0L) NA_real_ else round(100 * mean(x$covered), 4)

  tl <- .physical_lines(.r_line_tally(cov))
  lines_covered <- sum(tl$value > 0)

  data.frame(
    line_pct               = tryCatch(round(covr::percent_coverage(cov, by = "line"), 4),
                                      error = function(e) pct(df)),
    expr_pct               = tryCatch(round(covr::percent_coverage(cov, by = "expression"), 4),
                                      error = function(e) pct(df)),
    lines_total            = nrow(tl),
    lines_covered          = lines_covered,
    lines_missed           = nrow(tl) - lines_covered,
    expr_total             = nrow(r),
    expr_covered           = sum(r$covered),
    expr_missed            = nrow(r) - sum(r$covered),
    compiled_line_pct      = pct(cc),
    compiled_lines_total   = nrow(cc),
    compiled_lines_covered = sum(cc$covered),
    stringsAsFactors = FALSE
  )
}

#' Per-file coverage. True physical line counts (see .r_line_tally): a line
#' with any covered expression on it counts as covered once, not once per
#' traced expression that falls on that line.
file_coverage <- function(cov) {
  tl <- .physical_lines(.r_line_tally(cov))
  if (nrow(tl) == 0L) {
    return(data.frame(file = character(), lines_covered = integer(),
                      lines_total = integer(), coverage_pct = numeric(),
                      stringsAsFactors = FALSE))
  }
  agg <- stats::aggregate(value ~ filename, tl, function(x) c(sum(x > 0), length(x)))
  data.frame(
    file          = agg$filename,
    lines_covered = agg$value[, 1],
    lines_total   = agg$value[, 2],
    coverage_pct  = round(100 * agg$value[, 1] / agg$value[, 2], 4),
    stringsAsFactors = FALSE
  )
}

#' Per-function coverage. Joined on (file, label) using the `functions`
#' column from the same per-line tally (see .r_line_tally), so line counts
#' here agree with file_coverage and summarise_coverage, except that a line two
#' functions share counts for both. S4 methods are labelled by generic and
#' signature; R6/RC methods go by bare name. We keep the label verbatim and
#' also carry the file so downstream reconciliation with the analyzer is
#' possible, and we never assume a 1:1 name match.
function_coverage <- function(cov) {
  tl <- .r_line_tally(cov)
  tl <- tl[!is.na(tl$functions) & nzchar(tl$functions), , drop = FALSE]
  if (nrow(tl) == 0L) {
    return(data.frame(file = character(), label = character(),
                      lines_total = integer(), lines_covered = integer(),
                      coverage_pct = numeric(), stringsAsFactors = FALSE))
  }
  key <- paste(tl$filename, tl$functions, sep = "\x1f")
  agg <- stats::aggregate(value ~ key, tl, function(x) c(sum(x > 0), length(x)))
  parts <- do.call(rbind, strsplit(agg$key, "\x1f", fixed = TRUE))
  data.frame(
    file          = parts[, 1],
    label         = parts[, 2],
    lines_covered = agg$value[, 1],
    lines_total   = agg$value[, 2],
    coverage_pct  = round(100 * agg$value[, 1] / agg$value[, 2], 4),
    stringsAsFactors = FALSE
  )
}

#' Prepend package/version identifier columns to a per-file or per-function
#' coverage table, staying correct when the table has zero rows.
#'
#' `cbind(package = , version = , df)` dispatches to `cbind.data.frame`, whose
#' body is `data.frame(..., check.names = FALSE)`; mixing a length-1 scalar
#' with a 0-row frame raises "arguments imply differing number of rows: 1, 0".
#' An empty coverage object (a package whose tests all skip, so covr traced no
#' lines -- e.g. httr when httpbin is unreachable) makes file_coverage() and
#' function_coverage() return 0 rows, which crashed the old cbind.
.tag_pv <- function(df, package, version) {
  data.frame(package = rep(package, nrow(df)),
             version = rep(version, nrow(df)),
             df, stringsAsFactors = FALSE, check.names = FALSE)
}

# Per-package unit runner: install, run covr, classify the outcome.

.has_tests <- function(pkgdir) {
  tt <- file.path(pkgdir, "tests")
  dir.exists(tt) && length(list.files(tt, recursive = TRUE, pattern = "\\.[Rr]$")) > 0L
}

#' Install a package's dependencies best-effort (r2u binaries in production).
#' Returns the character vector of Suggests that failed to install.
.install_deps <- function(pkgdir) {
  desc <- read.dcf(file.path(pkgdir, "DESCRIPTION"))
  fld  <- function(f) if (f %in% colnames(desc)) desc[1, f] else ""
  parse_deps <- function(s) {
    x <- trimws(unlist(strsplit(s, ",")))
    x <- sub("\\s*\\(.*", "", x)
    setdiff(x[nzchar(x)], c("R", rownames(installed.packages())))
  }
  hard <- unique(c(parse_deps(fld("Depends")), parse_deps(fld("Imports")),
                   parse_deps(fld("LinkingTo"))))
  soft <- parse_deps(fld("Suggests"))
  if (length(hard)) suppressWarnings(install.packages(hard, quiet = TRUE))
  failed_soft <- character(0)
  for (s in soft) {
    suppressWarnings(install.packages(s, quiet = TRUE))
    if (!s %in% rownames(installed.packages())) failed_soft <- c(failed_soft, s)
  }
  failed_soft
}

#' Whether a covr error message is a build/install failure (persistent, the
#' target would not compile/install) rather than a covr-internal error. covr
#' raises "Can't install <pkg>." followed by R CMD INSTALL's output.
.is_build_failure <- function(msg) {
  grepl("compilation failed|non-zero exit|installation did not succeed|^can.t install ",
        msg, ignore.case = TRUE)
}

#' Why a package failed to install, in at most `max_chars`: covr's first line,
#' then the error lines from installing it again (`detail`). covr 4's message
#' goes on with R CMD INSTALL's whole output, which would fill the room before
#' the error is reached, so that is used only when `detail` is empty, from its
#' end: whole lines, or the end of the last one when it alone is too long.
.build_fail_reason <- function(msg, detail, max_chars = 300L) {
  lines <- strsplit(msg, "\n", fixed = FALSE)[[1L]]
  first <- lines[1L]
  detail <- .valid_text(detail)
  rest  <- if (nzchar(detail)) detail else {
    out <- trimws(lines[-1L])
    out <- out[nzchar(out)]
    room <- max_chars - nchar(first) - 1L
    keep <- out[rev(cumsum(rev(nchar(out) + 3L))) - 3L <= room]
    if (length(keep) == 0L && length(out) && room > 0L) {
      last <- out[length(out)]
      keep <- substring(last, nchar(last) - room + 1L)
    }
    paste(keep, collapse = " | ")
  }
  substr(if (nzchar(rest)) paste(first, rest) else first, 1L, max_chars)
}

#' On a build failure, run a plain R CMD INSTALL of the target to capture the
#' actual compiler/parser/dependency error, so the recorded reason is
#' actionable instead of covr's generic "Package installation did not
#' succeed." The target's dependencies were already installed by covr before
#' it failed. Bounded by `timeout` where available; best-effort, returning ""
#' on any problem so it can never turn a clean failure into an error.
.capture_install_error <- function(pkgdir, timeout_s = 300L) {
  lib <- tempfile("diaglib_"); dir.create(lib, showWarnings = FALSE)
  on.exit(unlink(lib, recursive = TRUE, force = TRUE), add = TRUE)
  args <- c("CMD", "INSTALL", "--no-test-load", "-l", lib, pkgdir)
  out <- tryCatch(suppressWarnings(
    if (nzchar(Sys.which("timeout")))
      system2("timeout", c(as.character(timeout_s), "R", args),
              stdout = TRUE, stderr = TRUE)
    else
      system2("R", args, stdout = TRUE, stderr = TRUE)),
    error = function(e) conditionMessage(e))
  if (!length(out)) return("")
  hits <- grep("error|cannot|not found|unable|fatal|undefined|no package|unexpected|failed",
               out, ignore.case = TRUE, value = TRUE)
  paste(utils::tail(if (length(hits)) hits else out, 3L), collapse = " | ")
}

# System requirements: covr recompiles the TARGET from source under
# instrumentation, so it needs the target's build-time system libraries
# (-dev headers). Under r2u, dependency binaries pull their own runtime libs, so
# only the target's SystemRequirements are resolved; under PPM, binaries do NOT
# auto-install system libs, so the whole dependency tree's requirements are
# resolved too (install_sysreqs branches on PACKAGE_SOURCE).

# Session cache of apt packages already installed this run, so a system library
# a prior package pulled in is not re-shelled through apt-get.
.SYSREQS_DONE <- new.env(parent = emptyenv())

#' Resolve a package's SystemRequirements text to Ubuntu apt package names.
#'
#' Uses pkgdepends' bundled, offline system-requirements database (the same
#' mapping pak uses). Falls back to the live Posit PPM sysreqs API ONLY when
#' the package actually declares SystemRequirements the offline DB did not
#' match, so the ~half of CRAN that declares none never touches the network.
#' Returns character(0) for empty/unresolvable input.
.resolve_sysreqs_apt <- function(sysreqs_text, pkgname = NULL,
                                 platform = SYSREQS_PLATFORM) {
  has_text <- !is.null(sysreqs_text) && !is.na(sysreqs_text) &&
              nzchar(trimws(sysreqs_text))
  apt <- character(0)
  if (has_text && requireNamespace("pkgdepends", quietly = TRUE)) {
    m <- tryCatch(
      pkgdepends::sysreqs_db_match(sysreqs_text, sysreqs_platform = platform),
      error = function(e) NULL)
    if (!is.null(m) && length(m) && !is.null(m[[1]]) && nrow(m[[1]]))
      apt <- unique(unlist(m[[1]]$packages))
  }
  # Network fallback only for packages that DECLARE sysreqs but did not match.
  if (length(apt) == 0L && has_text && !is.null(pkgname) && nzchar(pkgname)) {
    p   <- strsplit(platform, "-", fixed = TRUE)[[1]]
    url <- sprintf(paste0("https://packagemanager.posit.co/__api__/repos/1/",
                          "sysreqs?all=false&pkgname=%s&distribution=%s&release=%s"),
                   utils::URLencode(pkgname), p[1], p[2])
    js  <- tryCatch(jsonlite::fromJSON(url, simplifyVector = FALSE),
                    error = function(e) NULL)
    if (length(js$requirements))
      apt <- unique(unlist(lapply(js$requirements,
                                  function(r) unlist(r$requirements$packages))))
  }
  apt[nzchar(apt)]
}

# Cached available.packages() from the PPM snapshot, carrying SystemRequirements,
# so the dependency tree's sysreqs are resolved without a network hit per
# package. install_sysreqs runs in the parent process, so this persists across a
# shard's packages.
.PPM_DB <- new.env(parent = emptyenv())
.ppm_db <- function(repos = ppm_repos()) {
  if (is.null(.PPM_DB$db))
    .PPM_DB$db <- tryCatch(
      available.packages(repos = repos, fields = "SystemRequirements"),
      error = function(e) NULL)
  .PPM_DB$db
}

#' Every package the target's tests can load: its Depends, Imports, LinkingTo
#' and Suggests, with the recursive hard dependencies of each, expanded over an
#' available.packages() `db`. The Suggests matter because the tests use them:
#' left out, a test passes only when an earlier package on the same runner
#' happened to install the system library it needs. Base and absent packages
#' fall out naturally (they are not in the db); R is dropped.
.dep_tree <- function(pkgdir, db) {
  desc <- tryCatch(read.dcf(file.path(pkgdir, "DESCRIPTION")),
                   error = function(e) NULL)
  if (is.null(desc)) return(character(0))
  fld <- function(f) if (f %in% colnames(desc)) desc[1, f] else ""
  parse_deps <- function(s) {
    x <- trimws(unlist(strsplit(s, ",")))
    x <- sub("\\s*\\(.*", "", x)
    x[nzchar(x) & x != "R"]
  }
  direct <- unique(c(parse_deps(fld("Depends")), parse_deps(fld("Imports")),
                     parse_deps(fld("LinkingTo")), parse_deps(fld("Suggests"))))
  rec <- tryCatch(
    unlist(tools::package_dependencies(direct, db, recursive = TRUE,
             which = c("Depends", "Imports", "LinkingTo")), use.names = FALSE),
    error = function(e) character(0))
  setdiff(unique(c(direct, rec)), "R")
}

#' Resolve apt packages for the target's SystemRequirements and for those of every
#' package its tests can load (see .dep_tree), which are read from `db`.
#' The PPM path: PPM binaries do not auto-install their system libraries, so the
#' whole tree must be pre-seeded, not just the target.
.resolve_tree_sysreqs_apt <- function(pkgdir, db, platform = SYSREQS_PLATFORM) {
  desc <- tryCatch(read.dcf(file.path(pkgdir, "DESCRIPTION")),
                   error = function(e) NULL)
  g <- function(f) if (!is.null(desc) && f %in% colnames(desc)) desc[1, f] else ""
  apt <- .resolve_sysreqs_apt(g("SystemRequirements"), pkgname = g("Package"),
                              platform = platform)
  have_sr <- !is.null(db) && "SystemRequirements" %in% colnames(db)
  for (d in intersect(.dep_tree(pkgdir, db), rownames(db))) {
    sr <- if (have_sr) db[d, "SystemRequirements"] else NA_character_
    if (!is.na(sr) && nzchar(trimws(sr)))
      apt <- c(apt, .resolve_sysreqs_apt(sr, pkgname = d, platform = platform))
  }
  unique(apt[nzchar(apt)])
}

#' Install the target package's system requirements as apt -dev packages,
#' before covr recompiles it from source. Best-effort: a resolution or apt
#' failure never aborts, so a genuinely missing library is still recorded as
#' build_fail by covr exactly as before. Returns (invisibly) the apt packages
#' it attempted.
install_sysreqs <- function(pkgdir) {
  desc <- tryCatch(read.dcf(file.path(pkgdir, "DESCRIPTION")),
                   error = function(e) NULL)
  if (is.null(desc)) return(invisible(character(0)))
  g   <- function(f) if (f %in% colnames(desc)) desc[1, f] else ""
  sr  <- g("SystemRequirements")
  apt <- if (identical(PACKAGE_SOURCE, "ppm")) {
    # PPM binaries do not auto-install their runtime libs, so resolve the whole
    # dependency tree's system requirements, not just the target's.
    .resolve_tree_sysreqs_apt(pkgdir, .ppm_db())
  } else {
    # r2u/bspm binaries pull their own runtime libs, so only the target (which
    # covr recompiles from source) needs its build-time libraries resolved.
    .resolve_sysreqs_apt(sr, pkgname = g("Package"))
  }
  todo <- setdiff(apt, ls(.SYSREQS_DONE))
  if (length(todo) == 0L) {
    if (nzchar(trimws(sr)) && length(apt) == 0L)
      message(sprintf("    sysreqs: '%s' resolved to no apt packages", trimws(sr)))
    return(invisible(character(0)))
  }
  # Runs in the parent process (outside the covr timeout), so bound it with
  # `timeout` in case an apt mirror stalls; a hang here would otherwise stall
  # the whole shard. The exit code is logged so a failed install is visible.
  message(sprintf("    sysreqs: apt-get install %s", paste(todo, collapse = " ")))
  code <- tryCatch(suppressWarnings(system2(
      "timeout", c("300", "apt-get", "install", "-y", "--no-install-recommends", todo),
      stdout = FALSE, stderr = FALSE, env = "DEBIAN_FRONTEND=noninteractive")),
    error = function(e) -1L)
  message(sprintf("    sysreqs: apt-get exit %s", code))
  if (identical(as.integer(code), 0L)) for (a in todo) assign(a, TRUE, envir = .SYSREQS_DONE)
  invisible(todo)
}

#' Text from a package's own output, with any byte that is not valid UTF-8 as its
#' code, such as <e9>: nchar() and substr() stop at one, and the run would lose
#' its coverage over the wording of its failure.
.valid_text <- function(x) {
  x <- iconv(x, "UTF-8", "UTF-8", sub = "byte")
  # iconv lets through some runs R rejects, such as a lead byte past U+10FFFF or
  # an encoded surrogate, so a string R still finds invalid has every byte past
  # ASCII written as its code.
  for (i in which(!is.na(x) & !validUTF8(x))) {
    b <- as.integer(charToRaw(x[i]))
    x[i] <- paste(ifelse(b < 128L, vapply(b, function(v) rawToChar(as.raw(v)), ""),
                         sprintf("<%02x>", b)), collapse = "")
  }
  x
}

#' Why a test file failed, from covr's condition: the file's name and the last
#' lines of its output. covr's own message opens with the file's full temporary
#' path, which would fill most of the 300 characters kept.
.failure_reason <- function(w, max_chars = 300L) {
  reason <- sprintf("Failure in `%s`", basename(w$file))
  out <- .valid_text(w$output)
  out <- out[nzchar(trimws(out))]
  if (length(out) == 0L) return(substr(reason, 1L, max_chars))
  room <- max_chars - nchar(reason) - 1L
  size <- rev(cumsum(rev(nchar(out) + 1L))) - 1L     # of the lines from each to the last
  fits <- which(size <= room)
  tail <- if (length(fits)) paste(out[fits[1L]:length(out)], collapse = "\n") else {
    last <- out[length(out)]
    substring(last, nchar(last) - room + 1L)
  }
  paste(reason, tail, sep = "\n")
}

#' What covr's covr_warning conditions (package_coverage(allow_failures =
#' TRUE)) say about a run: list(status, fail_reason), or NULL when there are
#' none. One that names a test's output file is a failing test. One that names
#' none is a trace covr could not read, so the coverage is incomplete and the
#' run is covr's error, to be tried again, whether or not a test failed too.
.covr_failure <- function(warnings) {
  if (length(warnings) == 0L) return(NULL)
  unread <- Filter(function(w) is.null(w$file), warnings)
  if (length(unread)) {
    return(list(status = "covr_error",
                fail_reason = substr(.valid_text(conditionMessage(unread[[1L]])), 1L, 300L)))
  }
  # covr looks for files whose name ends in "fail", so a package whose own name
  # does gives a second match besides the test's .Rout.fail.
  is_output <- vapply(warnings, function(w) grepl("[.]fail$", w$file), logical(1))
  w <- if (any(is_output)) warnings[[which(is_output)[1L]]] else warnings[[1L]]
  list(status = "test_error", fail_reason = .failure_reason(w))
}

#' The failures covr could not report itself, as .covr_failure() reads them: one
#' per test output file under `install_path` that ends in .Rout.fail. With none
#' there, `error` names no file, so the run is covr's error and is tried again.
.failed_outputs <- function(install_path, error) {
  files <- list.files(install_path, "[.]Rout[.]fail$", recursive = TRUE, full.names = TRUE)
  if (length(files) == 0L) return(list(error))
  lapply(files, function(f) list(file = f, output = readLines(f, warn = FALSE)))
}

#' Executed inside a fresh `callr::r()` subprocess (see `run_unit_dir`), so
#' covr's own shelled-out work (`tools::testInstalledPackage()`, `R CMD
#' INSTALL`, `R CMD build` -- all driven via `system()`/`system2()`) can be
#' killed at the OS-process level if it hangs. `R.utils::withTimeout()` /
#' `setTimeLimit()` cannot do that: they only interrupt R's own evaluator,
#' which never regains control while a child process is blocked in
#' `system()`/`system2()`, so a genuinely hung package would never time out
#' and would deadlock the whole shard. Confirmed empirically: a fixture
#' whose test sleeps well past the configured timeout only ever returned
#' once its own sleep finished, not at the timeout. `callr::r(timeout = )`
#' kills the subprocess and its children instead.
#'
#' A fresh subprocess starts from an empty session, so this function must
#' be self-contained: the first thing it does is re-source the pipeline
#' scripts it needs, rather than relying on closures over the parent
#' process, which callr cannot transport.
#'
#' `mode = "unit"` installs dependencies and runs the tests-type coverage
#' pass, classifying the result exactly as before (build_fail / covr_error
#' / test_error with the coverage of what ran / ok), and returns a plain
#' list that `run_unit_dir` turns into its summary/file/func/raw result
#' without touching covr internals itself.
#'
#' `mode = "type_pct"` runs one by-type (examples/vignettes) coverage pass
#' and returns just its line percentage. It is its own subprocess call,
#' bounded by the same `timeout_s` as the tests pass but run separately, so
#' a hang while building vignettes (say) cannot erase an already-earned
#' "ok" tests result the way folding every type into one subprocess call
#' would.
.covr_subprocess <- function(mode, repo_root, pkgdir,
                            package = NULL, version = NULL, type = NULL) {
  setwd(repo_root)
  source("scripts/config.R")
  source("scripts/sources.R")
  source("scripts/coverage.R")
  # Install dependency binaries from the configured source. callr does not load
  # the system profile, so we set the source explicitly here.
  #  - "r2u" (default): rolling apt binaries via bspm. Enable it here (a no-op
  #    where bspm is absent, e.g. the local suite). Binaries pull their runtime
  #    libs via apt, so a compiled dependency (systemfonts, ragg, ...) does not
  #    fall back to a source build that fails for lack of system libraries.
  #  - "ppm": a dated PPM noble snapshot whose binaries match the running R, so
  #    they cannot drift out of ABI with it (the rolling-image failure mode).
  if (identical(PACKAGE_SOURCE, "ppm")) {
    use_ppm_source()
  } else {
    suppressMessages(try(bspm::enable(), silent = TRUE))
  }
  apply_determinism()

  if (identical(mode, "type_pct")) {
    return(tryCatch(
      round(covr::percent_coverage(
        covr::package_coverage(pkgdir, type = type, quiet = TRUE), by = "line"), 4),
      error = function(e) NA_real_))
  }

  failed_soft <- tryCatch(.install_deps(pkgdir), error = function(e) NULL)

  # covr removes the library it installs into only when all goes well.
  install_path <- tempfile("covr_lib_")
  dir.create(install_path, showWarnings = FALSE)
  on.exit(unlink(install_path, recursive = TRUE, force = TRUE), add = TRUE)

  # With allow_failures covr returns the coverage of a failing suite and reports
  # each failure as a covr_warning (see .covr_failure). Without it covr would
  # throw, and a failing suite must neither lose its coverage nor pass as ok.
  covr_warnings <- list()
  lost_trace <- FALSE
  unread_failures <- NULL
  cov <- tryCatch(
    withCallingHandlers(
      covr::package_coverage(pkgdir, type = "tests", quiet = TRUE, clean = TRUE,
                             install_path = install_path, allow_failures = TRUE),
      warning = function(w) {
        if (inherits(w, "covr_warning")) {
          covr_warnings[[length(covr_warnings) + 1L]] <<- w
        } else if (inherits(w, "covr_unsaved_trace")) {
          lost_trace <<- TRUE
        }
        invokeRestart("muffleWarning")
      },
      # covr 4.1.0 measures a failing test's output with nchar() before it
      # reports the failure, so a byte there that is not valid UTF-8 stops the
      # whole run. Go on past it as covr does past a failure it reports, and
      # read the output here first: covr deletes it once the run is over.
      error = function(e) {
        if (grepl("invalid multibyte string", conditionMessage(e), fixed = TRUE) &&
            !is.null(findRestart("covr_continue"))) {
          if (is.null(unread_failures)) unread_failures <<- .failed_outputs(install_path, e)
          invokeRestart("covr_continue")
        }
      }
    ),
    error = function(e) structure(list(msg = .valid_text(conditionMessage(e))), class = "cov_err")
  )
  covr_warnings <- c(covr_warnings, unread_failures)

  if (inherits(cov, "cov_err")) {
    if (.is_build_failure(cov$msg)) {
      detail <- tryCatch(.capture_install_error(pkgdir), error = function(e) "")
      return(list(status = "build_fail", fail_reason = .build_fail_reason(cov$msg, detail)))
    }
    return(list(status = "covr_error", fail_reason = substr(cov$msg, 1, 300)))
  }

  failure <- .covr_failure(covr_warnings)
  if (identical(failure$status, "covr_error")) return(failure)

  s   <- summarise_coverage(cov)
  # A failing run that left no R line run has no figure when it was killed (its
  # test process saved no coverage) or when compiled lines ran: loading the
  # package runs those, at install and when a test loads it, so the figure would
  # not be what the tests cover. Otherwise it is 0%, as under covr 3.
  if (!is.null(failure) && isTRUE(s$lines_covered == 0) &&
      (lost_trace || isTRUE(s$compiled_lines_covered > 0))) return(failure)
  fcv <- .tag_pv(file_coverage(cov), package, version)
  fnv <- .tag_pv(function_coverage(cov), package, version)
  raw <- serialize(cov, connection = NULL)

  if (!is.null(failure)) {
    return(c(failure, list(summary = s, file = fcv, func = fnv, raw = raw)))
  }
  list(status = "ok", summary = s, file = fcv, func = fnv, raw = raw,
      suggests_failed = if (length(failed_soft)) paste(failed_soft, collapse = ",")
                        else NA_character_)
}

#' Run covr over an already-extracted package directory. The covr work
#' happens in a `callr::r()` subprocess (see `.covr_subprocess`) bounded by
#' `timeout_s`; if it is not back within that budget, callr kills the
#' subprocess and any children it spawned, and this is recorded as
#' covr_status = "timeout" instead of hanging the whole shard forever.
#' Defaults to the pipeline-wide PER_UNIT_TIMEOUT_S but can be overridden,
#' for example in tests.
run_unit_dir <- function(package, version, pkgdir, timeout_s = PER_UNIT_TIMEOUT_S) {
  fp <- apply_determinism()
  t0 <- proc.time()[["elapsed"]]
  base <- data.frame(
    package = package, version = version,
    r_version = fp$r_version, covr_version = fp$covr_version,
    gcov_version = fp$gcov_version, locale = fp$locale, seed = fp$seed,
    stringsAsFactors = FALSE
  )
  finish <- function(status, tests_passed = FALSE, extra = list()) {
    s <- base
    s$covr_status <- status
    s$tests_passed <- tests_passed
    for (n in names(extra)) s[[n]] <- extra[[n]]
    s$run_seconds <- round(proc.time()[["elapsed"]] - t0, 1)
    for (col in c("line_pct","expr_pct","compiled_line_pct",
                  "coverage_tests_pct","coverage_examples_pct","coverage_vignettes_pct"))
      if (is.null(s[[col]])) s[[col]] <- NA_real_
    list(summary = s, file = NULL, func = NULL, raw = NULL)
  }

  if (!.has_tests(pkgdir)) return(finish("no_tests"))

  # Pre-seed the target's build-time system libraries (apt -dev packages) so
  # covr can recompile it from source. Done here in the parent process, before
  # the timed covr subprocess, so apt time is not charged against the per-unit
  # timeout and a retried subprocess does not re-install. Best-effort.
  try(install_sysreqs(pkgdir), silent = TRUE)

  repo_root <- .PIPELINE_ROOT
  wr <- tryCatch(
    callr::r(.covr_subprocess,
            args = list(mode = "unit", repo_root = repo_root, pkgdir = pkgdir,
                        package = package, version = version),
            timeout = timeout_s),
    error = function(e) e
  )

  if (inherits(wr, "callr_timeout_error")) {
    return(finish("timeout", tests_passed = FALSE,
                  extra = list(fail_reason = sprintf(
                    "covr subprocess exceeded the %ds timeout and was terminated",
                    timeout_s))))
  }
  if (inherits(wr, "error")) {
    return(finish("covr_error",
                  extra = list(fail_reason = substr(conditionMessage(wr), 1, 300))))
  }

  if (wr$status %in% c("build_fail", "covr_error")) {
    return(finish(wr$status, extra = list(fail_reason = wr$fail_reason)))
  }

  if (identical(wr$status, "test_error")) {
    extra <- list(fail_reason = wr$fail_reason)
    if (!is.null(wr$summary)) {
      for (n in names(wr$summary)) extra[[n]] <- wr$summary[[n]]
      extra$coverage_tests_pct <- wr$summary$line_pct
    }
    out <- finish("test_error", tests_passed = FALSE, extra = extra)
    out$file <- wr$file
    out$func <- wr$func
    out$raw  <- wr$raw
    return(out)
  }

  # status == "ok": tests passed. examples/vignettes are each their own
  # subprocess call, bounded by the same timeout_s, so a hang in one of
  # them cannot erase this result (see .covr_subprocess).
  type_pct <- function(tp) tryCatch(
    callr::r(.covr_subprocess,
            args = list(mode = "type_pct", repo_root = repo_root,
                        pkgdir = pkgdir, type = tp),
            timeout = timeout_s),
    error = function(e) NA_real_)

  extra <- as.list(wr$summary)
  extra$coverage_tests_pct     <- wr$summary$line_pct
  extra$coverage_examples_pct  <- type_pct("examples")
  extra$coverage_vignettes_pct <- type_pct("vignettes")
  extra$suggests_failed        <- wr$suggests_failed

  out <- finish("ok", tests_passed = TRUE, extra = extra)
  out$file <- wr$file
  out$func <- wr$func
  out$raw  <- wr$raw
  out
}

#' Production entry: fetch the source, then run.
run_unit <- function(package, version, workdir) {
  pkgdir <- fetch_source(package, version, workdir)
  if (is.null(pkgdir)) {
    fp <- apply_determinism()
    s <- data.frame(package = package, version = version, covr_status = "build_fail",
                    tests_passed = FALSE, fail_reason = "source fetch failed",
                    line_pct = NA_real_, run_seconds = 0,
                    r_version = fp$r_version, covr_version = fp$covr_version,
                    stringsAsFactors = FALSE)
    return(list(summary = s, file = NULL, func = NULL, raw = NULL))
  }
  run_unit_dir(package, version, pkgdir)
}
