# R's own coverage. covr measures R from its sources (covr::instrument_base_r()), running R's
# examples and R's tests, and this splits what it measured into one row per base package. It runs
# in the R it measures, which has covr and covr's imports and nothing else, so it loads neither
# DBI nor RSQLite.

#' A file name relative to R's source folder, whether covr gave it absolute under `root` or
#' already relative.
base_r_relative <- function(file, root) {
  if (is.null(root) || !length(file)) return(file)
  prefix <- paste0(sub("/+$", "", root), "/")
  inside <- startsWith(file, prefix)
  file[inside] <- substring(file[inside], nchar(prefix) + 1L)
  file
}

#' The base package a file of R's sources belongs to, from its relative name: the package whose
#' folder holds its R code or compiled code, base for the interpreter's own folders, else NA.
base_r_owner <- function(file) {
  in_pkg <- grepl("^src/library/[^/]+/(R|src)/", file)
  owner <- ifelse(in_pkg, sub("^src/library/([^/]+)/.*$", "\\1", file), NA_character_)
  owner[!owner %in% BASE_R_PACKAGES] <- NA_character_
  core <- Reduce(`|`, lapply(BASE_R_CORE_DIRS, function(d) startsWith(file, paste0(d, "/"))),
                 logical(length(file)))
  owner[is.na(owner) & !in_pkg & core] <- "base"
  owner
}

#' A file's name inside its package, as a CRAN package's would read: R/x and src/x for a
#' package's own files. The interpreter's files keep their names.
base_r_rename <- function(file, owner) {
  lib <- !is.na(owner) & grepl("^src/library/", file)
  file[lib] <- sub("^src/library/[^/]+/((R|src)/)", "\\1", file[lib])
  file
}

#' covr's coverage of R as one coverage object per base package, each file renamed as
#' base_r_rename() gives it, and the files that belong to no package.
#'
#' Each file gets a fresh srcfile with its new name. covr's relocate_line_coverages() renames the
#' srcfile in place, but the entries of one file share it, and the caller's object would change too.
base_r_split <- function(cov) {
  x <- unclass(cov)
  file <- vapply(x, function(e) {
    f <- attr(e$srcref, "srcfile")$filename
    if (length(f)) f else ""
  }, character(1), USE.NAMES = FALSE)
  rel <- base_r_relative(file, attr(cov, "root"))
  owner <- base_r_owner(rel)
  renamed <- base_r_rename(rel, owner)

  owned <- which(!is.na(owner))
  files <- unique(file[owned])
  copies <- lapply(files, function(f) {
    i <- owned[match(f, file[owned])]
    old <- attr(x[[i]]$srcref, "srcfile")
    new <- list2env(as.list.environment(old, all.names = TRUE), parent = emptyenv())
    new$filename <- renamed[i]
    class(new) <- class(old)
    new
  })
  for (i in owned) attr(x[[i]]$srcref, "srcfile") <- copies[[match(file[i], files)]]

  attrs <- attributes(cov)
  attrs$names <- vapply(x, function(e) covr:::key(e$srcref), character(1), USE.NAMES = FALSE)
  attributes(x) <- attrs
  by_package <- lapply(stats::setNames(nm = BASE_R_PACKAGES), function(p) x[which(owner == p)])
  list(by_package = by_package, unowned = sort(unique(rel[is.na(owner) & nzchar(rel)])))
}

#' One summary row per base package from R's examples and R's tests, with its files and
#' functions, and the files no package owns. See the interface in the base-R coverage plan.
base_r_rows <- function(examples, tests, info, failures, meta) {
  ex <- base_r_split(examples)
  te <- base_r_split(tests)
  fp <- coverage_fingerprint()
  measured <- function(p) p == "datasets" || p %in% info$packages
  na_if_nan <- function(row) {
    for (n in names(row)) if (is.double(row[[n]]) && is.nan(row[[n]])) row[[n]] <- NA_real_
    row
  }

  rows <- lapply(BASE_R_PACKAGES, function(p) {
    s <- summarise_coverage(te$by_package[[p]])
    examples_pct <- summarise_coverage(ex$by_package[[p]])$line_pct
    failed <- c(examples = p %in% failures$examples, tests = p %in% failures$tests)
    status <- if (p == "datasets") "ok"
              else if (!measured(p)) "covr_error"
              else if (any(failed)) "test_error"
              else "ok"
    if (status == "covr_error") {
      s[] <- lapply(s, function(v) v[NA_integer_])
      examples_pct <- NA_real_
    }
    row <- data.frame(
      package = p, version = meta$r_version, catalogue = "r",
      r_version = fp$r_version, covr_version = fp$covr_version, gcov_version = fp$gcov_version,
      locale = fp$locale, seed = fp$seed, s,
      coverage_tests_pct = s$line_pct, coverage_examples_pct = examples_pct,
      coverage_vignettes_pct = NA_real_,
      functions_not_measured = length(info$excluded[[p]]) +
        if (p == "base") length(info$no_srcref) else 0L,
      covr_status = status,
      tests_passed = status == "ok",
      fail_reason = switch(status,
        covr_error = sprintf("covr did not instrument %s", p),
        test_error = sprintf("R's %s failed for %s", paste(names(failed)[failed], collapse = " and "), p),
        NA_character_),
      attempts = 1L, run_seconds = meta$run_seconds,
      stringsAsFactors = FALSE)
    row$functions_not_measured <- as.integer(row$functions_not_measured)
    na_if_nan(row)
  })
  summary <- do.call(rbind, rows)

  kept <- summary$package[summary$covr_status != "covr_error"]
  tagged <- function(f) do.call(rbind, lapply(kept, function(p) .tag_pv(f(te$by_package[[p]]), p, meta$r_version)))
  list(summary = summary, file = tagged(file_coverage), func = tagged(function_coverage),
       unowned = sort(unique(c(ex$unowned, te$unowned))))
}

#' R's failing checks under the build's `tests` folder: the base packages whose examples
#' (Examples/P-Ex.Rout.fail) or own tests (P.Rcheck/tests/...) failed, and every other failure
#' as its path. That includes R's general tests and any other package's checks, which have no row.
base_r_failures <- function(tests_dir) {
  fails <- sort(list.files(tests_dir, "[.]Rout[.]fail$", recursive = TRUE))
  ex_pkg <- ifelse(grepl("^Examples/[^/]+-Ex[.]Rout[.]fail$", fails),
                   sub("^Examples/(.+)-Ex[.]Rout[.]fail$", "\\1", fails), NA_character_)
  te_pkg <- ifelse(grepl("^[^/]+[.]Rcheck/tests/.+[.]Rout[.]fail$", fails),
                   sub("^([^/]+)[.]Rcheck/.*$", "\\1", fails), NA_character_)
  ex <- ex_pkg %in% BASE_R_PACKAGES
  te <- te_pkg %in% BASE_R_PACKAGES
  list(examples = unique(ex_pkg[ex]), tests = unique(te_pkg[te]), general = fails[!ex & !te])
}

#' Stops unless R's checks ran to their end. A step that hit its time limit (124) or was killed
#' (137) stops the run, as does a failed build, instrumentation or collection, or a step with no
#' exit code. Failing examples or tests do not: make -k reports a failing check that way.
base_r_check_steps <- function(codes) {
  steps <- c("build", "instrument", "examples", "tests", "collect")
  codes <- stats::setNames(as.integer(codes[steps]), steps)
  unfinished <- steps[codes %in% c(124L, 137L)]
  if (length(unfinished)) stop("R's checks did not finish: ", paste(unfinished, collapse = ", "), call. = FALSE)
  failed <- steps[is.na(codes) | (codes != 0L & steps %in% c("build", "instrument", "collect"))]
  if (length(failed)) stop("R's ", paste(failed, collapse = ", "), " step did not succeed", call. = FALSE)
  invisible(TRUE)
}

#' The run's summary in Markdown, for the job summary and the release asset base-r-summary.md.
base_r_summary <- function(rows, failures, unowned, info) {
  s <- rows$summary
  pct <- function(x) ifelse(is.na(x), "", sprintf("%.1f%%", x))
  table <- c("| Package | Status | Tests | Examples | Compiled | Functions not measured |",
             "|---|---|---:|---:|---:|---:|",
             sprintf("| %s | %s | %s | %s | %s | %d |", s$package, s$covr_status, pct(s$line_pct),
                     pct(s$coverage_examples_pct), pct(s$compiled_line_pct), s$functions_not_measured))
  general <- if (length(failures$general)) paste0("- `", failures$general, "`") else "None."
  shown <- utils::head(unowned, 20L)
  c("## Coverage of R's own packages", "", table, "",
    "### R's general failures", "", general, "",
    "### Compiled files no package owns", "",
    sprintf("%d %s, left out of every row.", length(unowned), if (length(unowned) == 1L) "file" else "files"),
    if (length(shown)) c("", paste0("- `", shown, "`"), if (length(unowned) > 20L) "- ..."),
    "", sprintf("Files covr could not compile with coverage: %d.", length(info$uncompiled)))
}

#' Whether R's release `r_version` is still to be measured with covr `covr_version`: true when
#' the base-R shard is missing or can't be read, or lacks a row of any base package at that
#' version measured by that covr. Measuring the same release twice gives the same answer.
base_r_due <- function(shard_path, r_version, covr_version) {
  given <- function(x) length(x) == 1L && !is.na(x) && nzchar(x)
  if (!given(r_version)) stop("The R version to measure is missing", call. = FALSE)
  if (!given(covr_version)) stop("The covr version to measure with is missing", call. = FALSE)
  have <- tryCatch(suppressWarnings({
    con <- DBI::dbConnect(RSQLite::SQLite(), shard_path, flags = RSQLite::SQLITE_RO)
    on.exit(DBI::dbDisconnect(con))
    DBI::dbGetQuery(con, "SELECT package FROM coverage_summary WHERE version = ? AND covr_version = ?",
                    params = list(r_version, covr_version))$package
  }), error = function(e) character())
  !all(BASE_R_PACKAGES %in% have)
}

#' One run's R code and compiled code as one coverage object of R's sources, rooted where
#' covr's coverage of the R code is (or at `source_dir`).
base_r_combine <- function(code, compiled, source_dir) {
  x <- c(unclass(code), unclass(compiled))
  attrs <- attributes(code)
  attrs$names <- names(x)
  attrs$class <- "coverage"
  if (is.null(attrs$root)) attrs$root <- source_dir
  attributes(x) <- attrs
  x
}

#' The base-R run's two steps that the built R runs, from scripts/base_r_run.R:
#'
#' - `compiled <source_dir> <build_dir> <out.rds>`: the compiled coverage of the run that just
#'   ended, before its counts are deleted for the next run;
#' - `collect <source_dir> <build_dir> <traces_dir> <info.rds> <out.rds>`: the coverage of R's
#'   examples (R code in `<traces_dir>/examples`, compiled code from the compiled step's
#'   `<traces_dir>/examples-compiled.rds`) and of R's tests (`<traces_dir>/tests`, and the counts
#'   in the build now), R's failing checks, and from them `list(rows, unowned, summary_md)` in
#'   out.rds. Each run's coverage goes beside it, as coverage-examples.rds and coverage-tests.rds.
#'
#' The rows' version is the running R's, the R that was built. BASE_R_RUN_SECONDS, when set, is
#' the time the run took.
base_r_run <- function(args, code_coverage = covr::base_r_code_coverage,
                       compiled_coverage = function(build_dir, source_dir)
                         covr::base_r_compiled_coverage(build_dir, source_dir, cores = 4L)) {
  if (identical(args[1], "compiled") && length(args) == 4L) {
    saveRDS(compiled_coverage(args[3], args[2]), args[4])
    return(invisible(args[4]))
  }
  if (!identical(args[1], "collect") || length(args) != 6L) {
    stop("usage: base_r_run.R compiled <source_dir> <build_dir> <out.rds>\n",
         "       base_r_run.R collect <source_dir> <build_dir> <traces_dir> <info.rds> <out.rds>", call. = FALSE)
  }
  source_dir <- args[2]; build_dir <- args[3]; traces <- args[4]; out <- args[6]
  info <- readRDS(args[5])
  examples <- base_r_combine(code_coverage(file.path(traces, "examples"), source_dir),
                             readRDS(file.path(traces, "examples-compiled.rds")), source_dir)
  tests <- base_r_combine(code_coverage(file.path(traces, "tests"), source_dir),
                          compiled_coverage(build_dir, source_dir), source_dir)
  failures <- base_r_failures(file.path(build_dir, "tests"))
  seconds <- suppressWarnings(as.numeric(Sys.getenv("BASE_R_RUN_SECONDS")))
  rows <- base_r_rows(examples, tests, info, failures,
                      meta = list(r_version = as.character(getRversion()), run_seconds = seconds))
  saveRDS(examples, file.path(dirname(out), "coverage-examples.rds"))
  saveRDS(tests, file.path(dirname(out), "coverage-tests.rds"))
  saveRDS(list(rows = rows, unowned = rows$unowned,
               summary_md = base_r_summary(rows, failures, rows$unowned, info)), out)
  invisible(out)
}
