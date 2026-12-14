# Does recording branch coverage move any line figure? covr says it does not.
# This measures popular packages' tests with covr.branch_coverage off, on and
# off again, so a package whose tests are unstable by themselves is told apart
# from one the option changes. Run it in the covr 4 image, through
# ppm-prototype.yml. Deleted once the move to covr 4 is over.

BRANCH_FIGURES <- c("line_pct", "lines_total", "lines_covered")

#' Popular packages whose newest measured version ran its tests quickly.
#'
#' @param summary coverage_summary rows: package, version, covr_status, run_seconds.
#' @param rank Package names, most popular first.
#' @return Up to `n` package names, in rank order.
pick_branch_sample <- function(summary, rank, n = 50L, max_seconds = 120) {
  summary <- summary[summary$package %in% rank, , drop = FALSE]
  newest <- do.call(rbind, lapply(split(summary, summary$package), function(d) {
    d[order(package_version(d$version, strict = FALSE), decreasing = TRUE)[1L], ]
  }))
  quick <- newest$package[newest$covr_status %in% "ok" & newest$run_seconds <= max_seconds]
  utils::head(rank[rank %in% quick], n)
}

#' "same" when the figures with the option on equal the first run without it,
#' "differs" when they do not though two runs without it agree, "unstable" when
#' the runs without it disagree too.
branch_verdict <- function(off1, on, off2) {
  figures <- function(x) vapply(BRANCH_FIGURES, function(f) {
    if (is.null(x[[f]])) NA_real_ else as.numeric(x[[f]])
  }, numeric(1))
  if (isTRUE(all.equal(figures(off1), figures(on)))) return("same")
  if (isTRUE(all.equal(figures(off1), figures(off2)))) "differs" else "unstable"
}

#' One tests pass over a fresh copy of the source, as a collect leg runs it.
branch_pass <- function(pkgdir, package, version, branches) {
  copy <- tempfile("branch_"); dir.create(copy)
  on.exit(unlink(copy, recursive = TRUE, force = TRUE))
  file.copy(pkgdir, copy, recursive = TRUE)
  Sys.setenv(BRANCH_COVERAGE = if (branches) "true" else "false")
  t0 <- proc.time()[["elapsed"]]
  r <- tryCatch(
    callr::r(.covr_subprocess,
             args = list(mode = "unit", repo_root = .PIPELINE_ROOT,
                         pkgdir = file.path(copy, basename(pkgdir)),
                         package = package, version = version),
             timeout = PER_UNIT_TIMEOUT_S),
    error = function(e) list(status = class(e)[1L], summary = NULL))
  c(list(status = r$status, seconds = proc.time()[["elapsed"]] - t0), as.list(r$summary))
}

branch_check <- function(packages, db) {
  verdicts <- character(0)
  cat(sprintf("%-18s %-11s %-9s %23s %23s %23s %6s %6s\n", "package", "status",
              "verdict", "off", "on", "off again", "s off", "s on"))
  for (p in packages) {
    v <- latest_version(p, db)
    wd <- tempfile("check_"); dir.create(wd)
    src <- if (is.na(v)) NULL else fetch_source(p, v, wd)
    if (is.null(src)) { cat(sprintf("%-18s no source\n", p)); next }
    suppressMessages(try(install_sysreqs(src), silent = TRUE))
    for (attempt in 1:2) {
      runs <- lapply(c(FALSE, TRUE, FALSE), function(b) branch_pass(src, p, v, b))
      verdict <- do.call(branch_verdict, runs)
      show <- function(r) paste(vapply(BRANCH_FIGURES, function(f)
        format(if (is.null(r[[f]])) NA else r[[f]]), ""), collapse = " ")
      cat(sprintf("%-18s %-11s %-9s %23s %23s %23s %6.0f %6.0f\n", p, runs[[2]]$status, verdict,
                  show(runs[[1]]), show(runs[[2]]), show(runs[[3]]),
                  runs[[3]]$seconds, runs[[2]]$seconds))
      if (verdict != "differs") break
    }
    verdicts[[p]] <- verdict
    unlink(wd, recursive = TRUE, force = TRUE)
  }
  verdicts
}

if (identical(sys.nframe(), 0L)) {
  for (s in c("config.R", "sources.R", "coverage.R", "export.R", "update.R")) {
    source(file.path("scripts", s))
  }
  con <- DBI::dbConnect(RSQLite::SQLite(), commandArgs(trailingOnly = TRUE)[1L])
  measured <- DBI::dbGetQuery(con,
    "SELECT package, version, covr_status, run_seconds FROM coverage_summary")
  DBI::dbDisconnect(con)
  sample <- pick_branch_sample(measured, popularity_rank("data/popularity.txt"))
  verdicts <- branch_check(sample, available.packages(repos = "https://cloud.r-project.org"))
  print(table(verdicts))
  if (length(verdicts) < 40L) stop("too few packages were measured to say")
  if (any(verdicts == "differs")) {
    stop("branch coverage moved line figures of: ",
         paste(names(verdicts)[verdicts == "differs"], collapse = ", "))
  }
}
