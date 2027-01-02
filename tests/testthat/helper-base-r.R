#' A small stand-in for covr's coverage of R: R code under `root` laid out as R's
#' sources are, measured by two runs (R's examples and R's tests), each combined
#' with compiled line counts as base_r_rows() expects.
#'
#' `r` maps a relative path to the code written there. `compiled` maps a relative
#' path to `list(examples = counts, tests = counts)`, one count per line of a file
#' written with as many lines as the longer one. With `absolute = FALSE`, covr is run from `root`
#' with relative paths, so the file names come out relative.
fake_base_r <- function(root, r, tests, examples, compiled = list(), absolute = TRUE) {
  write_at <- function(rel, lines) {
    dir.create(dirname(file.path(root, rel)), recursive = TRUE, showWarnings = FALSE)
    writeLines(lines, file.path(root, rel))
  }
  for (rel in names(r)) write_at(rel, r[[rel]])
  for (rel in names(compiled)) write_at(rel, rep("int x;", max(lengths(compiled[[rel]]))))

  path <- function(rel) if (absolute) file.path(root, rel) else rel
  run <- function(code, which) {
    test_file <- tempfile(fileext = ".R")
    on.exit(unlink(test_file))
    writeLines(code, test_file)
    measure <- function() {
      cov <- covr::file_coverage(path(names(r)), test_file)
      lines <- lapply(names(compiled), function(rel) {
        v <- compiled[[rel]][[which]]
        covr:::line_coverages(path(rel), data.frame(line = seq_along(v)), v, rep("f_c", length(v)))
      })
      structure(c(unclass(cov), unlist(lapply(lines, unclass), recursive = FALSE)),
                class = "coverage", root = root)
    }
    if (absolute) measure() else withr::with_dir(root, measure())
  }
  list(examples = run(examples, "examples"), tests = run(tests, "tests"))
}

#' covr's coverage of a stats package of two files, f.R and g.R under `root`, built as R builds
#' its packages: share/make/basepkg.mk writes them into one all.R, each behind
#' #line 1 "<its path>", and the parser gives each file's functions an alias of that file.
fake_line_package <- function(root) {
  root <- normalizePath(root)
  dir <- file.path(root, "src/library/stats/R")
  dir.create(dir, recursive = TRUE)
  f_src <- c("f <- function(x) {", "  a <- 1", "  b <- 2", "  c <- 3", "  if (x) {", "    a",
             "  } else {", "    b", "  }", "  c", "}")
  g_src <- c("g <- function(x) {", "  y <- x + 1", "", "  # double it", "  z <- y * 2", "  if (z > 10) {",
             "    w <- 1", "  } else {", "    w <- 2", "  }", "  w", "}")
  writeLines(f_src, file.path(dir, "f.R"))
  writeLines(g_src, file.path(dir, "g.R"))
  all_r <- file.path(root, "all.R")
  writeLines(c(sprintf('#line 1 "%s"', file.path(dir, "f.R")), f_src,
               sprintf('#line 1 "%s"', file.path(dir, "g.R")), g_src), all_r)
  env <- new.env()
  sys.source(all_r, env, keep.source = TRUE)
  test_file <- tempfile(fileext = ".R")
  on.exit(unlink(test_file))
  writeLines(c("f(TRUE)", "g(1)"), test_file)
  cov <- covr::environment_coverage(env, test_file)
  attr(cov, "root") <- root
  cov
}

#' covr's coverage of a base package whose R code R's build joined with cat alone, without #line
#' directives, as tcltk's Makefile does. covr then knows one R file,
#' <build>/library/<package>/R/<package>, and its text. `sources` maps each file of the package's R
#' folder to its lines, in the order they are joined; `extra` files are there and not joined. The
#' sources are under `root`/src and the build under `root`/build.
fake_joined_package <- function(root, sources, test, package = "tcltk", extra = list()) {
  root <- normalizePath(root)
  src <- file.path(root, "src")
  all_files <- c(sources, extra)
  for (f in names(all_files)) {
    path <- file.path(src, "src/library", package, "R", f)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    writeLines(all_files[[f]], path)
  }
  joined <- file.path(root, "build/library", package, "R", package)
  dir.create(dirname(joined), recursive = TRUE)
  writeLines(unlist(sources, use.names = FALSE), joined)
  env <- new.env()
  sys.source(joined, env, keep.source = TRUE)
  test_file <- tempfile(fileext = ".R")
  on.exit(unlink(test_file))
  writeLines(test, test_file)
  cov <- covr::environment_coverage(env, test_file)
  attr(cov, "root") <- src
  cov
}

#' Three files as fake_joined_package() joins them, in the order R's build gave tcltk's: ls sorts
#' unix/zzz.R among the others, not after them.
joined_sources <- list(
  "a.R" = c("#  File a.R", "", "a <- function(x) {", "  if (x) {", '    "yes"', "  } else {", '    "no"', "  }", "}"),
  "unix/zzz.R" = c("#  File zzz.R", "z <- function(v) {", "  v * 2", "}"),
  "b.R" = c("#  File b.R", "", "# two lines", "b <- function() {", "  y <- 1", "  y + 1", "}"))

#' A database of the coverage of R `version`'s own packages, as the base-R run makes it, at a temp
#' path that is removed when the calling test, or `envir`, ends. Each package is ok at 80% by R's tests and 60%
#' by its examples, with one file of 100 lines, 80 run, and one function of the same lines; datasets
#' has no code. `summary` changes the 14 rows, and `files` and `functions` take the place of the
#' file and function rows.
base_r_db <- function(version, summary = identity, files = NULL, functions = NULL, envir = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".db", .local_envir = envir)
  code <- BASE_R_PACKAGES != "datasets"
  rows <- data.frame(package = BASE_R_PACKAGES, version = version, catalogue = "r", covr_version = "4.1.0",
                     covr_status = "ok", tests_passed = TRUE, fail_reason = NA_character_,
                     line_pct = ifelse(code, 80, NA), coverage_examples_pct = ifelse(code, 60, NA),
                     lines_total = ifelse(code, 100L, 0L), lines_covered = ifelse(code, 80L, 0L),
                     compiled_lines_total = 0L, compiled_lines_covered = 0L, stringsAsFactors = FALSE)
  if (is.null(files)) files <- data.frame(package = BASE_R_PACKAGES[code], file = "R/a.R", lines_total = 100L, lines_covered = 80L)
  if (is.null(functions)) functions <- cbind(files, label = "f")
  child <- function(d) if (nrow(d)) cbind(d, version = version, coverage_pct = 100 * d$lines_covered / d$lines_total)
  con <- open_db(path)
  on.exit(DBI::dbDisconnect(con))
  upsert_coverage(con, summary(rows), child(files), child(functions))
  path
}

#' The files of R's sources that base_r_prepare_source() may change, cut down to the lines around
#' its text, in a new folder. `libcurl` is what configure does with libcurl 8, or NULL where it asks
#' nothing of libcurl, `checks` holds the command by which each rule for R's own packages runs R CMD
#' check, `nlm` is how far stats' test of nlm() lets an estimate be off: 2e-5 before R 4.2.2, and
#' NULL where there is no such test, and `clears` is whether the parser clears its table of numbers
#' before each file (R 3.1.1 on), or NULL for a source without the parser.
fake_r_source <- function(libcurl = "exit(1);", checks = rep("$(top_builddir)/bin/R CMD check", 2), nlm = "1e-4",
                          clears = NULL, envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  dir.create(file.path(root, "tests"))
  dir.create(file.path(root, "src/library/stats/tests"), recursive = TRUE)
  if (!is.null(nlm)) {
    writeLines(c("chkNlm(l3.10, estimate = c(1,1), # lower tolerances now, notably for fgh:",
                 "       tols = list(min = c(1e-9, 1e-20, 1e-16),",
                 sprintf("                   est = c(%s 1e-10, 1e-14),", if (nlm == "2e-5") "2e-5, " else "1e-4,"),
                 "                   grad= c(1e-3,  6e-9 , 1e-12)),"), file.path(root, "src/library/stats/tests/nlm.R"))
  }
  writeLines(c("#! /bin/sh", "# Andr\xe9's line, in latin1",
               if (!is.null(libcurl)) c("#ifdef LIBCURL_VERSION_MAJOR", "#if LIBCURL_VERSION_MAJOR > 7", paste0("  ", libcurl),
                                        "#elif LIBCURL_VERSION_MAJOR == 7 && LIBCURL_VERSION_MINOR >= 28", "  exit(0);", "#else",
                                        "  exit(1);", "#endif")), file.path(root, "configure"), useBytes = TRUE)
  Sys.chmod(file.path(root, "configure"), "755")
  writeLines(c("test-Packages1:", paste0("\t  ", checks, " --install=skip --no-build-vignettes \\"),
               "test-Packages1-Recommended:", "\t    _R_CHECK_FORCE_SUGGESTS_=FALSE $(R3) --install=skip \\"),
             file.path(root, "tests/Makefile.common"))
  if (!is.null(clears)) {
    dir.create(file.path(root, "src/main"))
    writeLines(c("static void initData(void)", "{", "    ParseState.data_count = 0 ;",
                 if (clears) c("    for (int i = 1; i <= ID_COUNT; i++)", "\tID_ID( i ) = 0;"), "}", "", "",
                 "static void ParseContextInit(void)", "{", "    R_ParseContextLast = 0;", "    R_ParseContext[0] = '\\0';",
                 "    ", "    colon = 0 ;", "", "    initData();", "}"), file.path(root, "src/main/gram.c"))
  }
  root
}
