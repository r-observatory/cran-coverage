#' A small stand-in for covr's coverage of R: R code under `root` laid out as R's
#' sources are, measured by two runs (R's examples and R's tests), each combined
#' with compiled line counts as base_r_rows() expects.
#'
#' `r` maps a relative path to the code written there. `compiled` maps a relative
#' path to `list(examples = counts, tests = counts)`, one count per line of a file
#' written with that many lines. With `absolute = FALSE`, covr is run from `root`
#' with relative paths, so the file names come out relative.
fake_base_r <- function(root, r, tests, examples, compiled = list(), absolute = TRUE) {
  write_at <- function(rel, lines) {
    dir.create(dirname(file.path(root, rel)), recursive = TRUE, showWarnings = FALSE)
    writeLines(lines, file.path(root, rel))
  }
  for (rel in names(r)) write_at(rel, r[[rel]])
  for (rel in names(compiled)) write_at(rel, rep("int x;", length(compiled[[rel]]$tests)))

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
