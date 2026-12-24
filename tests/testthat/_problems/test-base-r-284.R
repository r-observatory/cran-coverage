# Extracted from test-base-r.R:284

# prequel ----------------------------------------------------------------------
f_src <- "f <- function(x) {\n  if (x) {\n    1\n  } else {\n    2\n  }\n}\n"

# test -------------------------------------------------------------------------
for (package in c("tcltk", "splines")) {
    cov <- fake_joined_package(withr::local_tempdir(), joined_sources, "a(TRUE); b()", package)
    expect_match(unique(covr:::display_name(cov)), sprintf("/build/library/%s/R/%s$", package, package))

    got <- base_r_split(cov)
    expect_identical(got$unowned, character())
    lines <- covr::tally_coverage(got$by_package[[package]], by = "line")
    expect_equal(lines[order(lines$filename, lines$line), c("filename", "functions", "line", "value")],
                 data.frame(filename = rep(c("R/a.R", "R/b.R", "R/unix/zzz.R"), c(3, 2, 1)),
                            functions = rep(c("a", "b", "z"), c(3, 2, 1)),
                            line = c(4, 5, 7, 5, 6, 3), value = c(1, 1, 0, 1, 1, 0)),
                 ignore_attr = "row.names")
    expect_identical(lengths(got$by_package)[[package]], length(cov))
    # Each entry's lines hold the same code as before, and its lines as parsed are the file's own too.
    code <- function(cov) unname(lapply(unclass(cov), function(e) as.character(e$srcref)))
    expect_identical(code(got$by_package[[package]]), code(cov))
    refs <- vapply(unclass(got$by_package[[package]]), function(e) as.integer(e$srcref), integer(8))
    expect_identical(refs[7:8, ], refs[c(1, 3), ])
  }
