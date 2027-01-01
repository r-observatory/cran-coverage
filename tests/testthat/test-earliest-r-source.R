# What the container's Perl does for R 0.49 to 2.15.3: the changes to R's source (scripts/earliest_r_source.pl), and a
# package's examples cut into its help pages (scripts/earliest_r_pages.pl).

perl <- function(script, ...) {
  log <- suppressWarnings(system2("perl", c(test_path("..", "..", "scripts", script), ...), stdout = TRUE, stderr = TRUE))
  list(status = c(attr(log, "status"), 0L)[1], log = as.character(log))
}

#' R's source cut down to `files`, which maps each path to its lines, in a new folder.
source_of <- function(files, envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  for (f in names(files)) {
    dir.create(dirname(file.path(root, f)), recursive = TRUE, showWarnings = FALSE)
    writeLines(files[[f]], file.path(root, f), useBytes = TRUE)
  }
  root
}
lines_of <- function(root, file) readLines(file.path(root, file))

fpu <- c("#ifdef linux", "\t__setfpucw(_FPU_IEEE);", "#endif", "\t__setfpucw(_FPU_DEFAULT);", "/* Andr\xe9 */")
pasted <- "#define F77_QSYMBOL(x)\t#x ## \"_\""
metrics <- c("\tsscanf(p, \"%d\", &nchar);", "\tif(nchar < 0) return 0;", "\tp = SkipToNextKey(p);")
keyword <- "    $maybe_is_data_set_doc = 1 if($text =~ \"\\\\keyword\\{datasets\\}\");"

test_that("R 0.49 gets its three changes, each on the line that was there", {
  root <- source_of(list("src/unix/system.c" = fpu, "src/include/Platform.h.in" = pasted, "src/unix/PostScript.c" = metrics))
  got <- perl("earliest_r_source.pl", "0.49", root)
  expect_identical(got$status, 0L, info = got$log)
  expect_match(got$log, "^src/(unix/system.c|include/Platform.h.in|unix/PostScript.c)\t")
  expect_length(got$log, 3L)
  expect_identical(lines_of(root, "src/unix/system.c")[c(2, 4)],
                   c("\t{ fpu_control_t cw = _FPU_IEEE; _FPU_SETCW(cw); }", "\t{ fpu_control_t cw = _FPU_DEFAULT; _FPU_SETCW(cw); }"))
  expect_length(lines_of(root, "src/unix/system.c"), length(fpu))
  expect_identical(lines_of(root, "src/include/Platform.h.in"), "#define F77_QSYMBOL(x)\t#x \"_\"")
  expect_identical(lines_of(root, "src/unix/PostScript.c"), sub("return 0", "return 1", metrics))
})

test_that("a release whose source isn't as expected stops, and no file is changed", {
  files <- list("src/unix/system.c" = fpu, "src/include/Platform.h.in" = pasted, "src/unix/PostScript.c" = metrics)
  refused <- function(release, files, fault) {
    root <- source_of(files)
    got <- perl("earliest_r_source.pl", release, root)
    expect_false(got$status == 0L, info = fault)
    expect_match(got$log, fault, fixed = TRUE, all = FALSE)
    for (f in names(files)) expect_identical(readLines(file.path(root, f)), readLines(textConnection(files[[f]])), info = f)
  }
  refused("0.49", files[1:2], "R 0.49's source has no src/unix/PostScript.c")
  refused("0.49", c(files[2:3], list("src/unix/system.c" = fpu[-2])), "'__setfpucw(_FPU_IEEE);' 0 times, not 1")
  refused("0.49", c(files[1:2], list("src/unix/PostScript.c" = rep(metrics, 2))), "'if(nchar < 0) return 0;' 2 times, not 1")
})

test_that("the file that lists the help pages is read by the Perl of 2007 on as by the one before", {
  root <- source_of(list("share/perl/R/Rdtools.pm" = keyword))
  got <- perl("earliest_r_source.pl", "1.4.1", root)
  expect_identical(got$status, 0L, info = got$log)
  changed <- lines_of(root, "share/perl/R/Rdtools.pm")
  ask <- withr::local_tempfile(lines = c("my ($text, $maybe_is_data_set_doc) = ('\\name{x} \\keyword{datasets}', 0);", changed,
                                         "print $maybe_is_data_set_doc;"))
  expect_identical(system2("perl", ask, stdout = TRUE), "1")
})

test_that("a change is made in the releases that need it, and in no other", {
  # Each release's whole list, from a look at all 89 sources: where the text is, and whether it is compiled.
  changed <- function(release, files) {
    root <- source_of(files)
    got <- perl("earliest_r_source.pl", release, root)
    expect_identical(got$status, 0L, info = paste(release, got$log))
    sub("\t.*$", "", got$log)
  }
  names_and_strings <- c(pasted, "#define SHLIB_EXT \".\" ## SHLIBEXT")
  expect_identical(changed("0.64.1", list("src/include/Platform.h.in" = names_and_strings)), "src/include/Platform.h.in")
  expect_identical(changed("0.90.1", list("src/include/Rconfig.h.in" = names_and_strings)), "src/include/Rconfig.h.in")
  expect_identical(changed("1.1.1", list("src/include/config.h.in" = names_and_strings)), "src/include/config.h.in")
  expect_identical(changed("1.2", list("src/include/Defn.h" = pasted)), "src/include/Defn.h")
  expect_identical(changed("0.50-a1", list("src/unix/system.c" = fpu, "src/include/Platform.h.in" = pasted,
                                           "src/main/gram.c" = "extern char *malloc(), *realloc();")),
                   c("src/include/Platform.h.in", "src/main/gram.c", "src/unix/system.c"))
  # Of these two R 1.2.1 and 0.50-a4 have none, and from R 0.63.3 on configure leaves the call of __setfpucw() out.
  expect_identical(changed("1.2.1", list("src/include/Defn.h" = pasted, "src/unix/sys-unix.c" = fpu)), character())
  expect_identical(changed("0.50-a4", list("src/unix/system.c" = fpu, "src/include/Platform.h.in" = pasted)),
                   c("src/include/Platform.h.in", "src/unix/system.c"))
  expect_identical(changed("1.7.1", list("src/include/Rconnections.h" = "#ifdef _ZLIB_H")), "src/include/Rconnections.h")
  for (release in c("1.3.1", "2.0.0", "2.15.3", "3.0.0")) expect_identical(changed(release, list("src/unix/sys-unix.c" = fpu)), character())
})

test_that("a string that goes on over the end of a line ends each line for the compiler", {
  file <- "src/graphics/graphics.c"
  root <- source_of(c(stats::setNames(list(c("\tprintf(\"ndiv= %d <=0;\\t\\t(ns,nu)=(%d,%d);", "\t dx=%g\\n\",")), file),
                      list("src/unix/system.c" = fpu, "src/include/Platform.h.in" = pasted)))
  expect_identical(perl("earliest_r_source.pl", "0.61.2", root)$status, 0L)
  expect_identical(lines_of(root, file), c("\tprintf(\"ndiv= %d <=0;\\t\\t(ns,nu)=(%d,%d);\\n\\", "\t dx=%g\\n\","))
})

test_that("Fortran that only g77 takes is laid out as gfortran wants it, each line as long as it was", {
  # R 0.63 goes on with a line by & in the first column, and has as many such lines as were counted in its source.
  more <- c(qsbart = 7, sbart = 12, sgram = 11, sinerp = 3, sslvrg = 9, stxwx = 1)
  file <- sprintf("src/library/modreg/src/%s.f", names(more))
  text <- lapply(more, function(n) c("      call a(b,", rep("&     c,", n), "&     d)", "      a = b & c")[-2])
  old <- list("src/unix/system.c" = fpu, "src/include/Platform.h.in" = pasted)
  root <- source_of(c(stats::setNames(text, file), old))
  got <- perl("earliest_r_source.pl", "0.63", root)
  expect_identical(got$status, 0L, info = got$log)
  for (i in seq_along(more)) expect_identical(lines_of(root, file[i]), c("      call a(b,", rep("     &c,", more[i] - 1), "     &d)", "      a = b & c"))
  text[[1]] <- text[[1]][-2]
  root <- source_of(c(stats::setNames(text, file), old))
  expect_match(perl("earliest_r_source.pl", "0.63", root)$log, "qsbart.f has .* 6 times, not 7", all = FALSE)

  root <- source_of(list("src/include/Platform.h.in" = c(pasted, "\".\" ## SHLIBEXT"), "src/library/modreg/src/bvalue.f" = c("      end", "\f", "      b = 1")))
  expect_identical(perl("earliest_r_source.pl", "0.64", root)$status, 0L)
  expect_identical(lines_of(root, "src/library/modreg/src/bvalue.f"), c("      end", "", "      b = 1"))
})

#' The files earliest_r_pages.pl makes of a package's examples in `lines`, as one list of lines per page.
pages_of <- function(lines) {
  file <- withr::local_tempfile(fileext = "-Ex.R", lines = lines)
  folder <- withr::local_tempdir()
  got <- perl("earliest_r_pages.pl", file, folder)
  expect_identical(got$status, 0L, info = got$log)
  files <- sort(list.files(folder, full.names = TRUE))
  stats::setNames(lapply(files, readLines), basename(files))
}
ended <- "cat(\"ended\\n\", file = \"page.end\")"

test_that("up to R 1.5 a page begins at its title, and takes the common beginning with it", {
  got <- pages_of(c("postscript('All-Examples.ps')", "iter <- 0", "", "##--- >>> Extremes <<< ----- Maxima and Minima",
                    "##___ Examples ___:", "max(1:3)", "##--- >>> Foo <<< ----- No examples", "\t\t## help(Foo)", "",
                    "##--- >>> abline <<< ----- Add a Straight Line", "abline(1, 2)", "dev.off(); quit('no')"))
  expect_named(got, c("p0001.R", "p0002.R"))
  expect_identical(got[[1]], c("postscript('All-Examples.ps')", "iter <- 0", "", "##--- >>> Extremes <<< ----- Maxima and Minima",
                               "##___ Examples ___:", "max(1:3)", ended))
  expect_identical(got[[2]][4:6], c("##--- >>> abline <<< ----- Add a Straight Line", "abline(1, 2)", ended))
})

test_that("later the beginning and the end have titles of their own, which are no pages", {
  got <- pages_of(c("### * <HEADER>", "###", "attach(NULL, name = \"CheckExEnv\")", "library('grid')", "",
                    "cleanEx(); ..nameEx <- \"Grid\"", "", "### * Grid", "", "###--- >>> `Grid' <<<----- Grid Graphics", "grid.show.layout()",
                    "cleanEx(); ..nameEx <- \"arrow\"", "", "### * arrow", "", "arrow()",
                    "### * <FOOTER>", "###", "cat(\"Time elapsed: \", proc.time(),\"\\n\")", "dev.off()", "quit('no')"))
  expect_length(got, 2L)
  expect_identical(got[[2]], c("### * <HEADER>", "###", "attach(NULL, name = \"CheckExEnv\")", "library('grid')", "",
                               "cleanEx(); ..nameEx <- \"Grid\"", "", "### * arrow", "", "arrow()", ended))
  expect_true("grid.show.layout()" %in% got[[1]])
})
