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
  # From 0.50 on R takes the line itself.
  refused("0.60", files, "src/unix/PostScript.c has 'if(nchar < 0) return 0;' 1 times, not 0")
})

test_that("the file that lists the help pages is read by the Perl of 2007 on as by the one before", {
  root <- source_of(list("src/unix/sys-unix.c" = fpu, "share/perl/R/Rdtools.pm" = keyword))
  got <- perl("earliest_r_source.pl", "1.4.1", root)
  expect_identical(got$status, 0L, info = got$log)
  changed <- lines_of(root, "share/perl/R/Rdtools.pm")
  ask <- withr::local_tempfile(lines = c("my ($text, $maybe_is_data_set_doc) = ('\\name{x} \\keyword{datasets}', 0);", changed,
                                         "print $maybe_is_data_set_doc;"))
  expect_identical(system2("perl", ask, stdout = TRUE), "1")
})

test_that("from R 2.0.0 on nothing is changed", {
  root <- source_of(list("src/unix/sys-unix.c" = "int x;"))
  got <- perl("earliest_r_source.pl", "2.0.0", root)
  expect_identical(got, list(status = 0L, log = character()))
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
