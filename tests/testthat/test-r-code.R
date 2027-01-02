# The R code of R before 3.0.0, counted by covr's rules in R's own source text (scripts/r_code.R).

#' A file's text with its counters, and the counters.
marked <- function(text, package = "stats", release = "2.15.3") {
  counters <- r_code_counters(text, "R/f.R", package, release)
  list(text = r_code_mark(text, counters), counters = counters)
}
#' The values of `calls`, run in the text `text`, where a counter does what scripts/r_code_counter.c does, and how often
#' each counter was called. The counter is a function here, as the C code is part of the old R alone.
ran <- function(text, calls, n = 0L) {
  seen <- new.env()
  seen$counts <- integer(n)
  env <- new.env(parent = globalenv())
  env$.COUNT <- function(i) {
    seen$counts[i + 1] <- seen$counts[i + 1] + 1L
    NULL
  }
  eval(parse(text = text), env)
  values <- lapply(calls, function(call) withVisible(eval(parse(text = call)[[1]], env)))
  list(values = values, counts = seen$counts)
}
#' The same calls give the same values, visible or not, with and without counters.
expect_same_values <- function(text, calls, ...) {
  m <- marked(text, ...)
  after <- ran(m$text, calls, nrow(m$counters))
  expect_identical(after$values, ran(text, calls)$values)
  invisible(c(m, after))
}

test_that("a statement and the parts of an if or a loop get a counter, in the same line", {
  text <- paste("f <- function(x, n = if (TRUE) 1 else 2) {", "    y <- x + n", "    if (y > 2)", "        y <- 0 # back", "    else y",
                "    for (i in 1:2) y <- y + i", "    while (y < 9) { y <- y + 1 }", "    y", "}", "", sep = "\n")
  m <- expect_same_values(text, c("f(1)", "f(5)"))
  expect_identical(strsplit(m$text, "\n")[[1]], c(
    "f <- function(x, n = if (TRUE) 1 else 2) {",
    "    .COUNT(0); y <- x + n",
    "    if ({.COUNT(1); y > 2})",
    "        {.COUNT(2); y <- 0} # back",
    "    else {.COUNT(3); y}",
    "    for (i in {.COUNT(4); 1:2}) {.COUNT(5); y <- y + i}",
    "    while ({.COUNT(6); y < 9}) { .COUNT(7); y <- y + 1 }",
    "    .COUNT(8); y",
    "}"))
  expect_identical(m$counters$first_line, c(2L, 3L, 4L, 5L, 6L, 6L, 7L, 7L, 8L))
  expect_identical(m$counts[c(1, 3, 4, 6, 9)], c(2L, 1L, 1L, 4L, 2L))
})

test_that("a function without braces is counted as a whole, and its branches by themselves", {
  m <- expect_same_values("f <- function(x) x + 1\ng <- function(x)\n    if(x) 'a' else invisible('b')\n", c("f(1)", "g(TRUE)", "g(FALSE)"))
  expect_identical(m$text, "f <- function(x) {.COUNT(0); x + 1}\ng <- function(x)\n    {.COUNT(1); if({.COUNT(2); x}) {.COUNT(3); 'a'} else {.COUNT(4); invisible('b')}}\n")
  # covr gives the whole function for its place, and the counter goes before its body.
  expect_identical(unlist(m$counters[2, c("first_line", "first_byte", "last_line", "last_byte", "from_line", "from_byte")], use.names = FALSE), c(2L, 6L, 3L, 33L, 3L, 5L))
  expect_identical(m$counts, c(1L, 2L, 2L, 1L, 1L))
})

test_that("an if on a line with a tab is counted as covr does it: as one statement", {
  m <- expect_same_values("f <- function(x) {\n\tif (x) 1 else 2\n\tx\n}\n", c("f(TRUE)", "f(FALSE)"))
  expect_identical(m$text, "f <- function(x) {\n\t.COUNT(0); if (x) 1 else 2\n\t.COUNT(1); x\n}\n")
  # The if is found here, and its branches are behind tabs.
  m <- expect_same_values("f <- function(x) {\n    if (x)\n\t1\n    else if (!x)\n  \t  2\n    else 3\n}\n", c("f(TRUE)", "f(FALSE)"))
  expect_identical(m$text, "f <- function(x) {\n    if ({.COUNT(0); x})\n\t{.COUNT(1); 1}\n    else if ({.COUNT(2); !x})\n  \t  {.COUNT(3); 2}\n    else {.COUNT(4); 3}\n}\n")
  expect_identical(m$counters$first_byte, c(9L, 9L, 14L, 11L, 10L))
})

test_that("switch() keeps its values, the ones that fall through and the one without a name", {
  text <- "f <- function(x, ...) switch(x, a =, b = 1, c = { 2 }, if (x == 'd') 3 else stop('no ', x))\ng <- function(x) switch(x, a = 1)\n"
  m <- expect_same_values(text, c("f('a')", "f('b')", "f('c')", "f('d')", "g('z')", "try(f('e'), silent = TRUE)[1]"))
  expect_match(m$text, "switch({.COUNT(1); x}, a =, b = {.COUNT(2); 1}, c = { .COUNT(3); 2 }", fixed = TRUE)
})

test_that("what looks at its own call, arguments and exit gives the same with counters", {
  text <- paste("f <- function(x, type = c('one', 'two')) {", "    type <- match.arg(type)", "    on.exit(cat(''))",
                "    if (missing(x)) return(sys.call())", "    if (nargs() > 1) type else substitute(x)", "}",
                "fib <- function(n) if (n < 2) n else Recall(n - 1) + Recall(n - 2)",
                "h <- function(x) UseMethod('h')", "h.default <- function(x) invisible(x)",
                "h.odd <- function(x) { class(x) <- NULL; NextMethod() }", sep = "\n")
  expect_same_values(text, c("f()", "f(a + b)", "f(1, 'two')", "fib(7)", "h(1)", "h(structure(2, class = 'odd'))"))
})

test_that("code over several lines inside a pair of brackets still is one expression", {
  text <- paste("f <- function(a, b) {", "    if (a", "        && b", "        ) 'both' else 'no'", "}", "g <- function(a) sum(1, if (a) 2", "    else 3)", sep = "\n")
  m <- expect_same_values(text, c("f(TRUE, TRUE)", "f(TRUE, FALSE)", "g(TRUE)", "g(FALSE)"))
  expect_match(m$text, "if ({.COUNT(0); (a\n        && b)}\n", fixed = TRUE)
})

test_that("the lines stay, whatever is in a comment or a text", {
  text <- "# if (a) b\nf <- function(x) {\n\t# \xe9t\xe9 'open\n\tif (x == \"\\.a_b # no\") '\xfc' else `a b`(x)   # {\n\n}"
  m <- marked(text)
  expect_identical(charToRaw(m$text), charToRaw(
    "# if (a) b\nf <- function(x) {\n\t# \xe9t\xe9 'open\n\t.COUNT(0); if (x == \"\\.a_b # no\") '\xfc' else `a b`(x)   # {\n\n}"))
})

test_that("up to 1.7.1 an underscore assigns, and later it is part of a name", {
  text <- "f <- function(x) {\n  y_x+1; if(y > 2) y _ 0 # a_b\n  y\n}\n"
  m <- marked(text, release = "1.0")
  expect_identical(m$text, "f <- function(x) {\n  .COUNT(0); y_x+1; if({.COUNT(1); y > 2}) {.COUNT(2); y _ 0} # a_b\n  .COUNT(3); y\n}\n")
  expect_identical(marked("f <- function(a_b) a_b\n")$text, "f <- function(a_b) {.COUNT(0); a_b}\n")
  expect_error(marked(text), "R/f.R")
})

test_that("two comparisons in a row, which R once allowed, are read, and stay in the text", {
  text <- "f <- function(x, n) {\n  if (all(0 <= x <= n)) x; n\n}\n"
  m <- r_code_package(list("R/f.R" = text), "base", "1.0")
  expect_identical(m$text[["R/f.R"]], "f <- function(x, n) {\n  if ({.COUNT(0); all(0 <= x <= n)}) {.COUNT(1); x}; .COUNT(2); n\n}\n")
  expect_error(marked("f <- function(x) {\n  x )\n}\n"), "R/f.R of R 2.15.3 can't be read")
})

test_that("the functions are those that covr counts", {
  counted <- function(text, package = "stats") nrow(r_code_counters(text, "R/f.R", package, "2.15.3"))
  # Without code of its own, or looked at by R's tests.
  expect_identical(counted("f <- function(x) UseMethod('f')\ng <- function(x) { UseMethod('g') }\nh <- function() NULL\npbinom <- function(q) q\n"), 0L)
  # Made by a call.
  expect_identical(counted("f <- local({ a <- 1; h <- function() a; function() a })\n"), 1L)
  expect_identical(counted("f <- if (.Platform$OS.type == 'windows') function() a else { function() b }\n"), 1L)
  expect_identical(counted("f <- if (here) function() a else function() b\n"), 2L)
  expect_identical(counted("f <- structure(function(x) x, class = 'selfStart', initial = function(y) y)\n"), 1L)
  expect_identical(counted("if (TRUE) {\n  f <- function(x) x\n}\n"), 1L)
  expect_identical(counted("setMethod('show', 'mle', function(object) { 1; 2 })\n"), 2L)
  # base's are found by their names alone.
  expect_identical(counted("f <- local({ function() a })\nassign('g', function() a)\nh <- k <- function() a\n", "base"), 1L)
  # Not code of a function.
  expect_identical(counted("x <- if (a) 1 else 2\nl <- list(f = function() a)\n"), 0L)
})

test_that("only the last function of a name is counted", {
  files <- list("R/a.R" = "f <- function() a\ng <- function() b\n", "R/b.R" = "f <- function() { a; b }\n")
  m <- r_code_package(files, "stats", "2.15.3")
  expect_identical(paste(m$counters$file, m$counters$functions), c("R/a.R g", "R/b.R f", "R/b.R f"))
  expect_identical(m$counters$id, 0:2)
  expect_identical(m$text[["R/b.R"]], "f <- function() { .COUNT(1); a; .COUNT(2); b }\n")
})

test_that("a file whose code is another one with its counters stops the run", {
  text <- "f <- function(x, y = c(1, 2), ...) {\n    z <- x[1, ]\n    if (y) z else NULL\n    function(a, b = { 1 }) if (a\n  && b) NULL\n}\n"
  m <- marked(text)
  m$counters$id <- seq_len(nrow(m$counters)) - 1L
  expect_no_error(r_code_check(text, m$text, m$counters, "R/f.R", "2.15.3"))
  for (wrong in c(sub("x[1, ]", "x[2, ]", m$text, fixed = TRUE), sub("}\n$", "}\n\n", m$text), sub("if (", "if ((", m$text, fixed = TRUE),
                  sub(".COUNT(0); ", ".COUNT(0); .COUNT(0) + 1; ", m$text, fixed = TRUE))) {
    expect_error(r_code_check(text, wrong, m$counters, "R/f.R", "2.15.3"), "R/f.R")
  }
})

test_that("lines are counted as covr counts them", {
  text <- paste("f <- function(x) {", "    # a comment", "    y <- c(x,", "           1)", "    if (x > 1) stop('a') else 2", "    for (i in 1) {", "        y", "    }",
                "}", "g <- function() f(1)", sep = "\n")
  counters <- r_code_counters(text, "R/f.R", "stats", "2.15.3")
  counts <- as.integer(!grepl("stop|function\\(\\) f", vapply(seq_len(nrow(counters)), function(i) substring(strsplit(text, "\n")[[1]][counters$first_line[i]],
    counters$first_byte[i], counters$last_byte[i]), "")))
  lines <- r_code_lines(r_code_coverage(cbind(counters, file = "R/f.R"), counts, c("R/f.R" = text)))
  cov <- covr::code_coverage(text, "f(1)")
  theirs <- stats::aggregate(value ~ line, covr::tally_coverage(cov), min)
  expect_identical(lines$line, as.integer(theirs$line))
  expect_identical(lines$run, theirs$value > 0)
  expect_identical(lines$line, c(3L, 4L, 5L, 6L, 7L, 10L))
  expect_identical(lines$run, c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE))
})

test_that("the counter goes into the table of R's own functions, once", {
  old <- "#include \"Defn.h\"\nFUNTAB R_FunTab[] =\n{\n{\"proc.time\",\tdo_proctime,\t0,\t1,\t0,\tPP_FUNCALL,\t0},\n};\n"
  new <- r_code_primitive(old, "static int x;\n")
  expect_match(new, "{\".COUNT\",\tdo_COUNT,\t0,\t0,\t1,\tPP_FUNCALL,\t0},\n{\"proc.time\"", fixed = TRUE)
  expect_match(new, "static int x;\nFUNTAB R_FunTab[] =", fixed = TRUE)
  expect_match(new, "^#include <sys/mman.h>")
  expect_error(r_code_primitive("FUNTAB R_FunTab[] =\n", "static int x;\n"), "proc.time")
})

test_that("the lines that covr leaves out of a share are found in the C and Fortran code, by its own rule", {
  dir <- withr::local_tempdir()
  for (f in c("src/main/a.c", "src/library/stats/src/b.f", "src/main/notes.txt")) dir.create(dirname(file.path(dir, f)), recursive = TRUE, showWarnings = FALSE)
  writeLines(c("int f(int x)", "{", "  if (x) {", "    return 1;", "  } else", "    return 2; /* \xe9 */", "}"), file.path(dir, "src/main/a.c"), useBytes = TRUE)
  writeLines(c("      subroutine b", "      end"), file.path(dir, "src/library/stats/src/b.f"))
  writeLines("{", file.path(dir, "src/main/notes.txt"))
  got <- r_code_no_lines(dir)
  expect_identical(got$lines[match(c("src/main/a.c", "src/library/stats/src/b.f"), got$file)], c("2 5 7", ""))
  expect_identical(nrow(got), 2L)
})

#' A release's folder as scripts/earliest_r.sh leaves it: two files of stats with six counters, and the numbers of them
#' after each run, or those in `numbers`. `names` are the lines of names.tsv.
counted <- function(release = "2.15.3", names = c("stats\tf\t0 1 2\t4", "stats\tg\t3\t1", "stats\th\t4 5\t1"), runs = c("start", "examples", "tests", "recommended", "packages"), numbers = list(),
                    files = c("R/a.R" = "f <- function(x) {\n  x\n  if (x)\n    stop(x)\n}\ng <- function(x)\n  c(x)\n", "R/b.R" = "h <- function(x) { c(x); x }\n"),
                    env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(dir, "stats", "R"), recursive = TRUE)
  for (f in names(files)) cat(files[[f]], file = file.path(dir, "stats", f))
  package <- r_code_package(as.list(files), "stats", release)
  # 8 bytes a number, the lowest first.
  numbers <- utils::modifyList(list(start = rep(0, 6), examples = c(1, 256, 0, 0, 2, 0), tests = c(1, 1, 1, 0, 0, 0), recommended = c(1, 1, 1, 1, 0, 0), packages = c(1, 1, 1, 1, 0, 3)), numbers)
  for (run in runs) writeBin(as.raw(unlist(lapply(numbers[[run]], function(n) c(n %% 256, n %/% 256, rep(0, 6))))), file.path(dir, paste0("counts-", run)))
  writeLines(names, file.path(dir, "names.tsv"))
  defined <- data.frame(package = "stats", name = package$defined, outside = FALSE)
  list(dir = dir, counters = package$counters, results = function(outside = character()) {
    r_code_results(package$counters, dir, dir, release, rbind(defined, data.frame(package = rep("stats", length(outside)), name = outside, outside = rep(TRUE, length(outside)))))
  })
}

test_that("a run's counts give lines, packages, files and functions", {
  x <- counted()
  expect_identical(nrow(x$counters), 6L)
  expect_identical(r_code_counts(file.path(x$dir, "counts-examples"), 6L), c(1, 256, 0, 0, 2, 0))
  expect_error(r_code_counts(file.path(x$dir, "counts-examples"), 7L), "7 counters")
  got <- x$results()
  expect_identical(got$lines$line, c(2L, 3L, 4L, 6L, 7L, 1L))
  # Line 1 of b.R has an expression that the examples didn't run, and another one that the tests didn't.
  expect_identical(got$lines$examples, c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE))
  expect_identical(got$lines$tests, c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_identical(got$lines$packages, c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE))
  # From 2.0.0 on the tests are those with the checks of R's own packages.
  expect_identical(got$packages, data.frame(package = "stats", lines_total = 6L, examples_covered = 2L, tests_covered = 5L, either_covered = 5L,
                                            expr_total = 6L, expr_covered = 5L))
  expect_identical(got$files[c("package", "file", "lines_total", "lines_covered")],
                   data.frame(package = "stats", file = c("R/a.R", "R/b.R"), lines_total = c(5L, 1L), lines_covered = c(5L, 0L)))
  expect_identical(got$functions$label, c("f", "g", "h"))
  expect_identical(got$functions$lines_total, c(3L, 2L, 1L))
  expect_identical(nrow(got$differences), 0L)
})

test_that("before 2.0.0 the tests are R's own, and without any the tests have no figure", {
  got <- counted("1.9.1", runs = c("start", "examples", "tests"))$results()
  expect_identical(got$packages$tests_covered, 3L)
  got <- counted("0.60", runs = c("start", "examples"))$results()
  expect_identical(got$packages[c("lines_total", "examples_covered", "tests_covered", "either_covered", "expr_covered")],
                   data.frame(lines_total = 6L, examples_covered = 2L, tests_covered = NA_integer_, either_covered = 2L, expr_covered = NA_integer_))
  expect_null(got$files)
  expect_null(got$functions)
  # Line 7 ran in the examples alone, and the tests ran two lines more than the examples: either is none of the two.
  got <- counted("1.9.1", runs = c("start", "examples", "tests"), numbers = list(examples = c(1, 1, 0, 5, 2, 0), tests = c(1, 1, 1, 0, 0, 3)))$results()
  expect_identical(got$lines[c("line", "examples", "tests")], data.frame(line = c(2L, 3L, 4L, 6L, 7L, 1L), examples = c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE), tests = c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)))
  expect_identical(got$packages[c("examples_covered", "tests_covered", "either_covered")], data.frame(examples_covered = 4L, tests_covered = 3L, either_covered = 5L))
  # A step that left no counts stops it.
  expect_error(counted(runs = c("start", "examples", "tests", "recommended"))$results(), "no counts of its R code for: packages")
  expect_error(counted("1.9.1", runs = c("examples", "tests"))$results(), "for: start")
})

test_that("a function that is gone once R is built is left out, and one that is new has no counter: both are said", {
  got <- counted(names = c("stats\tf\t0 1 2\t4", "stats\th\t4 5\t1", "stats\tmade\t\t7", "stats\tgeneric\t\t0", "stats\tdata\t\t0"))$results()
  expect_identical(got$lines$line, c(2L, 3L, 4L, 1L))
  expect_identical(got$differences, data.frame(package = "stats", name = c("g", "made"), what = c("gone", "new"), lines = c(2L, 7L)))
  # In 1.5.0 the definition of a class is a function to R. It is no code of a file.
  got <- counted(names = c("stats\tf\t0 1 2\t4", "stats\tg\t3\t3", "stats\th\t4 5\t1", "stats\t.__C__name\t\t1"))$results()
  expect_identical(nrow(got$differences), 0L)
})

test_that("a function that has counters in the source and none in the R that was built is said too", {
  # As when the source has it twice, and the counters are in the one that isn't built. covr counts what is built, so their
  # lines are in no count.
  x <- counted(names = c("stats\tf\t0 1 2\t4", "stats\tg\t\t3", "stats\th\t4 5\t1"))
  got <- x$results()
  expect_identical(got$differences, data.frame(package = "stats", name = "g", what = c("gone", "new"), lines = 2:3))
  expect_identical(got$functions$label, c("f", "h"))
  # The one that is built is known when it is from a file that covr doesn't count, as lazyLoad in 2.0.0, which base's loader
  # script defines too.
  expect_identical(x$results(outside = "g")$differences$what, "gone")
  # So is one in whose place R has another function's code, as with asMethodDefinition in methods. What makes that function
  # when methods is built has the counters that are in it.
  got <- counted(names = c("stats\tf\t0 1 2\t4", "stats\tg\t4 5\t1", "stats\th\t4 5\t1"))$results()
  expect_identical(got$differences, data.frame(package = "stats", name = "g", what = "gone", lines = 2L))
  expect_identical(got$packages$lines_total, 4L)
  # One that became a generic has no code of its own. What it was is its default method, and still runs.
  expect_identical(nrow(counted(names = c("stats\tf\t0 1 2\t4", "stats\tg\t\t0", "stats\th\t4 5\t1"))$results()$differences), 0L)
})

test_that("a function has the name that covr has for it", {
  # The last of its names once R is built, and a method by its generic and its classes.
  names <- c("stats\tf\t0 1 2\t4", "stats\tF2\t0 1 2\t4", "stats\tg\t3\t1", "stats\tg2\t3\t1", "stats\th\t4 5\t1")
  expect_identical(counted(names = names)$results()$functions$label, c("f", "g2", "h"))
  label <- function(text, package = "stats4") unique(r_code_counters(text, "R/a.R", package, "2.15.3")$label)
  expect_identical(label("setMethod('show', 'mle', function(object) c(object))\n"), "show,mle-method")
  expect_identical(label("setMethod('plot', signature(x = 'profile.mle', y = 'missing'), function(x, y) c(x))\n"), "plot,profile.mle,missing-method")
  expect_identical(label("setGeneric('coef', function(object) c(object))\n"), "coef")
  expect_identical(label("setReplaceMethod('$', 'a', function(x, name, value) c(x))\n"), "$<-,a-method")
  expect_identical(label("setAs('a', 'b', function(from) c(from))\n"), "coerce,a,b-method")
  expect_identical(label("f <- function(envir) setMethod('Ops', c('array', 'array'), function(e1, e2) c(e1), where = envir)\n", "methods"), c("f", "Ops,array,array-method"))
  expect_identical(label(".envRefMethods <- list(copy = function() c(1), show = function() c(2))\n", "methods"), c("copy", "show"))
})

test_that("the files are those that the build joins, in each layout that R's source has had", {
  dir <- withr::local_tempdir()
  for (f in c("base/R/b.R", "base/R/B.R", "base/R/unix/u.R", "base/R/windows/w.R", "tcltk/R/unix/zzz.R", "tcltk/R/unix/zzzstub.R", "eda/funs/line", "mva/R/dist",
              "mva/R/dist~", "mva/R/system.unix", "mva/R/system.win", "profile/Common.R", "datasets/R/zzz.R", "Recommended/x.tgz", "Makefile.in")) {
    dir.create(dirname(file.path(dir, "src/library", f)), recursive = TRUE, showWarnings = FALSE)
    file.create(file.path(dir, "src/library", f))
  }
  # B.R and b.R are one file on a Mac.
  files <- r_code_files(dir)
  expect_setequal(tolower(files$base), c("r/b.r", "r/unix/u.r"))
  expect_identical(files[sort(names(files)) != "base"], list(eda = "funs/line", mva = c("R/dist", "R/system.unix"), tcltk = "R/unix/zzz.R"))
})

test_that("of the files for one system each, which are in one folder up to 0.65.1, the one for Linux counts, and comes last", {
  library <- file.path(withr::local_tempdir(), "src/library/base/R")
  dir.create(library, recursive = TRUE)
  of <- function(...) {
    unlink(file.path(library, "*"))
    file.create(file.path(library, c(...)))
    r_code_files(dirname(dirname(dirname(dirname(library)))))$base
  }
  # So do their Makefiles: all files but system.*, and then system.unix.
  expect_identical(of("as", "system.unix", "system.win", "windows"), c("R/as", "R/windows", "R/system.unix"))
  expect_identical(of("as.R", "system.unix.R", "system.win.R", "windows.R"), c("R/as.R", "R/windows.R", "R/system.unix.R"))
  expect_identical(of("as.R", "system.mac.R", "system.unix.R", "time.R"), c("R/as.R", "R/time.R", "R/system.unix.R"))
})

test_that("a function that took another name while R was built counts, and the one whose name it took doesn't", {
  counters <- data.frame(package = "methods", id = 1:8, functions = c("make", "make", ".make", "init", "only", "x y", ".last", "last"), stringsAsFactors = FALSE)
  path <- withr::local_tempfile()
  # init is a generic now, made by a function that is still there under its own name, .last. A generic has 0 lines here.
  writeLines(c("methods\tmake\t3\t1", "methods\tinit\t7\t0", "methods\t.last\t7\t1", "methods\tlast\t8\t1", "stats\tonly\t\t0", "stats\tbig\t1e+05 17\t2"), path)
  there <- r_code_there(path)
  # One that only hands on keeps its counters, also with a counter of another one in it, and one whose code is another's
  # doesn't.
  other <- data.frame(package = "stats", id = 1:4, functions = c("only", "made", "init", "taken"), stringsAsFactors = FALSE)
  there <- rbind(there, data.frame(package = "stats", name = c("made", "init", "taken"), ids = I(list(integer(), 9L, 9L)), size = c(9L, 0L, 9L)))
  expect_identical(r_code_gone(other, there), c(FALSE, TRUE, FALSE, TRUE))
  expect_identical(there$ids[5:6], list(integer(), c(100000L, 17L)))
  expect_identical(r_code_gone(counters, there), c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE))
  # Of a package that isn't in the file nothing is known.
  expect_false(any(r_code_gone(transform(counters, package = "utils"), there)))
})

test_that("of code for one system only, the branch for Linux counts", {
  of <- function(text) r_code_package(list("R/a.R" = text), "utils", "2.15.3")$counters$first_line
  expect_identical(of("if(substr(R.version$os, 1L, 6L) != \"darwin\") {\nf <- function(x)\n  c(x)\n} else {\nf <- function(x)\n  c(x, 2)\n}\n"), 2L)
  expect_identical(of("if(.Platform$GUI == \"AQUA\") {\nf <- function(x)\n  c(x)\n} else {\nf <- function(x)\n  c(x, 2)\n}\n"), 5L)
  expect_identical(of("f <- function(x)\n  c(x)\nif(FALSE)\nf <- function(x)\n  c(x, 2)\n"), 1L)
})

test_that("from 1.2.0 on R starts with as much more memory as its counters take", {
  text <- "#ifndef R_NSIZE\n#define\tR_NSIZE\t\t200000L\t\t/* number of cons cells */\n#endif\n#define\tR_VSIZE\t\t2000000L\t/* vector heap size in bytes */\n"
  more <- "#ifndef R_NSIZE\n#define\tR_NSIZE\t\t200006L\t\t/* number of cons cells */\n#endif\n#define\tR_VSIZE\t\t2000032L\t/* vector heap size in bytes */\n"
  expect_identical(r_code_memory(text, 1L), more)
  expect_error(r_code_memory("x", 1L), "R_NSIZE")
  source_of <- function(release) {
    dir <- withr::local_tempdir(.local_envir = parent.frame())
    for (f in c("src/main", "src/include", "src/library/eda/R", "src/library/profile", "src/library/base")) dir.create(file.path(dir, f), recursive = TRUE)
    cat("\nFUNTAB R_FunTab[] =\n{\n{\"proc.time\",\tdo_proctime,\t0,\t1,\t0,\tPP_FUNCALL,\t0},\n};\n", file = file.path(dir, "src/main/names.c"))
    cat(text, file = file.path(dir, "src/include/Defn.h"))
    cat("line <- function(x) c(x)\nNROW <- function(x) NULL\n", file = file.path(dir, "src/library/eda/R/line.R"))
    # What base has from there has no counter, as with covr.
    cat("### a comment\n.First.sys <- function()\n{\n    f <- function(x) x\n}\nlocal({a <- 1})\n", file = file.path(dir, "src/library/profile/Common.R"))
    cat("lazyLoad <- function(filebase) {\n}\n.Internal(eval(1))\n", file = file.path(dir, "src/library/base/baseloader.R"))
    counters <- r_code_release(dir, release, "")
    expect_identical(attr(counters, "defined"), data.frame(package = c("eda", "eda", "base", "base"), name = c("line", "NROW", ".First.sys", "lazyLoad"),
                                                           outside = c(FALSE, FALSE, TRUE, TRUE)))
    readChar(file.path(dir, "src/include/Defn.h"), 1e4)
  }
  expect_identical(source_of("1.2"), more)
  # Before that, scripts/earliest_r_source.pl gives it all at once.
  expect_identical(source_of("1.1.1"), text)
})

#' Runs a function of scripts/earliest_r.sh by itself, with `B`, `O` and `V` as it has them.
of_script <- function(name, dir, release = "2.15.3") {
  script <- readLines(test_path("..", "..", "scripts", "earliest_r.sh"), encoding = "UTF-8")
  from <- function(n) grep(paste0("^", n, "\\(\\) \\{"), script)
  one <- function(n) {
    at <- from(n)
    script[at:(if (grepl("}$", script[at])) at else at + which(script[-seq_len(at)] == "}")[1])]
  }
  run <- withr::local_tempfile(fileext = ".sh")
  writeLines(c(sprintf("V=%s; B=%s; O=%s", release, dir, dir), grep("^IFS=", script, value = TRUE), one("before"), one("stop"), one(name), name), run)
  log <- suppressWarnings(system2("bash", run, stdout = TRUE, stderr = TRUE))
  list(status = c(attr(log, "status"), 0L)[1], log = as.character(log))
}

test_that("R's two tests that look at R's own functions know the counters", {
  dir <- withr::local_tempdir()
  for (d in c("tests", "src/library/compiler/tests")) dir.create(file.path(dir, d), recursive = TRUE)
  primitives <- file.path(dir, "tests/primitives.R")
  basics <- file.path(dir, "src/library/compiler/tests/basics.R")
  as_it_is <- c("ff <- ls(\"package:base\", all.names=TRUE)", "ff <- ff[sapply(ff, function(x) is.primitive(get(x, \"package:base\")))]", "ff4 <- names(methods:::.BasicFunsList)")
  simple <- c("stopifnot(all(sapply(compiler:::safeStatsInternals,", "                     function(f)", "                     compiler:::is.simpleInternal(get(f, \"package:stats\")))))")
  writeLines(as_it_is, primitives)
  writeLines(simple, basics)
  got <- of_script("tests_know_counters", dir)
  expect_identical(got$status, 0L, info = got$log)
  expect_identical(readLines(primitives)[c(1, 3)], c("ff <- setdiff(ls(\"package:base\", all.names=TRUE), \".COUNT\")", "ff4 <- setdiff(names(methods:::.BasicFunsList), \".COUNT\")"))
  expect_identical(readLines(primitives)[2], as_it_is[2])
  # What the changed line looks at is the function without its counter, and one that has none stays as it is.
  changed <- readLines(basics)
  expect_identical(changed[1:2], simple[1:2])
  seen <- parse(text = sub("^ *compiler:::is.simpleInternal[(](.*)[)]{4}$", "\\1", changed[3]))[[1]]
  looked_at <- function(f) deparse(body(eval(seen, list(f = "f", get = function(...) f))))
  expect_identical(looked_at(function(x) {.COUNT(7); .Internal(pgamma(x))}), c("{", "    .Internal(pgamma(x))", "}"))
  expect_identical(looked_at(function(x) .Internal(pgamma(x))), ".Internal(pgamma(x))")
  # R 2.5 writes it with two colons, and R 3.0.0 doesn't ask it of stats.
  writeLines(sub(":::", "::", as_it_is), primitives)
  writeLines("# none", basics)
  expect_identical(of_script("tests_know_counters", dir, "3.0.0")$status, 0L)
  expect_identical(readLines(primitives)[3], "ff4 <- setdiff(names(methods::.BasicFunsList), \".COUNT\")")
  # A test that isn't as expected stops the release.
  expect_match(of_script("tests_know_counters", dir)$log, "basics.R is not as expected", all = FALSE)
  writeLines(as_it_is[-3], primitives)
  expect_match(of_script("tests_know_counters", dir)$log, "primitives.R is not as expected", all = FALSE)
})

test_that("earliest_r.sh has each of its steps once, and takes the counters' numbers from the functions that are there", {
  script <- readLines(test_path("..", "..", "scripts", "earliest_r.sh"), encoding = "UTF-8")
  steps <- grep("^[a-z_]+\\(\\) \\{", script, value = TRUE)
  expect_identical(anyDuplicated(sub("\\(.*", "", steps)), 0L)
  at <- grep("perl -ne 'chomp; if (/^\\@\\@NAME", script, fixed = TRUE)
  expect_length(at, 1L)
  dir <- withr::local_tempdir()
  writeLines(c("@@NAME base a", "@@NAME base b c", "@@NAME base g", "@@NAME base a", "{", " .COUNT(1e+05)", " x; .COUNT(17); .COUNT(3)",
               "@@NAME base g", "UseMethod(\"g\")"), file.path(dir, "names"))
  writeLines(c(paste0("O=", dir), gsub("/tmp/names", file.path(dir, "names"), script[at + 0:1], fixed = TRUE)), file.path(dir, "run.sh"))
  system2("bash", file.path(dir, "run.sh"))
  expect_identical(readLines(file.path(dir, "names.tsv")), c("base\ta\t1e+05 17 3\t3", "base\tb c\t\t0", "base\tg\t\t0"))
})
