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
  lines <- r_code_lines(counters, counts, c("R/f.R" = text))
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

test_that("a run's counts give the lines that ran, and a function that is gone once R is built is left out", {
  dir <- withr::local_tempdir()
  files <- c("R/a.R" = "f <- function(x) {\n  x\n  if (x)\n    stop(x)\n}\ng <- function(x)\n  c(x)\n", "R/b.R" = "h <- function(x) { c(x); x }\n")
  for (f in names(files)) {
    dir.create(file.path(dir, "stats", "R"), recursive = TRUE, showWarnings = FALSE)
    cat(files[[f]], file = file.path(dir, "stats", f))
  }
  counters <- r_code_package(as.list(files), "stats", "2.15.3")$counters
  expect_identical(nrow(counters), 6L)
  # 8 bytes a number, the lowest first: 1, 0, 256, 0, 2, 0.
  write <- function(run, ...) writeBin(as.raw(unlist(lapply(c(...), function(n) c(n %% 256, n %/% 256, rep(0, 6))))), file.path(dir, paste0("counts-", run)))
  write("start", 0, 0, 0, 0, 0, 0)
  write("examples", 1, 256, 0, 0, 2, 0)
  write("tests", 1, 1, 1, 1, 0, 0)
  expect_identical(r_code_counts(file.path(dir, "counts-examples"), 6L), c(1, 256, 0, 0, 2, 0))
  expect_error(r_code_counts(file.path(dir, "counts-examples"), 7L), "7 counters")
  lines <- r_code_all_lines(counters, dir, dir)
  expect_identical(lines$line, c(2L, 3L, 4L, 6L, 7L, 1L))
  # Line 1 of b.R has an expression that the examples didn't run.
  expect_identical(lines$examples, c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE))
  expect_identical(lines$tests, c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_false(any(lines$start))
  expect_identical(r_code_table(lines, "2.15.3")[5:6], c("| all | 6 | 33.3 | 83.3 | 83.3 |", "| stats | 6 | 33.3 | 83.3 | 83.3 |"))
  writeLines(c("stats\tf", "stats\th"), file.path(dir, "names.tsv"))
  expect_message(lines <- r_code_all_lines(counters, dir, dir), "1 counters are in 1 functions .*: stats g")
  expect_identical(lines$line, c(2L, 3L, 4L, 1L))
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

test_that("a function that took another name while R was built counts, and the one whose name it took doesn't", {
  counters <- data.frame(package = "methods", id = 1:8, functions = c("make", "make", ".make", "init", "only", "x y", ".last", "last"), stringsAsFactors = FALSE)
  there <- withr::local_tempfile()
  # init is a generic now, made by a function that is still there under its own name, .last.
  writeLines(c("methods\tmake\t3", "methods\tinit\t7", "methods\t.last\t7", "methods\tlast\t8", "stats\tonly\t"), there)
  expect_identical(r_code_gone(counters, there), c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE))
  expect_false(any(r_code_gone(counters, paste0(there, "-none"))))
})

test_that("of code for one system only, the branch for Linux counts", {
  of <- function(text) r_code_package(list("R/a.R" = text), "utils", "2.15.3")$counters$first_line
  expect_identical(of("if(substr(R.version$os, 1L, 6L) != \"darwin\") {\nf <- function(x)\n  c(x)\n} else {\nf <- function(x)\n  c(x, 2)\n}\n"), 2L)
  expect_identical(of("if(.Platform$GUI == \"AQUA\") {\nf <- function(x)\n  c(x)\n} else {\nf <- function(x)\n  c(x, 2)\n}\n"), 5L)
  expect_identical(of("f <- function(x)\n  c(x)\nif(FALSE)\nf <- function(x)\n  c(x, 2)\n"), 1L)
})

test_that("R starts with as much more memory as its counters take", {
  text <- "#ifndef R_NSIZE\n#define\tR_NSIZE\t\t200000L\t\t/* number of cons cells */\n#endif\n#define\tR_VSIZE\t\t2000000L\t/* vector heap size in bytes */\n"
  expect_identical(r_code_memory(text, 1000L, "1.2"), "#ifndef R_NSIZE\n#define\tR_NSIZE\t\t206000L\t\t/* number of cons cells */\n#endif\n#define\tR_VSIZE\t\t2032000L\t/* vector heap size in bytes */\n")
  # Before 1.2.0 it can't grow, and gets so much that it is hardly ever cleared.
  for (release in c("0.49", "0.50-a4", "1.0", "1.1.1")) {
    expect_match(r_code_memory(text, 1000L, release), "R_NSIZE\t\t10000000L.*R_VSIZE\t\t500000000L")
  }
  expect_error(r_code_memory("x", 1L, "1.2"), "R_NSIZE")
})

test_that("earliest_r.sh has each of its steps once, and takes the counters' numbers from the functions that are there", {
  script <- readLines("../../scripts/earliest_r.sh", encoding = "UTF-8")
  steps <- grep("^[a-z_]+\\(\\) \\{", script, value = TRUE)
  expect_identical(anyDuplicated(sub("\\(.*", "", steps)), 0L)
  at <- grep("perl -ne 'chomp; if (/^\\@\\@NAME", script, fixed = TRUE)
  expect_length(at, 1L)
  dir <- withr::local_tempdir()
  writeLines(c("@@NAME base a", "@@NAME base b c", "@@NAME base a", "{", " .COUNT(1e+05)", " x; .COUNT(17); .COUNT(3)"), file.path(dir, "names"))
  writeLines(c(paste0("O=", dir), gsub("/tmp/names", file.path(dir, "names"), script[at + 0:1], fixed = TRUE)), file.path(dir, "run.sh"))
  system2("bash", file.path(dir, "run.sh"))
  expect_identical(readLines(file.path(dir, "names.tsv")), c("base\ta\t1e+05 17 3", "base\tb c\t"))
})
