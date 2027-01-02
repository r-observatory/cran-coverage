# scripts/earliest_r.sh, which runs a release's examples and tests inside Debian 5, here with R's makefiles and R itself
# played by small stand-ins: what it notes of runs that stop, and that it goes on after them.

#' Runs a step of earliest_r.sh for `release`, in a new folder in place of /w. `files` are those of the build, by path,
#' and `r` is what bin/R does, as lines of bash. Gives the exit status, the output, and the lines of facts.tsv.
container_step <- function(step, release, files, r) {
  root <- normalizePath(withr::local_tempdir())
  for (d in c("bin", "tmp", "scripts", "out/failed", "src/bin")) dir.create(file.path(root, d), recursive = TRUE)
  file.copy(test_path("..", "..", "scripts", "earliest_r_pages.pl"), file.path(root, "scripts"))
  text <- readLines(test_path("..", "..", "scripts", "earliest_r.sh"))
  text <- gsub("/w/", paste0(root, "/"), gsub("/tmp/", paste0(root, "/tmp/"), text, fixed = TRUE), fixed = TRUE)
  text <- sub("export PATH=", sprintf("export PATH=%s/bin:", root), text, fixed = TRUE)
  writeLines(text, file.path(root, "scripts", "earliest_r.sh"))
  put <- function(path, lines) {
    dir.create(dirname(file.path(root, path)), recursive = TRUE, showWarnings = FALSE)
    writeLines(lines, file.path(root, path))
    Sys.chmod(file.path(root, path), "755")
  }
  put("bin/setsid", c("#!/bin/bash", 'exec "$@"'))
  put("src/bin/R", c("#!/bin/bash", "code=$(cat)", r))
  for (f in names(files)) put(file.path("src", f), files[[f]])
  log <- withr::with_envvar(c(R_VERSION = release), suppressWarnings(
    system2("bash", c(file.path(root, "scripts", "earliest_r.sh"), step), stdout = TRUE, stderr = TRUE)))
  facts <- file.path(root, "out", "facts.tsv")
  list(status = c(attr(log, "status"), 0L)[1], log = as.character(log), facts = if (file.exists(facts)) readLines(facts),
       failed = list.files(file.path(root, "out", "failed")), out = list.files(file.path(root, "out")))
}
# An R that writes what it reads, stops at stop(), crashes at crash(), and else gets to the end of a page.
plain_r <- c('sed "s/^/> /" <<< "$code"',
             'if [[ "$code" == *"stop()"* ]]; then echo "Error in f() : no"; echo "Execution halted"; exit 1; fi',
             'if [[ "$code" == *"crash()"* ]]; then kill -SEGV $$; fi',
             'if [[ "$code" == *page.end* ]]; then echo ended > page.end; fi')
page <- function(name, ...) c(sprintf("###--- >>> `%s' <<<----- A page", name), ...)
makefile <- function(...) gsub("^    ", "\t", c(...))

test_that("a package whose examples stop has its help pages run one by one, and no other package", {
  files <- list("tests/Makefile" = makefile("test-Examples:", "    -cd Examples && $(MAKE) -k", "    exit 2"),
                "tests/Examples/Makefile" = makefile("all: base-Ex.Rout mva-Ex.Rout", "%.Rout: %.R",
                                                     "    ../../bin/R < $< > $@ || (mv $@ $@.fail; exit 1)"),
                "tests/Examples/base-Ex.R" = c("x <- 1", page("a", "a()"), page("b", "stop()"), page("c", "crash()"), page("d", "## nothing"), page("e", "e()")),
                "tests/Examples/mva-Ex.R" = page("hclust", "hclust()"))
  got <- container_step("examples", "1.3.1", files, plain_r)
  expect_identical(got$status, 0L, info = got$log)
  expect_identical(got$facts, c("examples\tbase\tstopped: Error in f() : no Execution halted ", "pages\tbase\t2 of 4", "examples\tmva\tok"))
  expect_identical(got$failed, c("base-Ex.Rout.fail", "base-p0002.Rout", "base-p0003.Rout"))
  expect_true("gcov-examples.txt.gz" %in% got$out)
})

test_that("R 0.49 halts at an error, as it says, and goes on: such a page did not end well", {
  files <- list("Makefile" = makefile("test-Examples:", "    bin/R < etc/Examples-test/All-Ex.R > etc/Examples-test/All-Ex.out"),
                "etc/Examples-test/All-Ex.R" = c(page("a", "a()"), page("b", "stop()")))
  goes_on <- c('sed "s/^/> /" <<< "$code"', 'if [[ "$code" == *"stop()"* ]]; then echo "Error: no" >&2; echo "Execution halted" >&2; fi', "echo ended > page.end")
  got <- container_step("examples", "0.49", files, goes_on)
  expect_match(got$facts[1], "^examples\tbase\tstopped")
  expect_identical(got$facts[2], "pages\tbase\t1 of 2")
  # The line before its first page is such an error itself, as its PostScript device never starts. Each page begins with it.
  files[[2]] <- c("postscript()", files[[2]])
  goes_on[2] <- 'grep -E "postscript|stop" <<< "$code" | while read -r f; do echo "Error: no $f" >&2; echo "Execution halted" >&2; done'
  got <- container_step("examples", "0.49", files, goes_on)
  expect_identical(got$facts[2], "pages\tbase\t1 of 2")
  expect_match(got$log, ">>> `b' <<<----- A page Error: no stop()", fixed = TRUE, all = FALSE)
})

test_that("a run that ends in the middle without an error is no whole run", {
  # R 0.61 does this: it takes all after a quote for one string, writes that out with + for a prompt, and ends at the
  # end of the file with code 0.
  files <- list("Makefile" = makefile("test-Examples:", "    bin/R < etc/Examples-test/All-Ex.R > etc/Examples-test/All-Ex.Rout"),
                "etc/Examples-test/All-Ex.R" = c(page("a", "a()"), page("b", "\"b"), page("c", "c()")))
  reads_on <- c('awk \'/"b/ { open = 1 } { print (open ? "+ " : "> ") $0 }\' <<< "$code"',
                'if [[ "$code" == *page.end* && "$code" != *\'"b\'* ]]; then echo ended > page.end; fi')
  expect_identical(container_step("examples", "0.61", files, reads_on)$facts,
                   c("examples\tbase\tstopped: before its last help page", "pages\tbase\t2 of 3"))
  ends <- c('sed "/q()/q; s/^/> /" <<< "$code"', 'if [[ "$code" == *page.end* && "$code" != *"q()"* ]]; then echo ended > page.end; fi')
  files[[2]] <- c(page("a", "a()"), page("b", "q()"), page("c", "c()"))
  expect_identical(container_step("examples", "0.61", files, ends)$facts,
                   c("examples\tbase\tstopped: before its last help page", "pages\tbase\t2 of 3"))
})

test_that("R 0.62, whose archive has no folder tests, runs its examples with two files of 0.62.1, and has no tests", {
  files <- list("Makefile" = makefile("test-Examples:", "    exit 1"),
                "tests/Examples/Makefile" = makefile("test-Examples: All-Ex.Rout", "All-Ex.Rout: All-Ex.R", "    ../../bin/R < $< > $@"),
                "tests/Examples/All-Ex.R" = page("a", "a()"))
  expect_identical(container_step("examples", "0.62", files, plain_r)$facts, "examples\tbase\tok")
  expect_identical(container_step("tests", "0.62", files, plain_r)$facts, "tests\tall\tnone")
})

test_that("a release that made no examples stops, and so does a package's file of examples without any", {
  nothing <- list("tests/Makefile" = makefile("test-Examples:", "    true"))
  got <- container_step("examples", "1.3.1", nothing, plain_r)
  expect_false(got$status == 0L)
  expect_match(got$log, "no examples were run", all = FALSE)
  empty <- c(nothing, list("tests/Examples/base-Ex.R" = "x <- 1", "tests/Examples/base-Ex.Rout.fail" = "Error"))
  got <- container_step("examples", "1.3.1", empty, plain_r)
  expect_false(got$status == 0L)
  expect_match(got$log, "no help page with examples", all = FALSE)
})

test_that("each goal of R's tests runs, after one that fails too, and each failing test is named once", {
  # R 1.0's own Makefile keeps the output of a failing test under its usual name.
  files <- list("tests/Makefile" = makefile("include Makefile.common", "test-Examples:", "    exit 1", "test-Internet:", "    exit 1"),
                "tests/Makefile.common" = makefile(
                  "test-Specific: simple.Rout lm.Rout", "test-Random: random.Rout", "test-Specific-sloppy: demos.Rout",
                  "%.Rout: %.R", "    ../bin/R < $< > $@"),
                "tests/simple.R" = "1", "tests/lm.R" = "stop()", "tests/random.R" = "stop()", "tests/demos.R" = "1")
  got <- container_step("tests", "1.0", files, plain_r)
  expect_identical(got$status, 0L, info = got$log)
  expect_identical(got$facts, c("tests\tall\ttest-Random test-Specific ", "failed\ttests/lm\tError in f() : no Execution halted ",
                                "failed\ttests/random\tError in f() : no Execution halted "))
  expect_match(got$log, "^test-Specific-sloppy [0-9]+ 0$", all = FALSE)
  expect_setequal(got$failed, c("lm.Rout.fail", "random.Rout.fail"))
})

test_that("a test whose output lacks its last line, or many in a row, was run only in part, also with exit code 0", {
  # R 0.90 does this in no-segfault: a program that it starts reads 3,532 lines of the test, and R goes on behind them.
  ends <- 'tr -d "\\r" <<< "$code" | sed "s/^/> /; /eats()/q; /^> f[0-9]*$/d; /^> g[0-9]*$/d"'
  makefile <- makefile("include Makefile.common", ".SUFFIXES: .R .Rin .Rout", "%.Rout: FORCE", "FORCE:", ".Rin.R:", "    cp $< $@", ".R.Rout:", "    ../bin/R < $< > $@")
  files <- list("tests/Makefile" = makefile, "tests/Makefile.common" = makefile("test-Specific: whole.Rout short.Rout made.Rout stops.Rout indented.Rout dos.Rout gap.Rout few.Rout"),
                "tests/whole.R" = c("eat", "1", ""), "tests/short.R" = c("1", "eats()", "f(x)", "g(x)"), "tests/indented.R" = c("f(", "  x)", ""),
                # R 2.15.3's reg-IO.R has the line ends of Windows, which R leaves out of what it writes.
                "tests/dos.R" = paste0("x", 1:60, "\r"),
                # A line that the test has twice says nothing. Some lines in a row are missing when a test writes without a line end.
                "tests/gap.R" = c("1", "f()", paste0("f", 1:30), "f()", paste0("f", 31:60), "2"), "tests/few.R" = c("1", paste0("g", 1:49), "2"),
                # Without more, make would take away a test that it made itself, and then it can't be told.
                "tests/made.Rin" = c("2", "eats()", "3"), "tests/stops.R" = c("stop()", "4"),
                "src/library/stats/tests/nls.R" = c("5", "eats()", "6"), "src/library/stats/tests/ppr.R" = "7")
  got <- container_step("tests", "1.0", files, c(ends, 'if [[ "$code" == *"stop()"* ]]; then echo "Error: no"; exit 1; fi'))
  expect_identical(got$status, 0L, info = got$log)
  expect_identical(grep("^cut-short", got$facts, value = TRUE),
                   c("cut-short\ttests/gap\t60 lines in a row, from f1 on", "cut-short\ttests/made\tafter 2; eats()", "cut-short\ttests/short\tafter 1; eats()", "cut-short\tstats/nls.R\tafter 5; eats()"))
  expect_identical(grep("^(own-)?failed", got$facts, value = TRUE), "failed\ttests/stops\tError: no ")
})

test_that("from R 1.7 on the goals are those of R's own list, without the packages' checks", {
  files <- list("tests/Makefile" = makefile("all-devel-tests = IsAs Demo Packages", "test-%:", "    true"), "tests/a.R" = "1")
  expect_identical(container_step("tests", "2.0.1", files, plain_r)$facts, "tests\tall\ttest-Specific test-Reg test-IsAs test-Demo")
})

test_that("the tests in a package's own folder run one by one, and one that fails is noted for the package", {
  files <- list("tests/Makefile" = makefile("all-devel-tests = Demo", "test-%:", "    true"), "tests/a.R" = "1",
                "src/library/stats/tests/arima.R" = "stop()", "src/library/stats/tests/nls.R" = "1", "src/library/grid/tests/reg.R" = "1")
  got <- container_step("tests", "2.15.3", files, plain_r)
  expect_identical(got$facts[-1], "own-failed\tstats\tarima.R: Error in f() : no Execution halted ")
  expect_match(got$log, "^stats/nls.R [0-9]+ 0$", all = FALSE)
  expect_match(got$log, "^grid/reg.R [0-9]+ 0$", all = FALSE)
})

test_that("a release without a folder of tests says so", {
  expect_identical(container_step("tests", "0.61.3", list("src/main/eval.c" = "int x;"), plain_r)$facts, "tests\tall\tnone")
})
