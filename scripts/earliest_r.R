# Coverage of R 0.49 to 2.15.3. covr can't run in these releases. gcov alone counts their compiled code, in the container
# where scripts/earliest_r.sh builds each release and runs its examples and its tests. Their R code is counted in a second
# build, with counters in its source (scripts/r_code.R). This makes the rows of both: one per package, and for the R code
# one per file and function too. It runs in today's R, with the rules of scripts/base_r.R for whose code is whose.

#' A release's number, to compare it: 0.50-a4 counts as 0.50.
earliest_r_number <- function(release) numeric_version(sub("-.*$", "", release))

#' The name of each release's source archive below src/base on CRAN. Its names have the .0 that R's own list leaves out
#' up to 1.4, but for 0.49 and the two of 0.50.
earliest_r_archive <- function(release) {
  major <- sub("[.].*$", "", release)
  short <- grepl("^[0-9]+[.][0-9]+$", release) & release != "0.49"
  sprintf("R-%s/R-%s%s.%s", major, release, ifelse(short, ".0", ""), ifelse(major %in% c("0", "1"), "tgz", "tar.gz"))
}

#' The releases to measure, from the text of the workflow's input: names with spaces or commas between them, or nothing
#' for all of them and the check. Stops at a name that is none of them.
earliest_r_asked <- function(text) {
  known <- c(EARLIEST_R_RELEASES, EARLIEST_R_CHECK)
  asked <- unique(strsplit(trimws(text), "[[:space:],]+")[[1]])
  if (!length(asked)) return(known)
  unknown <- setdiff(asked, known)
  if (length(unknown)) {
    stop("not a release this can measure: ", paste(unknown, collapse = " and "), ". See EARLIEST_R_RELEASES in scripts/config.R",
         call. = FALSE)
  }
  asked
}

#' Those of `releases` whose compiled code is measured: the ones before EARLIEST_R_KEPT and the check, or all of them in a
#' new image. Of the others the run takes what the internal release has.
earliest_r_compiled <- function(releases, new_image = FALSE) {
  releases[new_image | releases == EARLIEST_R_CHECK | earliest_r_number(releases) < EARLIEST_R_KEPT]
}

#' The workflow's list of measuring jobs, in JSON: one for the compiled code of each of `compiled`, and one for the R code
#' of each of `releases`.
earliest_r_jobs <- function(releases, compiled = earliest_r_compiled(releases)) {
  one <- function(r, part) sprintf('{"release":"%s","archive":"%s","part":"%s"}', r, earliest_r_archive(r), part)
  sprintf("[%s]", paste(unlist(lapply(releases, function(r) c(if (r %in% compiled) one(r, "compiled code"), one(r, "R code")))), collapse = ","))
}

#' The name in R's source archive of each file that gcov names, or NA for one that isn't in it. gcov gives the name as
#' the compiler was given it, from the object's `folder` below the build. `shipped` are the archive's files.
#'
#' Two kinds of name lead elsewhere. A parser that bison wrote names its grammar by a folder of the one who ran bison:
#' such a name is the shipped file with the longest end in common, of a folder and a file at least. And R 0.49 to 0.62
#' copy some C code to another folder before they compile it, from src/appl.c to src/appl: that is the shipped file of that
#' name in a folder that begins like the object's, or else the only one of that name below src/.
earliest_r_source_file <- function(folder, named, shipped) {
  if (!length(named)) return(character())
  asked <- paste(folder, named)
  one <- function(i) {
    if (startsWith(named[i], "/usr/")) return(NA_character_)
    parts <- character()
    for (p in strsplit(if (startsWith(named[i], "/")) named[i] else file.path(folder[i], named[i]), "/+")[[1]]) {
      if (p == "..") parts <- utils::head(parts, -1L) else if (!p %in% c("", ".")) parts <- c(parts, p)
    }
    ends <- vapply(seq_len(max(length(parts) - 1L, 1L)), function(n) paste(parts[n:length(parts)], collapse = "/"), "")
    found <- ends[ends %in% shipped]
    if (!length(found)) {
      found <- shipped[startsWith(shipped, "src/") & basename(shipped) == parts[length(parts)]]
      if (length(found) > 1L) found <- found[startsWith(found, folder[i])]
      if (length(found) != 1L || !startsWith(ends[1], "src/")) return(NA_character_)
    }
    if (startsWith(found[1], "tests/")) NA_character_ else found[1]
  }
  different <- which(!duplicated(asked))
  vapply(different, one, "")[match(asked, asked[different])]
}

#' The package each file is counted for: base_r_owner()'s rule, with the packages and the folders that these releases
#' have besides. The C code of a package is in src-c in the first ones.
earliest_r_owner <- function(file) {
  base_r_owner(sub("^(src/library/[^/]+)/src-c/", "\\1/src/", file), packages = c(BASE_R_PACKAGES, EARLIEST_R_GONE),
               core_dirs = c(BASE_R_CORE_DIRS, EARLIEST_R_CORE_DIRS))
}

#' The lines of code in gcov's text at `path`, as scripts/earliest_r.sh keeps it: file and line, each once, and whether
#' any object of the build ran it. Only lines of R's own files.
earliest_r_read_gcov <- function(path, shipped) {
  text <- readLines(path, warn = FALSE)
  object <- startsWith(text, "@@OBJ ")
  named <- grepl(":Source:", text, fixed = TRUE, useBytes = TRUE)
  file <- earliest_r_source_file(substring(text[object], 7L)[cumsum(object)[named]], sub("^.*:Source:", "", text[named], useBytes = TRUE), shipped)
  of <- cumsum(named)
  counted <- which(!object & !named)
  counted <- counted[!is.na(file[of[counted]])]
  at <- data.frame(file = file[of[counted]], line = as.integer(sub("^[^:]*: *([0-9]+):$", "\\1", text[counted])), stringsAsFactors = FALSE)
  if (anyNA(at$line)) stop(path, " has a line that is not gcov's: ", text[counted][is.na(at$line)][1], call. = FALSE)
  run <- grepl("^ *[1-9]", text[counted])
  key <- paste(at$file, at$line)
  once <- !duplicated(key)
  data.frame(at[once, ], run = key[once] %in% key[run], row.names = NULL, stringsAsFactors = FALSE)
}

#' Every line of a release's compiled code that belongs to a package, with a column for each run in `dir` that says
#' whether it ran there: start, examples, tests and recommended. The lines of all runs together are the lines counted, so
#' that the shares by examples, by tests and by either are of the same ones. The attribute `named` has how many lines each
#' run's text names: all of them, when it is whole.
earliest_r_lines <- function(dir, release) {
  shipped <- readLines(file.path(dir, "files.txt"), warn = FALSE)
  runs <- c("start", "examples", "tests", "recommended")
  runs <- runs[file.exists(file.path(dir, sprintf("gcov-%s.txt.gz", runs)))]
  read <- lapply(stats::setNames(nm = runs), function(r) earliest_r_read_gcov(file.path(dir, sprintf("gcov-%s.txt.gz", r)), shipped))
  all <- unique(do.call(rbind, unname(lapply(read, function(d) d[c("file", "line")]))))
  key <- paste(all$file, all$line)
  for (r in runs) all[[r]] <- key %in% paste(read[[r]]$file, read[[r]]$line)[read[[r]]$run]
  all$package <- earliest_r_owner(all$file)
  lost <- unique(all$file[is.na(all$package) & grepl("^src/library/(?!Recommended/)", all$file, perl = TRUE)])
  if (length(lost)) {
    stop("R ", release, " has compiled code of a package that is not listed: ", paste(lost, collapse = ", "), call. = FALSE)
  }
  structure(all[!is.na(all$package), ], named = c(vapply(read, nrow, 0L), all = nrow(all)))
}

#' What a release's measuring noted in facts.tsv: a kind, a name and a value each.
earliest_r_facts <- function(dir) {
  x <- strsplit(readLines(file.path(dir, "facts.tsv"), warn = FALSE), "\t", fixed = TRUE)
  x <- vapply(x, function(f) c(f, "", "")[1:3], character(3))
  data.frame(kind = x[1, ], name = x[2, ], value = x[3, ], stringsAsFactors = FALSE)
}

#' What was counted of a release's R code, from the files of scripts/r_code_run.R in `dir`: `packages`, `files`,
#' `functions`, `lines` and `differences` as r_code_results() gives them, `no_lines`, the lines of compiled code that covr
#' leaves out of a share, and for R 3.0.0 `by_covr`, covr's own counts. And the facts and the steps of that build.
earliest_r_read_code <- function(dir) {
  read <- function(name) {
    path <- file.path(dir, name)
    if (file.exists(path)) utils::read.delim(path, quote = "", comment.char = "", na.strings = "", stringsAsFactors = FALSE)
  }
  list(packages = read("packages.tsv"), files = read("files.tsv.gz"), functions = read("functions.tsv.gz"), lines = read("lines.tsv.gz"),
       differences = read("differences.tsv"), no_lines = read("no-lines.tsv.gz"), by_covr = read("by-covr.tsv"),
       facts = earliest_r_facts(dir), steps = earliest_r_steps(dir))
}
earliest_r_steps <- function(dir) utils::read.table(file.path(dir, "steps.tsv"), col.names = c("step", "seconds", "code"), stringsAsFactors = FALSE)

#' What failed in a build, by its `facts`: R's own tests, the examples and the tests of its packages, and the checks of its
#' recommended ones. With its `steps` also the checks of R's own packages, which only the build with counters runs.
earliest_r_failed <- function(facts, steps = NULL) {
  named <- function(kind) facts$name[facts$kind == kind]
  own <- facts$kind == "own-failed"
  unique(c(sub("^tests/", "", named("failed")),
           sprintf("examples of %s", facts$name[facts$kind == "examples" & grepl("^stopped", facts$value)]),
           sprintf("%s of %s", sub(":.*$", "", facts$value[own]), facts$name[own]),
           sprintf("check of %s", c(named("recommended-failed"), if (!is.null(steps)) earliest_r_failed_checks(steps)))))
}

#' R's own packages whose check failed, by the `steps` of the build with counters.
earliest_r_failed_checks <- function(steps) {
  failed <- steps$step[grepl("^check-", steps$step) & steps$code != 0L]
  intersect(sub("^check-", "", failed), c(BASE_R_PACKAGES, EARLIEST_R_GONE))
}

#' One row per package with code of its own, for coverage_summary, of the release measured in `dir`, its `file` and
#' `func` rows for the R code, and what they are made of: the lines of compiled code, the facts and the steps, all of the
#' R code in `code`, the packages whose compiled code R's build left out, and those whose R code has no counts.
#'
#' The folder r-code has the R code's. covr's share of a package's lines is of both kinds of code together, so this one is
#' too: R code as covr counts it, and the lines of compiled code that it takes into a share. A package without compiled
#' code has 0 lines of it, as from 3.0.0 on, and a release without tests has nothing of what its tests ran.
earliest_r_rows <- function(dir, release) {
  lines <- earliest_r_lines(dir, release)
  facts <- earliest_r_facts(dir)
  fact <- function(kind, name) c(facts$value[facts$kind == kind & facts$name == name], NA)[1]
  has_tests <- !identical(fact("tests", "all"), "none")
  if (has_tests && is.null(lines$tests)) stop("R ", release, " has no counts of its tests", call. = FALSE)
  # From 2.0.0 on the tests are those that scripts/base_r.R counts for R 3.0.0 and later: R's own and the checks of its
  # recommended packages. These were counted on top of R's own.
  tests <- if (earliest_r_number(release) >= "2.0.0") lines$recommended else lines$tests
  if (has_tests && is.null(tests)) stop("R ", release, " has no counts of the checks of its recommended packages", call. = FALSE)
  if (!file.exists(file.path(dir, "r-code", "packages.tsv"))) stop("R ", release, " has no counts of its R code", call. = FALSE)
  code <- earliest_r_read_code(file.path(dir, "r-code"))
  if (has_tests == anyNA(code$packages$tests_covered)) stop("R ", release, " has tests in one of its two builds alone", call. = FALSE)
  not_looked_at <- setdiff(lines$file, code$no_lines$file)
  if (length(not_looked_at)) stop("R ", release, ": covr's rule was not asked about the lines of ", paste(not_looked_at, collapse = ", "), call. = FALSE)
  out <- strsplit(as.character(code$no_lines$lines), " ", fixed = TRUE)
  in_share <- !paste(lines$file, lines$line) %in% paste(rep(code$no_lines$file, lengths(out)), unlist(out))
  steps <- earliest_r_steps(dir)
  pct <- function(covered, total) if (total > 0L) round(100 * covered / total, 4) else NA_real_
  rows <- lapply(sort(unique(c(lines$package, code$packages$package))), function(p) {
    of <- lines$package == p
    examples <- lines$examples[of]
    tested <- tests[of]
    either <- if (has_tests) examples | tested else examples
    r <- code$packages[match(p, code$packages$package), ]
    # A package with compiled code alone, which earliest_r_faults() refuses.
    if (is.na(r$package)) r[c("lines_total", "examples_covered", "either_covered", "expr_total", if (has_tests) c("tests_covered", "expr_covered"))] <- 0L
    share <- function(covered, run) pct(covered + sum(run & in_share[of]), r$lines_total + sum(in_share[of]))
    failed <- function(facts) c(examples = any(facts$kind == "examples" & facts$name == p & grepl("^stopped", facts$value)),
                                tests = any(facts$kind == "own-failed" & facts$name == p))
    plain <- failed(facts)
    counted <- failed(code$facts)
    any_failed <- plain | counted
    reason <- c(if (any(any_failed)) sprintf("R's %s failed for %s%s", paste(names(any_failed)[any_failed], collapse = " and "), p,
                                             if (any(plain)) "" else ", with counters in R's source and not without"),
                if (p %in% earliest_r_failed_checks(code$steps)) sprintf("R's check of %s failed; it is run with counters in R's source alone", p))
    pages <- as.integer(strsplit(fact("pages", p), " of ", fixed = TRUE)[[1]])
    data.frame(
      package = p, version = release, catalogue = "r", r_version = release, covr_version = NA_character_,
      gcov_version = fact("system", "gcov"), locale = fact("system", "locale"), seed = NA_integer_,
      line_pct = if (has_tests) share(r$tests_covered, tested) else NA_real_,
      expr_pct = if (has_tests) pct(r$expr_covered + sum(tested), r$expr_total + length(tested)) else NA_real_,
      lines_total = r$lines_total, lines_covered = r$tests_covered, lines_missed = r$lines_total - r$tests_covered,
      expr_total = r$expr_total, expr_covered = r$expr_covered, expr_missed = r$expr_total - r$expr_covered,
      compiled_line_pct = if (has_tests) pct(sum(tested), length(tested)) else NA_real_,
      compiled_lines_total = length(examples),
      compiled_lines_covered = if (has_tests || !any(of)) sum(tested) else NA_integer_,
      compiled_examples_covered = sum(examples), compiled_examples_pct = pct(sum(examples), length(examples)),
      compiled_either_covered = sum(either), compiled_either_pct = pct(sum(either), length(either)),
      lines_examples_covered = r$examples_covered, lines_either_covered = r$either_covered,
      example_pages = pages[2], example_pages_ok = pages[1],
      coverage_tests_pct = if (has_tests) share(r$tests_covered, tested) else NA_real_,
      coverage_examples_pct = share(r$examples_covered, examples), coverage_vignettes_pct = NA_real_, functions_not_measured = NA_integer_,
      covr_status = if (length(reason)) "test_error" else "ok", tests_passed = !length(reason),
      fail_reason = if (length(reason)) paste(reason, collapse = "; ") else NA_character_,
      attempts = 1L, run_seconds = as.numeric(sum(steps$seconds) + sum(code$steps$seconds)), stringsAsFactors = FALSE)
  })
  tagged <- function(d) if (!is.null(d)) cbind(d["package"], version = release, d[names(d) != "package"])
  shipped <- readLines(file.path(dir, "files.txt"), warn = FALSE)
  with_files <- function(pattern) intersect(sub("^src/library/([^/]+)/.*$", "\\1", grep(pattern, shipped, value = TRUE)), c(BASE_R_PACKAGES, EARLIEST_R_GONE))
  list(summary = do.call(rbind, rows), file = tagged(code$files), func = tagged(code$functions), lines = lines, facts = facts, steps = steps, code = code,
       not_built = setdiff(with_files("^src/library/[^/]+/src(-c)?/.*[.](c|cc|f)$"), lines$package),
       # The one file of R code in datasets has no function.
       no_r_code = setdiff(c(with_files("^src/library/[^/]+/(R|funs)/"), unique(lines$package)), c(code$packages$package, "datasets")))
}

#' Why the measured `release` must not be published, as text, or nothing. `x` is from earliest_r_rows(). What holds for the
#' build that gcov counts holds for the one with counters in R's own code too.
earliest_r_faults <- function(x, release) {
  at <- function(r) match(r, EARLIEST_R_RELEASES, nomatch = 0L)
  known <- EARLIEST_R_NOT_RUN[at(release) >= at(EARLIEST_R_NOT_RUN$first) & at(release) <= at(EARLIEST_R_NOT_RUN$last), ]
  one <- function(facts, steps, lines, kind) {
    value <- function(kind) facts$value[facts$kind == kind]
    of_base <- lines[lines$package == "base", ]
    ran <- function(run) sum(of_base[[run]])
    # A start of R runs a fixed part of base. Less than a twentieth more means that nothing else ran.
    idle <- vapply(intersect(c("examples", "tests"), names(lines)), function(run) {
      if (run == "tests" && identical(value("tests"), "none") || ran(run) - ran("start") >= nrow(of_base) / 20) return("")
      sprintf("R's %s ran %d lines of base, and starting R runs %d", run, ran(run), ran("start"))
    }, "")
    said <- facts$value[facts$kind == "system" & facts$name == "version"]
    asked <- sub("^([0-9]+[.][0-9]+)$", "\\1.0", sub("-.*$", "", release))
    pages <- facts[facts$kind == "pages", ]
    none <- startsWith(pages$value, "0 of ")
    any_run <- rowSums(lines[intersect(c("examples", "tests", "recommended", "packages"), names(lines))]) > 0L
    not_run <- setdiff(unique(lines$package), c(lines$package[any_run], known$package[known$code == kind]))
    late <- steps$step[steps$code == 124L & !grepl("/", steps$step, fixed = TRUE)]
    c(if (!length(said)) "it doesn't say which R it is"
      else if (!identical(said, asked) && !identical(said, sub("-.*$", "", release))) paste("it says that it is R", said),
      if (!any(facts$kind == "examples")) "no examples were run",
      idle[nzchar(idle)],
      sprintf("none of the %s help pages of %s ended well", sub("0 of ", "", pages$value[none], fixed = TRUE), pages$name[none]),
      if (length(not_run)) paste("neither its examples nor its tests ran a line of", paste(not_run, collapse = ", ")),
      if (length(late)) paste("ended by its time limit:", paste(late, collapse = ", ")))
  }
  image <- function(facts) facts$value[facts$kind == "system" & facts$name == "image"]
  faults <- c(
    one(x$facts, x$steps, x$lines, "compiled"),
    earliest_r_cut_off(x$lines),
    if (length(x$not_built)) paste("its build left out the compiled code of", paste(x$not_built, collapse = ", ")),
    sprintf("its R code: %s", c(one(x$code$facts, x$code$steps, x$code$lines, "R"), if (length(x$no_r_code)) paste("it has none of", paste(x$no_r_code, collapse = ", ")),
                                 earliest_r_sums(x$code), earliest_r_not_counted(x$code))),
    if (!identical(image(x$facts), image(x$code$facts))) "its compiled code and its R code were measured in two images")
  if (length(faults)) sprintf("R %s: %s", release, unname(faults)) else character()
}

#' Says it when gcov's text of a run ends before its time, or has nothing of R's main folder. Every run names all lines that
#' can run: in one release alone a single line of 173,165 is missing in two of them.
earliest_r_cut_off <- function(lines) {
  named <- attr(lines, "named")
  short <- setdiff(names(named)[named < 0.999 * named[["all"]]], "all")
  c(sprintf("its counts of the %s have %d of the %d lines that can run", short, named[short], named[["all"]]),
    if (!any(startsWith(lines$file, "src/main/"))) "it has no compiled code of src/main")
}

#' Says it when the lines of R code in `code` don't give the sums that are beside them, by package, file and function.
earliest_r_sums <- function(code) {
  p <- code$packages
  of <- function(run, by = code$lines$package) as.integer(tapply(run, factor(by, p$package), sum, default = 0L))
  # From 2.0.0 on the tests are those with the checks of R's own packages.
  tests <- c(code$lines[["packages"]], if (is.null(code$lines[["packages"]])) code$lines$tests)
  same <- of(rep(1L, nrow(code$lines))) == p$lines_total & of(code$lines$examples) == p$examples_covered
  same <- same & of(if (is.null(tests)) code$lines$examples else code$lines$examples | tests) == p$either_covered
  if (!is.null(tests)) {
    same <- same & of(tests) == p$tests_covered & of(code$files$lines_total, code$files$package) == p$lines_total &
      of(code$files$lines_covered, code$files$package) == p$tests_covered & p$package %in% code$functions$package
  }
  if (!all(same)) paste("its lines and the sums made of them differ for", paste(p$package[!same], collapse = ", "))
}

#' Says it when more than a hundredth of a package's lines of R code have a counter and are not in the count, as their
#' functions are gone once R is built, or are in the R that was built and have no counter.
earliest_r_not_counted <- function(code) {
  d <- code$differences
  d <- d[!d$name %in% EARLIEST_R_ONLY_IN_SOURCE$methods | d$package != "methods", ]
  said <- c(gone = "lines have a counter and are not in the count", new = "lines are in the R that was built and have no counter")
  unlist(lapply(unique(paste(d$package, d$what)), function(k) {
    own <- d[paste(d$package, d$what) == k, ]
    total <- c(code$packages$lines_total[code$packages$package == own$package[1]], 0L)[1]
    if (sum(own$lines) <= total / 100) return()
    own <- own[order(-own$lines), ]
    sprintf("%d of the %d lines of %s: %s %s", sum(own$lines), total, own$package[1], said[[own$what[1]]],
            paste0("(", paste(utils::head(own$name, 8L), collapse = ", "), if (nrow(own) > 8L) " and others", ")"))
  }))
}

#' Puts what was kept of a release's compiled code and of its R code into one file at `path`, as the internal release has
#' it: the R code's in the folder r-code, in place of one that is there. Gives the folder of it, unpacked. Stops when the
#' two are not of the same source.
earliest_r_join <- function(compiled, code, path) {
  dir <- tempfile("release")
  utils::untar(compiled, exdir = dir)
  unlink(file.path(dir, "r-code"), recursive = TRUE)
  utils::untar(code, exdir = file.path(dir, "r-code"))
  source <- function(d) readLines(file.path(d, "source.txt"), warn = FALSE)
  if (!identical(source(dir), source(file.path(dir, "r-code")))) stop("its compiled code and its R code are not of the same source archive", call. = FALSE)
  if (system2("tar", c("-czf", shQuote(path), "-C", shQuote(dir), shQuote(list.files(dir)))) != 0L) stop("could not write ", path, call. = FALSE)
  dir
}

#' Makes one database of the rows of every release in `releases` that `run`, a run's number, measured, `out`/earliest-r.db,
#' and one of R 3.0.0's, the check, `out`/check-3.0.0.db. Beside the rows, the table earliest_r_measured says for each
#' release which run measured it, in which image, which tests failed, which of them only with counters in R's own code, and
#' which ended before their last line with exit code 0. The table earliest_r_code has the counts of the R code by package, for the summary, and by_covr covr's own counts of R
#' 3.0.0. The merge into the public database leaves these out. `parts` holds the releases' files
#' earliest-r-raw-<release>.tar.gz, of the compiled code, and earliest-r-code-<release>.tar.gz, of the R code, and `out` gets
#' one of both. Gives why the run must not be published, or nothing.
earliest_r_collect <- function(releases, parts, out, run) {
  dir.create(out, showWarnings = FALSE, recursive = TRUE)
  files <- file.path(out, c("earliest-r.db", sprintf("check-%s.db", EARLIEST_R_CHECK)))
  unlink(files)
  faults <- character()
  for (r in releases) {
    kept <- file.path(parts, sprintf("earliest-r-%s-%s.tar.gz", c("raw", "code"), r))
    missing <- !file.exists(kept)
    if (any(missing)) {
      measured <- c(r %in% earliest_r_compiled(releases), TRUE)
      faults <- c(faults, sprintf("R %s: %s", r, ifelse(measured, c("its compiled code was not measured to its end; its job's log says why", "its R code was not measured to its end; its job's log says why"),
                                                         "the internal release has no results of its compiled code")[missing]))
      next
    }
    x <- tryCatch({
      dir <- earliest_r_join(kept[1], kept[2], file.path(out, sprintf("earliest-r-raw-%s.tar.gz", r)))
      earliest_r_rows(dir, r)
    }, error = function(e) conditionMessage(e))
    if (is.character(x)) {
      faults <- c(faults, if (startsWith(x, "R ")) x else sprintf("R %s: %s", r, x))
      next
    }
    unlink(dir, recursive = TRUE)
    faults <- c(faults, earliest_r_faults(x, r))
    named <- function(kind) unique(x$facts$name[x$facts$kind == kind])
    failed <- c(sub("^tests/", "", named("failed")), sprintf("check of %s", named("recommended-failed")))
    image <- c(x$facts$value[x$facts$kind == "system" & x$facts$name == "image"], NA)[1]
    con <- open_db(files[if (r == EARLIEST_R_CHECK) 2L else 1L])
    upsert_coverage(con, x$summary, x$file, x$func)
    DBI::dbWriteTable(con, "earliest_r_measured", append = TRUE, value = data.frame(
      version = r, run = run, image_sha256 = image, failed_tests = paste(failed, collapse = ", "),
      failed_with_counters = paste(setdiff(earliest_r_failed(x$code$facts, x$code$steps), earliest_r_failed(x$facts)), collapse = ", "),
      cut_short = paste(unique(sub("^tests/", "", unlist(lapply(list(x$facts, x$code$facts), function(f) f$name[f$kind == "cut-short"])))), collapse = ", "),
      stringsAsFactors = FALSE))
    DBI::dbWriteTable(con, "earliest_r_code", append = TRUE, value = cbind(
      version = r, x$code$packages[c("package", "lines_total", "examples_covered", "tests_covered", "either_covered")]))
    if (!is.null(x$code$by_covr)) DBI::dbWriteTable(con, "by_covr", x$code$by_covr)
    DBI::dbDisconnect(con)
  }
  faults
}

#' A table of a database that the public one lacks, as it is or with no row. A column that the table hasn't yet is empty.
earliest_r_table <- function(con, table) {
  columns <- list(earliest_r_measured = c("version", "run", "image_sha256", "failed_tests", "failed_with_counters", "cut_short"),
                  earliest_r_code = c("version", "package", "lines_total", "examples_covered", "tests_covered", "either_covered"))[[table]]
  d <- if (DBI::dbExistsTable(con, table)) DBI::dbReadTable(con, table) else data.frame(version = character())
  for (n in setdiff(columns, names(d))) d[[n]] <- rep(NA_character_, nrow(d))
  d[columns]
}

# What a row says of compiled code. From EARLIEST_R_KEPT on none of it changes.
EARLIEST_R_OF_COMPILED <- c("gcov_version", "locale", "compiled_lines_total", "compiled_lines_covered", "compiled_line_pct", "compiled_examples_covered",
                            "compiled_examples_pct", "compiled_either_covered", "compiled_either_pct")
EARLIEST_R_SHARES <- c(Examples = "compiled_examples_covered", Tests = "compiled_lines_covered", Either = "compiled_either_covered")

#' The share of a release's lines, in percent, that each of `shares` counts in the rows `d`, for all packages together.
earliest_r_share <- function(d, shares = EARLIEST_R_SHARES, total = "compiled_lines_total") {
  vapply(shares, function(s) if (is.null(d[[s]])) NA_real_ else 100 * sum(d[[s]], na.rm = !all(is.na(d[[s]]))) / sum(d[[total]], na.rm = TRUE), 1)
}

#' What `text`, the words of accept_changes, says that a release's compiled code may become: `1.0=42.7` is its share by
#' tests, and `1.0:examples=61.8` and `1.0:either=63.6` are the others. Gives the release, the share and its value.
earliest_r_accepted <- function(text) {
  parts <- regmatches(text, regexec("^([^:=]+)(:(examples|tests|either))?=([0-9]+([.][0-9]+)?)$", text))
  wrong <- text[lengths(parts) == 0L]
  if (length(wrong)) {
    stop("accept_changes has \"", paste(wrong, collapse = " "), "\", and takes a release and what its share by tests may become, such as 1.0=42.7, or 1.0:examples=61.8", call. = FALSE)
  }
  part <- function(i) vapply(parts, `[`, "", i)
  d <- data.frame(version = part(2), share = ifelse(part(4) == "", "tests", part(4)), value = as.numeric(part(5)), stringsAsFactors = FALSE)
  strange <- setdiff(d$version, EARLIEST_R_RELEASES)
  if (length(strange)) stop("no release to accept changes of: ", paste(strange, collapse = ", "), call. = FALSE)
  d
}

#' The releases whose published figures of compiled code, in the rows `was`, the rows `now` would change, and that aren't
#' among the `accepted`, from earliest_r_accepted(): by `points` points or more in a share of all packages together, or at
#' all from EARLIEST_R_KEPT on. An accepted share may be as far as it was from the published one, but no more than half a
#' point from what was accepted. The release's other shares stay under the same rule. Gives for each release `how` it
#' changes, and the words that `accept` it.
earliest_r_moved <- function(was, now, accepted = earliest_r_accepted(character()), points = 2) {
  text <- function(d) lapply(d[EARLIEST_R_OF_COMPILED], as.character)
  names <- tolower(names(EARLIEST_R_SHARES))
  one <- function(r) {
    old <- was[was$version == r & !is.na(was$compiled_lines_total), ]
    new <- now[now$version == r & !is.na(now$compiled_lines_total), ]
    shares <- cbind(earliest_r_share(old), earliest_r_share(new))
    given <- accepted$value[accepted$version == r][match(names, accepted$share[accepted$version == r])]
    other <- !is.na(given) & !(abs(shares[, 2] - given) <= 0.5) %in% TRUE
    far <- is.na(given) & (abs(round(shares[, 2] - shares[, 1], 1)) >= points) %in% TRUE
    said <- sprintf("%s from %.1f to %.1f%s", names, shares[, 1], shares[, 2], ifelse(other, sprintf(", and not the %.1f that were accepted", given), ""))[other | far]
    if (!length(said) && all(is.na(given)) && earliest_r_number(r) >= EARLIEST_R_KEPT) {
      new <- new[match(old$package, new$package), ]
      said <- old$package[vapply(seq_len(nrow(old)), function(i) !identical(text(old[i, ]), text(new[i, ])), NA)]
      if (length(said)) said <- paste("other counts of", paste(said, collapse = ", "))
    }
    to_accept <- other | far | !is.na(given)
    if (!any(to_accept)) to_accept <- names == "tests"
    data.frame(version = r, how = paste(said, collapse = ", "),
               accept = paste(sprintf("%s%s=%.1f", r, ifelse(names == "tests", "", paste0(":", names)), shares[, 2])[to_accept], collapse = " "), stringsAsFactors = FALSE)
  }
  d <- do.call(rbind, c(list(data.frame(version = character(), how = character(), accept = character())), lapply(intersect(unique(now$version), was$version), one)))
  d[nzchar(d$how), ]
}

#' What a run's `tables` lack that every release has, by package, as text, or nothing: a figure in a row, the rows of files
#' and functions, and the same counts of the R code beside the rows. From 0.62.1 on every release came with tests.
earliest_r_gaps <- function(tables) {
  rows <- tables$coverage_summary
  key <- function(d) paste(d$package, d$version)
  tests <- earliest_r_number(rows$version) >= "0.62.1"
  compiled <- !rows$compiled_lines_total %in% 0L
  needed <- list(
    compiled_lines_total = TRUE, compiled_examples_covered = TRUE, compiled_either_covered = TRUE, compiled_lines_covered = tests | !compiled,
    compiled_examples_pct = compiled, compiled_either_pct = compiled, compiled_line_pct = compiled & tests, gcov_version = TRUE, locale = TRUE,
    lines_total = TRUE, lines_examples_covered = TRUE, lines_either_covered = TRUE, coverage_examples_pct = TRUE, lines_covered = tests, line_pct = tests,
    coverage_tests_pct = tests, expr_total = TRUE, expr_covered = tests, expr_pct = tests)
  empty <- vapply(names(needed), function(n) needed[[n]] & is.na(rows[[n]]), logical(nrow(rows)))
  empty <- matrix(empty, nrow = nrow(rows), dimnames = list(key(rows), names(needed)))
  counts <- function(d, columns) do.call(paste, c(list(key(d)), lapply(d[columns], as.integer)))
  code <- counts(tables$earliest_r_code, c("lines_total", "examples_covered", "tests_covered", "either_covered"))
  other <- !counts(rows, c("lines_total", "lines_examples_covered", "lines_covered", "lines_either_covered")) %in% code
  without <- function(table) sprintf("has no rows of %s for %s", sub("^coverage_", "", table), key(rows)[tests & !key(rows) %in% key(tables[[table]])])
  c(vapply(which(rowSums(empty) > 0L), function(i) sprintf("has nothing in %s of %s", paste(names(needed)[empty[i, ]], collapse = ", "), key(rows)[i]), ""),
    without("coverage_file"), without("coverage_function"), sprintf("has other counts of the R code of %s in earliest_r_code", key(rows)[other]))
}

#' Puts a run's rows into the shard that holds all these releases, a new one when it isn't there. A release's rows take
#' the place of all that it had, and every other release stays as it is. Stops, and changes nothing, at a row that doesn't
#' belong in it, when a release would lose a package, when the shard would hold releases of two images, when it has rows of a
#' newer run for one of these releases, when earliest_r_gaps() finds a part of the figures missing, and when
#' earliest_r_moved() names a release whose change isn't in `accepted`, the words of accept_changes. A shard that has these
#' very rows is left as it is, so that it needn't be sent again. Gives the releases.
earliest_r_merge <- function(run_db, shard_db, accepted = character()) {
  refuse <- function(...) stop(run_db, " ", ..., call. = FALSE)
  tables <- c("coverage_summary", "coverage_file", "coverage_function", "earliest_r_measured", "earliest_r_code")
  sides <- c("earliest_r_measured", "earliest_r_code")
  read <- function(con) lapply(stats::setNames(nm = tables), function(t) {
    if (t %in% sides) earliest_r_table(con, t) else if (DBI::dbExistsTable(con, t)) DBI::dbGetQuery(con, sprintf("SELECT * FROM %s ORDER BY rowid", t))
  })
  run <- DBI::dbConnect(RSQLite::SQLite(), run_db, flags = RSQLite::SQLITE_RO)
  new <- read(run)
  DBI::dbDisconnect(run)
  rows <- new$coverage_summary
  measured <- new$earliest_r_measured
  later <- unique(rows$version[earliest_r_number(rows$version) >= "3.0.0"])
  if (length(later)) refuse("has rows of ", paste(later, collapse = ", "), ", which scripts/base_r.R measures")
  unknown <- setdiff(rows$version, EARLIEST_R_RELEASES)
  if (length(unknown)) refuse("has rows of ", paste(unknown, collapse = ", "), ", which is not in EARLIEST_R_RELEASES")
  if (!nrow(rows) || !all(rows$catalogue %in% "r" & rows$package %in% c(BASE_R_PACKAGES, EARLIEST_R_GONE))) {
    refuse("has a row that is not of R's own packages, or none at all")
  }
  releases <- unique(rows$version)
  accepted <- earliest_r_accepted(accepted)
  image <- unique(measured$image_sha256)
  if (!setequal(measured$version, releases) || !isTRUE(image > "")) refuse("doesn't say in which image, one for all, its releases were measured")
  without <- setdiff(releases, new$earliest_r_code$version)
  if (length(without)) refuse("has no counts of the R code of ", paste(without, collapse = ", "))
  gaps <- earliest_r_gaps(new)
  if (length(gaps)) refuse(paste(utils::head(gaps, 10L), collapse = "; "), if (length(gaps) > 10L) sprintf("; and %d more", length(gaps) - 10L))
  con <- open_db(shard_db)
  on.exit(DBI::dbDisconnect(con))
  there <- read(con)
  if (!is.null(there$coverage_summary)) {
    was <- there$earliest_r_measured
    had <- there$coverage_summary
    kept <- setdiff(had$version, releases)
    other <- kept[!was$image_sha256[match(kept, was$version)] %in% image]
    if (length(other)) {
      refuse("has releases that were measured in another image than ", paste(other, collapse = ", "), " in the shard; measure all in one image")
    }
    newer <- releases[which(as.numeric(was$run[match(releases, was$version)]) > as.numeric(measured$run[match(releases, measured$version)]))]
    if (length(newer)) {
      refuse("is from run ", measured$run[1], ", and the shard has a newer run's rows of ", paste(newer, collapse = ", "))
    }
    lost <- had[had$version %in% releases & !paste(had$package, had$version) %in% paste(rows$package, rows$version), ]
    if (nrow(lost)) refuse("lacks what the shard has: ", paste(sprintf("%s of R %s", lost$package, lost$version), collapse = ", "))
    moved <- earliest_r_moved(had, rows, accepted)
    if (nrow(moved)) {
      already <- accepted[!accepted$version %in% moved$version, ]
      already <- sprintf("%s%s=%.1f", already$version, ifelse(already$share == "tests", "", paste0(":", already$share)), already$value)
      refuse("would change published figures of compiled code: ", paste(sprintf("R %s (%s)", moved$version, moved$how), collapse = "; "),
             ". Look at them. This accepts them, and no others: -f accept_changes=\"", paste(c(already, moved$accept), collapse = " "), "\"")
    }
    text <- function(d, as) lapply(d[do.call(order, unname(d[intersect(c("version", "package", "file", "label"), names(d))])), intersect(names(as), names(d))], as.character)
    same <- function(t) identical(text(there[[t]][there[[t]]$version %in% releases, ], new[[t]]), text(new[[t]], new[[t]]))
    if (all(vapply(tables, same, NA))) return(releases)
  }
  DBI::dbWithTransaction(con, {
    for (t in intersect(tables, DBI::dbListTables(con))) for (r in releases) DBI::dbExecute(con, sprintf("DELETE FROM %s WHERE version = ?", t), params = list(r))
    upsert_coverage(con, rows, new$coverage_file, new$coverage_function)
    # Anew, as a table of an older run lacks a column.
    for (t in sides) DBI::dbWriteTable(con, t, rbind(there[[t]][!there[[t]]$version %in% releases, ], new[[t]]), overwrite = TRUE)
  })
  releases
}
