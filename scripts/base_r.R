# R's own coverage. covr measures R from its sources (covr::instrument_base_r()), running R's
# examples and R's tests, and this splits what it measured into one row per base package. It runs
# in the R it measures, which has covr and covr's imports and nothing else, so it loads neither
# DBI nor RSQLite.

# What earlier releases of R need changed in their sources before R is built. Only the parser of
# R 3.1.0 is code that is measured. Each entry has the file, how often the text is there in release
# `r` (counted in the sources of the releases, 0 where nothing is to change), the text, what takes
# its place, and why.
BASE_R_SOURCE_CHANGES <- list(
  # The image has libcurl 8, which these releases refuse. They build with it once this line is changed.
  # Their downloads then don't ask for TCP keepalive, in src/modules, which is in no package's figures.
  # R before 3.2.0 asks nothing of libcurl, and R 3.2.2 to 3.2.5 accept libcurl 8 as they are.
  list(file = "configure",
       times = function(r) if ((r >= "3.2.0" && r < "3.2.2") || (r >= "3.3.0" && r < "4.3.0")) 1L else 0L,
       from = "#if LIBCURL_VERSION_MAJOR > 7\n  exit(1);\n", to = "#if LIBCURL_VERSION_MAJOR > 7\n  exit(0);\n",
       why = "it now accepts libcurl 8, as from R 4.3.0 on"),
  # The checks of R's own packages, by one rule for a single core and, from R 3.1.0 on, one for several.
  # The workflow sets R3 so that a package's tests go on after the first that fails.
  list(file = "tests/Makefile.common",
       times = function(r) if (r < "3.1.0") 1L else if (r < "4.3.3") 2L else 0L,
       from = "$(top_builddir)/bin/R CMD check --install=skip", to = "$(R3) --install=skip",
       why = "the checks of R's own packages now take their command from R3, as in R 4.3.3"),
  # stats' test of nlm(). On the image's Ubuntu one estimate is off by a little more than these releases
  # allow, and the test stops there. R 4.2.2 allows this much (r82662) and no more for any other number.
  # The test is new in R 3.5.0.
  list(file = "src/library/stats/tests/nlm.R",
       times = function(r) if (r >= "3.5.0" && r < "4.2.2") 1L else 0L,
       from = "est = c(2e-5,  1e-10, 1e-14)", to = "est = c(1e-4,  1e-10, 1e-14)",
       why = "stats' test of nlm() now allows 1e-4 for one estimate, as from R 4.2.2 on"),
  # The parser of R 3.1.0 keeps its table of numbers from one file to the next and doesn't clear it, so
  # getParseData() names wrong parents. covr finds the code inside if() and loops by them, and missed a
  # fifth of the lines of R code. R 3.1.1 clears the table. The file is measured, as compiled code of
  # base, so the loop goes on a line that is there already: the number of lines stays.
  list(file = "src/main/gram.c",
       times = function(r) if (r == "3.1.0") 1L else 0L,
       from = paste0("    ParseState.data_count = 0 ;\n}\n\n\nstatic void ParseContextInit(void)\n{\n",
                     "    R_ParseContextLast = 0;\n    R_ParseContext[0] = '\\0';\n    \n    colon = 0 ;\n"),
       to = paste0("    ParseState.data_count = 0 ; for (int i = 1; i <= ID_COUNT; i++) ID_ID( i ) = 0;\n}\n\n\n",
                   "static void ParseContextInit(void)\n{\n",
                   "    R_ParseContextLast = 0;\n    R_ParseContext[0] = '\\0';\n    \n    colon = 0 ;\n"),
       why = "the parser now clears its table before each file, as from R 3.1.1 on"))

#' Changes the unpacked source of R `version` in `source_dir` where BASE_R_SOURCE_CHANGES says so, and
#' gives what it changed as text, for the log. Every file is looked at first, whatever the release: if
#' one has the text more or less often than expected, this stops, names the file and changes none. A
#' file that isn't there has the text no times, as is right for a release that needs no change in it.
base_r_prepare_source <- function(source_dir, version) {
  times <- function(n) sprintf(if (n == 1L) "%d time" else "%d times", n)
  changed <- lapply(BASE_R_SOURCE_CHANGES, function(change) {
    path <- file.path(source_dir, change$file)
    expected <- change$times(numeric_version(version))
    if (!file.exists(path)) {
      if (expected) stop("R ", version, "'s source has no ", change$file, call. = FALSE)
      return()
    }
    text <- readChar(path, file.size(path), useBytes = TRUE)
    found <- sum(gregexpr(change$from, text, fixed = TRUE, useBytes = TRUE)[[1]] > 0L)
    if (found != expected) {
      stop("R ", version, "'s ", change$file, " has '", trimws(gsub("\\s+", " ", change$from)), "' ", times(found),
           ", not ", expected, call. = FALSE)
    }
    if (found) list(path = path, text = gsub(change$from, change$to, text, fixed = TRUE, useBytes = TRUE),
                    did = paste0(change$file, ": ", change$why))
  })
  changed <- Filter(Negate(is.null), changed)
  for (x in changed) writeBin(charToRaw(x$text), x$path)
  vapply(changed, `[[`, character(1), "did")
}

#' A file name relative to R's source folder, whether covr gave it absolute under `root` or
#' already relative.
base_r_relative <- function(file, root) {
  if (is.null(root) || !length(file)) return(file)
  prefix <- paste0(sub("/+$", "", root), "/")
  inside <- startsWith(file, prefix)
  file[inside] <- substring(file[inside], nchar(prefix) + 1L)
  file
}

#' The base package a file of R's sources belongs to, from its relative name: the package whose
#' folder holds its R code or compiled code, base for the interpreter's own folders, else NA.
#' scripts/earliest_r.R gives the packages and folders of releases before 3.0.0.
base_r_owner <- function(file, packages = BASE_R_PACKAGES, core_dirs = BASE_R_CORE_DIRS) {
  in_pkg <- grepl("^src/library/[^/]+/(R|src)/", file)
  owner <- ifelse(in_pkg, sub("^src/library/([^/]+)/.*$", "\\1", file), NA_character_)
  owner[!owner %in% packages] <- NA_character_
  core <- Reduce(`|`, lapply(core_dirs, function(d) startsWith(file, paste0(d, "/"))),
                 logical(length(file)))
  owner[is.na(owner) & !in_pkg & core] <- "base"
  owner
}

#' A file's name inside its package, as a CRAN package's would read: R/x and src/x for a
#' package's own files. The interpreter's files keep their names.
base_r_rename <- function(file, owner) {
  lib <- !is.na(owner) & grepl("^src/library/", file)
  file[lib] <- sub("^src/library/[^/]+/((R|src)/)", "\\1", file[lib])
  file
}

#' A copy of a srcfile's environment, so that renaming it leaves the caller's object alone.
base_r_copy_srcfile <- function(old) {
  new <- list2env(as.list.environment(old, all.names = TRUE), parent = emptyenv())
  class(new) <- class(old)
  new
}

#' The copy of an alias's original, a package's all.R, in which the #line directives of the
#' alias's file give its new name. covr finds a file's lines by matching the srcfile's name
#' against those directives, with its own matcher, and caches them by the original: so there is
#' one copy per original, in `originals`, shared by all its files.
base_r_renamed_original <- function(alias, new_name, originals) {
  id <- covr:::address(alias$original)
  o <- originals[[id]]
  if (is.null(o)) {
    o <- base_r_copy_srcfile(alias$original)
    o$lines <- getSrcLines(alias$original, 1, Inf)
    o$fixedNewlines <- TRUE
    class(o) <- c("srcfilecopy", "srcfile")
    originals[[id]] <- o
  }
  m <- covr:::match_line_directives(o$lines)
  hit <- which(m$filename == alias$filename)
  o$lines[hit] <- sprintf('#line %s "%s"', m$line_number[hit], new_name)
  o
}

#' Where each source file of `package` begins in `lines`, the text of `joined`, a file that R's
#' build made of them: line numbers, named by the files' names in R's sources under `source_dir`.
#'
#' The text alone decides: from its first line on, exactly one file must agree with it to that
#' file's last line, and the next one begins after it. Else this stops, and names the file.
base_r_sections <- function(lines, package, source_dir, joined) {
  dir <- file.path("src/library", package, "R")
  files <- list.files(file.path(source_dir, dir), "[.]R$", recursive = TRUE)
  files <- file.path(dir, files[!startsWith(files, "windows/")])
  sources <- lapply(stats::setNames(nm = files), function(f) readLines(file.path(source_dir, f), warn = FALSE))
  sources <- sources[lengths(sources) > 0L]
  no_match <- function(...) stop(joined, " doesn't match R's sources: ", sprintf(...), call. = FALSE)

  starts <- integer()
  at <- 1L
  while (at <= length(lines)) {
    left <- sources[setdiff(names(sources), names(starts))]
    agree <- vapply(left, function(s) {
      same <- lines[seq(at, length.out = length(s))] == s
      as.integer(sum(cumprod(same %in% TRUE)))
    }, integer(1))
    whole <- names(left)[agree == lengths(left)]
    if (length(whole) > 1L) no_match("its line %d begins %s alike", at, paste(whole, collapse = " and "))
    if (!length(whole)) {
      near <- which.max(agree)
      if (any(agree > 0L)) no_match("its line %d is not line %d of %s", at + agree[near], agree[near] + 1L, names(left)[near])
      after <- if (length(starts)) sprintf(", after %s,", names(starts)[length(starts)]) else ""
      no_match("its line %d%s begins no file of %s", at, after, dir)
    }
    starts[whole] <- at
    at <- at + length(left[[whole]])
  }
  starts
}

#' covr's entries `x`, of the files `file`, with the R code that R's build joined into one file
#' given back to its source files, and the files' new names.
#'
#' R's build joins a package's R files into one, with a #line directive before each, so covr knows
#' each function's own file. tcltk's Makefile joins them with cat alone, and covr then knows one
#' file, <build>/library/tcltk/R/tcltk, and its text. Their order in it is that of ls, which sorts
#' unix/zzz.R among the others, before utils.R, and puts Tk.R where the build's locale has it. So
#' base_r_sections() finds them by their text. An entry gets the name and the line numbers it has
#' in its own file, and a srcfile of that file's lines. covr's srcfile is left as it was.
base_r_unjoin <- function(x, file, source_dir) {
  pattern <- "^(.*/)?library/([^/]+)/R/\\2$"
  joined_files <- unique(file[grepl(pattern, file)])
  for (joined in joined_files[sub(pattern, "\\2", joined_files) %in% BASE_R_PACKAGES]) {
    entries <- which(file == joined)
    lines <- getSrcLines(attr(x[[entries[1]]]$srcref, "srcfile"), 1, Inf)
    starts <- base_r_sections(lines, sub(pattern, "\\2", joined), source_dir, joined)
    ends <- c(starts[-1] - 1L, length(lines))
    sections <- Map(function(name, from, to) srcfilecopy(name, lines[from:to]), names(starts), starts, ends)
    for (i in entries) {
      at <- as.integer(x[[i]]$srcref)
      section <- findInterval(at[1], starts)
      line_numbers <- c(1L, 3L, 7L, 8L)         # first and last line, and the same two as parsed
      at[line_numbers] <- at[line_numbers] - starts[[section]] + 1L
      x[[i]]$srcref <- srcref(sections[[section]], at)
      file[i] <- names(starts)[section]
    }
  }
  list(entries = x, file = file)
}

#' covr's coverage of R as one coverage object per base package, each file renamed as
#' base_r_rename() gives it, and the compiled files that belong to no package.
#'
#' Each file gets a fresh srcfile with its new name. covr's relocate_line_coverages() renames the
#' srcfile in place, but the entries of one file share it, and the caller's object would change too.
#' R builds each package's R code as one all.R of #line sections, so the functions of a file have
#' an alias of it; its copy gets a copy of all.R whose directives give the new name. R code joined
#' without #line directives goes to its own files first, by base_r_unjoin(), which reads R's
#' sources in `source_dir`.
#'
#' Stops if R code belongs to no package: no row would count it. Stops too if a package's lines, or
#' its lines run, differ from covr's count of the same entries before the split: then the figures
#' would be wrong.
base_r_split <- function(cov, source_dir = attr(cov, "root")) {
  x <- unclass(cov)
  file <- vapply(x, function(e) {
    f <- attr(e$srcref, "srcfile")$filename
    if (length(f)) f else ""
  }, character(1), USE.NAMES = FALSE)
  own <- base_r_unjoin(x, file, source_dir)
  x <- own$entries
  file <- own$file
  rel <- base_r_relative(file, attr(cov, "root"))
  owner <- base_r_owner(rel)
  renamed <- base_r_rename(rel, owner)
  # By the file's extension: .is_compiled_file() takes a name under src/ for a package's own src/.
  lost <- which(is.na(owner) & !.is_compiled_file(basename(rel)))
  if (length(lost)) {
    functions <- vapply(x[lost], function(e) c(e$functions, "no function")[1], character(1))
    code <- ifelse(nzchar(rel[lost]), rel[lost], paste("code with no file name, of", functions))
    stop("covr counted R code that no package owns: ", paste(unique(code), collapse = ", "), call. = FALSE)
  }

  owned <- which(!is.na(owner))
  files <- unique(file[owned])
  first <- owned[match(files, file[owned])]
  originals <- new.env(parent = emptyenv())
  copies <- lapply(first, function(i) {
    old <- attr(x[[i]]$srcref, "srcfile")
    new <- base_r_copy_srcfile(old)
    new$filename <- renamed[i]
    if (inherits(old, "srcfilealias")) new$original <- base_r_renamed_original(old, renamed[i], originals)
    new
  })
  at <- match(file, files)
  for (i in owned) attr(x[[i]]$srcref, "srcfile") <- copies[[at[i]]]

  attrs <- attributes(cov)
  attrs$names <- vapply(x, function(e) covr:::key(e$srcref), character(1), USE.NAMES = FALSE)
  attributes(x) <- attrs
  by_package <- lapply(stats::setNames(nm = BASE_R_PACKAGES), function(p) x[which(owner == p)])
  for (p in names(by_package)) {
    if (!length(by_package[[p]])) next
    lines <- function(y) { t <- covr::tally_coverage(y, by = "line"); c(nrow(t), sum(t$value > 0)) }
    before <- lines(cov[which(owner == p)])
    after <- lines(by_package[[p]])
    if (!identical(before, after)) {
      stop(sprintf("splitting changed covr's count of %s's lines: %d lines, %d run, before; %d and %d after",
                   p, before[1], before[2], after[1], after[2]), call. = FALSE)
    }
  }
  list(by_package = by_package, unowned = sort(unique(rel[is.na(owner) & nzchar(rel)])))
}

#' The two coverage objects that a run of base-r.yml kept in `raw_dir`, of R's `examples` and of its `tests`, each split by
#' package. `source_dir` is R's source.
base_r_kept <- function(raw_dir, source_dir) {
  lapply(c(examples = "examples", tests = "tests"), function(run) base_r_split(readRDS(file.path(raw_dir, sprintf("coverage-%s.rds", run))), source_dir)$by_package)
}

#' How many of a package's lines of compiled code R's examples ran, and how many its examples or its
#' tests, each also as a share, from its coverage by both. A line that both ran counts once.
#'
#' The lines are those of the tests' coverage, as in compiled_lines_total, so the shares by examples, by
#' tests and by either are of the same lines. Each object has every line of the same build once, run or
#' not. Where they differ, a message says so: a line that only the examples' counts is left out, and
#' one that only the tests' counts is one that the examples did not run.
base_r_compiled_by_examples <- function(examples, tests, package) {
  lines <- function(cov) {
    d <- .cov_df(cov)
    d <- d[d$is_compiled, , drop = FALSE]
    data.frame(at = paste(d$filename, d$first_line), run = d$covered, stringsAsFactors = FALSE)
  }
  ex <- lines(examples)
  te <- lines(tests)
  only <- c(sum(!ex$at %in% te$at), sum(!te$at %in% ex$at))
  if (any(only > 0L)) {
    message(sprintf("%s: lines of compiled code that only the examples' coverage counts, and that are left out: %d. Only the tests': %d.",
                    package, only[1], only[2]))
  }
  by_examples <- te$at %in% ex$at[ex$run]
  either <- by_examples | te$run
  pct <- function(run) if (length(run)) round(100 * mean(run), 4) else NA_real_
  data.frame(compiled_examples_covered = sum(by_examples), compiled_examples_pct = pct(by_examples),
             compiled_either_covered = sum(either), compiled_either_pct = pct(either))
}

#' One summary row per base package from R's examples and R's tests, with its files and
#' functions, and the files no package owns. See the interface in the base-R coverage plan.
#' `source_dir` is R's source folder, for a saved run whose own is no longer there.
base_r_rows <- function(examples, tests, info, failures, meta, source_dir = attr(tests, "root")) {
  ex <- base_r_split(examples, source_dir)
  te <- base_r_split(tests, source_dir)
  fp <- coverage_fingerprint()
  measured <- function(p) p == "datasets" || p %in% info$packages
  na_if_nan <- function(row) {
    for (n in names(row)) if (is.double(row[[n]]) && is.nan(row[[n]])) row[[n]] <- NA_real_
    row
  }

  rows <- lapply(BASE_R_PACKAGES, function(p) {
    s <- cbind(summarise_coverage(te$by_package[[p]]),
               base_r_compiled_by_examples(ex$by_package[[p]], te$by_package[[p]], p))
    examples_pct <- summarise_coverage(ex$by_package[[p]])$line_pct
    failed <- c(examples = p %in% failures$examples, tests = p %in% failures$tests)
    status <- if (p == "datasets") "ok"
              else if (!measured(p)) "covr_error"
              else if (any(failed)) "test_error"
              else "ok"
    if (status == "covr_error") {
      s[] <- lapply(s, function(v) v[NA_integer_])
      examples_pct <- NA_real_
    }
    row <- data.frame(
      package = p, version = meta$r_version, catalogue = "r",
      r_version = fp$r_version, covr_version = fp$covr_version, gcov_version = fp$gcov_version,
      locale = fp$locale, seed = fp$seed, s,
      coverage_tests_pct = s$line_pct, coverage_examples_pct = examples_pct,
      coverage_vignettes_pct = NA_real_,
      functions_not_measured = if (status == "covr_error") NA_integer_ else
        length(union(info$excluded[[p]], if (p == "base") info$no_srcref)),
      covr_status = status,
      tests_passed = status == "ok",
      fail_reason = switch(status,
        covr_error = sprintf("covr did not instrument %s", p),
        test_error = sprintf("R's %s failed for %s", paste(names(failed)[failed], collapse = " and "), p),
        NA_character_),
      attempts = 1L, run_seconds = meta$run_seconds,
      stringsAsFactors = FALSE)
    row$functions_not_measured <- as.integer(row$functions_not_measured)
    na_if_nan(row)
  })
  summary <- do.call(rbind, rows)

  kept <- summary$package[summary$covr_status != "covr_error"]
  tagged <- function(f) do.call(rbind, lapply(kept, function(p) .tag_pv(f(te$by_package[[p]]), p, meta$r_version)))
  list(summary = summary, file = tagged(file_coverage), func = tagged(function_coverage),
       unowned = sort(unique(c(ex$unowned, te$unowned))))
}

#' R's failing checks under the build's `tests` folder: the base packages whose examples
#' (Examples/P-Ex.Rout.fail) or own tests (P.Rcheck/tests/...) failed, or whose R CMD check
#' ended in an ERROR before it ran their tests (P.Rcheck/00check.log), and every other failure
#' as its path. That includes R's general tests, a check's other ERRORs, and any other
#' package's checks, which have no row.
base_r_failures <- function(tests_dir) {
  fails <- sort(list.files(tests_dir, "[.]Rout[.]fail$", recursive = TRUE))
  ex_pkg <- ifelse(grepl("^Examples/[^/]+-Ex[.]Rout[.]fail$", fails),
                   sub("^Examples/(.+)-Ex[.]Rout[.]fail$", "\\1", fails), NA_character_)
  te_pkg <- ifelse(grepl("^[^/]+[.]Rcheck/tests/.+[.]Rout[.]fail$", fails),
                   sub("^([^/]+)[.]Rcheck/.*$", "\\1", fails), NA_character_)
  ex <- ex_pkg %in% BASE_R_PACKAGES
  te <- te_pkg %in% BASE_R_PACKAGES

  # R CMD check's own log: a check that ended in an ERROR before "checking tests" never ran
  # the package's tests, and wrote no .Rout.fail. Any other ERROR is listed with the rest.
  logs <- list.files(tests_dir, "^00check[.]log$", recursive = TRUE)
  logs <- logs[grepl("^[^/]+[.]Rcheck/00check[.]log$", logs)]
  log_pkg <- sub("[.]Rcheck/00check[.]log$", "", logs)
  said <- lapply(file.path(tests_dir, logs), readLines, warn = FALSE)
  errored <- vapply(said, function(l) any(grepl("([.][.][.] ERROR$)|(^Status: .*ERROR)", l, useBytes = TRUE)), logical(1))
  tested <- vapply(said, function(l) any(grepl("^[*] checking tests", l, useBytes = TRUE)), logical(1))
  unrun <- errored & !tested & log_pkg %in% BASE_R_PACKAGES
  tests <- unique(c(te_pkg[te], log_pkg[unrun]))
  listed <- errored & !unrun & !log_pkg %in% c(tests, te_pkg[!is.na(te_pkg)])

  list(examples = unique(ex_pkg[ex]), tests = tests, general = sort(c(fails[!ex & !te], logs[listed])))
}

#' Stops unless R's checks ran to their end. A step that hit its time limit (124) or was killed
#' (137) stops the run, as does a failed build, instrumentation or collection, or a step with no
#' exit code. Failing examples or tests do not: make -k reports a failing check that way.
base_r_check_steps <- function(codes) {
  steps <- c("build", "instrument", "examples", "tests", "collect")
  codes <- stats::setNames(as.integer(codes[steps]), steps)
  unfinished <- steps[codes %in% c(124L, 137L)]
  if (length(unfinished)) stop("R's checks did not finish: ", paste(unfinished, collapse = ", "), call. = FALSE)
  failed <- steps[is.na(codes) | (codes != 0L & steps %in% c("build", "instrument", "collect"))]
  if (length(failed)) stop("R's ", paste(failed, collapse = ", "), " step did not succeed", call. = FALSE)
  invisible(TRUE)
}

#' The run's summary in Markdown, for the job summary and the release asset base-r-summary-<version>.md.
#' Of the files no package owns it names every R file and the first 20 compiled ones.
base_r_summary <- function(rows, failures, unowned, info) {
  s <- rows$summary
  pct <- function(x) ifelse(is.na(x), "", sprintf("%.1f%%", x))
  table <- c("| Package | Status | Tests | Examples | Compiled | Functions not measured |",
             "|---|---|---:|---:|---:|---:|",
             sprintf("| %s | %s | %s | %s | %s | %s |", s$package, s$covr_status, pct(s$line_pct),
                     pct(s$coverage_examples_pct), pct(s$compiled_line_pct),
                     ifelse(is.na(s$functions_not_measured), "", s$functions_not_measured)))
  general <- if (length(failures$general)) paste0("- `", failures$general, "`") else "None."
  compiled <- .is_compiled_file(basename(unowned))
  shown <- c(unowned[!compiled], utils::head(unowned[compiled], 20L))
  c("## Coverage of R's own packages", "", table, "",
    "### R's general failures", "", general, "",
    "### Files no package owns", "",
    sprintf("%d %s, left out of every row.", length(unowned), if (length(unowned) == 1L) "file" else "files"),
    if (length(shown)) c("", paste0("- `", shown, "`"), if (length(unowned) > length(shown)) "- ..."),
    "", sprintf("Functions covr could not byte-compile: %d.", length(info$uncompiled)))
}

#' Whether R's release `r_version` is still to be measured with covr `covr_version`: true when
#' the base-R shard is missing or can't be read, or lacks a row of any base package at that
#' version measured by that covr. Measuring the same release twice gives the same answer.
base_r_due <- function(shard_path, r_version, covr_version) {
  given <- function(x) length(x) == 1L && !is.na(x) && nzchar(x)
  if (!given(r_version)) stop("The R version to measure is missing", call. = FALSE)
  if (!given(covr_version)) stop("The covr version to measure with is missing", call. = FALSE)
  have <- tryCatch(suppressWarnings({
    con <- DBI::dbConnect(RSQLite::SQLite(), shard_path, flags = RSQLite::SQLITE_RO)
    on.exit(DBI::dbDisconnect(con))
    DBI::dbGetQuery(con, "SELECT package FROM coverage_summary WHERE version = ? AND covr_version = ?",
                    params = list(r_version, covr_version))$package
  }), error = function(e) character())
  !all(BASE_R_PACKAGES %in% have)
}

#' The release of R whose coverage the shard at `db_path` holds, such as "4.5.3", by which the files
#' of its run are named on the internal release. Stops, and names the fault, unless the shard's rows
#' are R's 14 base packages, each once and all of that one release.
base_r_shard_version <- function(db_path) {
  refuse <- function(...) stop(db_path, " is not the coverage of one release of R: ", ..., call. = FALSE)
  listed <- function(x) sub("(.*), ", "\\1 and ", paste(x, collapse = ", "))
  read <- function() {
    con <- DBI::dbConnect(RSQLite::SQLite(), db_path, flags = RSQLite::SQLITE_RO)
    on.exit(DBI::dbDisconnect(con))
    DBI::dbGetQuery(con, "SELECT package, version, catalogue FROM coverage_summary")
  }
  rows <- tryCatch(suppressWarnings(read()), error = function(e) refuse(conditionMessage(e)))
  foreign <- rows$package[!(rows$package %in% BASE_R_PACKAGES & rows$catalogue %in% "r")]
  if (length(foreign)) refuse("it has a row of ", foreign[1], ", which is not R's own")
  absent <- setdiff(BASE_R_PACKAGES, rows$package)
  if (length(absent)) refuse("it has no row of ", listed(absent))
  version <- unique(rows$version)
  if (length(version) > 1L) refuse("it has rows of R ", listed(version))
  if (anyDuplicated(rows$package)) refuse("it has more than one row of ", listed(unique(rows$package[duplicated(rows$package)])))
  if (!grepl("^[0-9]+[.][0-9]+[.][0-9]+$", version)) refuse("its version, '", version, "', is not a release of R")
  version
}

#' One run's R code and compiled code as one coverage object of R's sources, rooted where
#' covr's coverage of the R code is (or at `source_dir`).
base_r_combine <- function(code, compiled, source_dir) {
  x <- c(unclass(code), unclass(compiled))
  attrs <- attributes(code)
  attrs$names <- names(x)
  attrs$class <- "coverage"
  if (is.null(attrs$root)) attrs$root <- source_dir
  attributes(x) <- attrs
  x
}

#' Saves `object` as `path`, which appears only once it is written in full: a run killed while it
#' writes leaves <path>.part.
base_r_save <- function(object, path) {
  part <- paste0(path, ".part")
  saveRDS(object, part)
  if (!file.rename(part, path)) stop("could not name ", path, call. = FALSE)
  invisible(path)
}

#' The base-R run's two steps that the built R runs, from scripts/base_r_run.R:
#'
#' - `compiled <source_dir> <build_dir> <out.rds>`: the compiled coverage of the run that just
#'   ended, before its counts are deleted for the next run;
#' - `collect <source_dir> <build_dir> <traces_dir> <info.rds> <out.rds>`: the coverage of R's
#'   examples (R code in `<traces_dir>/examples`, compiled code from the compiled step's
#'   `<traces_dir>/examples-compiled.rds`) and of R's tests (`<traces_dir>/tests`, and the counts
#'   in the build now), R's failing checks, and from them `list(rows, unowned, summary_md)` in
#'   out.rds. What the rows are made of goes beside it, each file as soon as it is made: info.rds,
#'   coverage-examples.rds, coverage-tests.rds and failures.rds. So a run whose split stops can be
#'   split again by base_r_rows(), without measuring for hours.
#'
#' The rows' version is the running R's, the R that was built. BASE_R_RUN_SECONDS, when set, is
#' the time the run took.
#'
#' gcov is read in this process alone (`cores = 1L`). This R is the one measured: covr makes its
#' forked children write their gcov counts on exit, so a forked reader would add this process's
#' own counts to the files while the others read them. Its own counts are written when it exits,
#' after the reading, and the workflow deletes them.
base_r_run <- function(args, code_coverage = covr::base_r_code_coverage,
                       compiled_coverage = function(build_dir, source_dir)
                         covr::base_r_compiled_coverage(build_dir, source_dir, cores = 1L)) {
  if (identical(args[1], "compiled") && length(args) == 4L) {
    saveRDS(compiled_coverage(args[3], args[2]), args[4])
    return(invisible(args[4]))
  }
  if (!identical(args[1], "collect") || length(args) != 6L) {
    stop("usage: base_r_run.R compiled <source_dir> <build_dir> <out.rds>\n",
         "       base_r_run.R collect <source_dir> <build_dir> <traces_dir> <info.rds> <out.rds>", call. = FALSE)
  }
  source_dir <- args[2]; build_dir <- args[3]; traces <- args[4]; out <- args[6]
  beside <- function(name) file.path(dirname(out), name)
  info <- readRDS(args[5])
  base_r_save(info, beside("info.rds"))
  examples <- base_r_combine(code_coverage(file.path(traces, "examples"), source_dir),
                             readRDS(file.path(traces, "examples-compiled.rds")), source_dir)
  base_r_save(examples, beside("coverage-examples.rds"))
  tests <- base_r_combine(code_coverage(file.path(traces, "tests"), source_dir),
                          compiled_coverage(build_dir, source_dir), source_dir)
  base_r_save(tests, beside("coverage-tests.rds"))
  failures <- base_r_failures(file.path(build_dir, "tests"))
  base_r_save(failures, beside("failures.rds"))
  seconds <- suppressWarnings(as.numeric(Sys.getenv("BASE_R_RUN_SECONDS")))
  rows <- base_r_rows(examples, tests, info, failures,
                      meta = list(r_version = as.character(getRversion()), run_seconds = seconds))
  saveRDS(list(rows = rows, unowned = rows$unowned,
               summary_md = base_r_summary(rows, failures, rows$unowned, info)), out)
  invisible(out)
}
