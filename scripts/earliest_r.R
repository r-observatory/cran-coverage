# Coverage of the compiled code of R 0.49 to 2.15.3. covr can't run in these releases, so gcov alone counts, in the
# container where scripts/earliest_r.sh builds each release and runs its examples and its tests. This makes one row per
# package of what gcov counted. It runs in today's R, with the rules of scripts/base_r.R for whose code is whose.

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

#' The workflow's list of measuring jobs, in JSON.
earliest_r_jobs <- function(releases) {
  sprintf("[%s]", paste(sprintf('{"release":"%s","archive":"%s"}', releases, earliest_r_archive(releases)), collapse = ","))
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
#' that the shares by examples, by tests and by either are of the same ones.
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
  all[!is.na(all$package), ]
}

#' What a release's measuring noted in facts.tsv: a kind, a name and a value each.
earliest_r_facts <- function(dir) {
  x <- strsplit(readLines(file.path(dir, "facts.tsv"), warn = FALSE), "\t", fixed = TRUE)
  x <- vapply(x, function(f) c(f, "", "")[1:3], character(3))
  data.frame(kind = x[1, ], name = x[2, ], value = x[3, ], stringsAsFactors = FALSE)
}

#' One row per package with compiled code, for coverage_summary, of the release measured in `dir`, and the lines, the
#' facts and the steps they are made of, and the packages whose compiled code R's build left out. What only covr can
#' count is empty.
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
  steps <- utils::read.table(file.path(dir, "steps.tsv"), col.names = c("step", "seconds", "code"), stringsAsFactors = FALSE)
  pct <- function(run) round(100 * mean(run), 4)
  rows <- lapply(sort(unique(lines$package)), function(p) {
    examples <- lines$examples[lines$package == p]
    tested <- tests[lines$package == p]
    either <- if (has_tests) examples | tested else examples
    failed <- c(examples = grepl("^stopped", fact("examples", p)), tests = any(facts$kind == "own-failed" & facts$name == p))
    pages <- as.integer(strsplit(fact("pages", p), " of ", fixed = TRUE)[[1]])
    data.frame(
      package = p, version = release, catalogue = "r", r_version = release, covr_version = NA_character_,
      gcov_version = fact("system", "gcov"), locale = fact("system", "locale"), seed = NA_integer_,
      line_pct = NA_real_, expr_pct = NA_real_, lines_total = NA_integer_, lines_covered = NA_integer_, lines_missed = NA_integer_,
      expr_total = NA_integer_, expr_covered = NA_integer_, expr_missed = NA_integer_,
      compiled_line_pct = if (has_tests) pct(tested) else NA_real_,
      compiled_lines_total = length(examples),
      compiled_lines_covered = if (has_tests) sum(tested) else NA_integer_,
      compiled_examples_covered = sum(examples), compiled_examples_pct = pct(examples),
      compiled_either_covered = sum(either), compiled_either_pct = pct(either),
      example_pages = pages[2], example_pages_ok = pages[1],
      coverage_tests_pct = NA_real_, coverage_examples_pct = NA_real_, coverage_vignettes_pct = NA_real_, functions_not_measured = NA_integer_,
      covr_status = if (any(failed)) "test_error" else "ok", tests_passed = !any(failed),
      fail_reason = if (any(failed)) sprintf("R's %s failed for %s", paste(names(failed)[failed], collapse = " and "), p) else NA_character_,
      attempts = 1L, run_seconds = as.numeric(sum(steps$seconds)), stringsAsFactors = FALSE)
  })
  has_code <- grep("^src/library/[^/]+/src(-c)?/.*[.](c|cc|f)$", readLines(file.path(dir, "files.txt"), warn = FALSE), value = TRUE)
  list(summary = do.call(rbind, rows), lines = lines, facts = facts, steps = steps,
       not_built = setdiff(sub("^src/library/([^/]+)/.*$", "\\1", has_code), lines$package))
}

#' Why the measured `release` must not be published, as text, or nothing. `x` is from earliest_r_rows().
earliest_r_faults <- function(x, release) {
  facts <- x$facts
  value <- function(kind) facts$value[facts$kind == kind]
  ran <- function(run) sum(x$lines[[run]][x$lines$package == "base"])
  base <- sum(x$lines$package == "base")
  # A start of R runs a fixed part of base. Less than a twentieth more means that nothing else ran.
  idle <- vapply(intersect(c("examples", "tests"), names(x$lines)), function(run) {
    if (run == "tests" && identical(value("tests"), "none") || ran(run) - ran("start") >= base / 20) return("")
    sprintf("R's %s ran %d lines of base, and starting R runs %d", run, ran(run), ran("start"))
  }, "")
  said <- facts$value[facts$kind == "system" & facts$name == "version"]
  asked <- sub("^([0-9]+[.][0-9]+)$", "\\1.0", sub("-.*$", "", release))
  pages <- facts[facts$kind == "pages", ]
  none <- startsWith(pages$value, "0 of ")
  not_run <- x$summary$package[x$summary$compiled_either_covered == 0L]
  at <- function(r) match(r, EARLIEST_R_RELEASES, nomatch = 0L)
  known <- at(release) >= at(EARLIEST_R_NOT_RUN$first) & at(release) <= at(EARLIEST_R_NOT_RUN$last)
  not_run <- setdiff(not_run, EARLIEST_R_NOT_RUN$package[known])
  late <- x$steps$step[x$steps$code == 124L & !grepl("/", x$steps$step, fixed = TRUE)]
  faults <- c(
    if (!length(said)) "it doesn't say which R it is"
    else if (!identical(said, asked) && !identical(said, sub("-.*$", "", release))) paste("it says that it is R", said),
    if (!any(facts$kind == "examples")) "no examples were run",
    idle[nzchar(idle)],
    sprintf("none of the %s help pages of %s ended well", sub("0 of ", "", pages$value[none], fixed = TRUE), pages$name[none]),
    if (length(x$not_built)) paste("its build left out the compiled code of", paste(x$not_built, collapse = ", ")),
    if (length(not_run)) paste("neither its examples nor its tests ran a line of", paste(not_run, collapse = ", ")),
    if (length(late)) paste("ended by its time limit:", paste(late, collapse = ", ")))
  if (length(faults)) sprintf("R %s: %s", release, unname(faults)) else character()
}

#' Makes one database of the rows of every release in `releases` that `run`, a run's number, measured, `out`/earliest-r.db,
#' and one of R 3.0.0's, the check, `out`/check-3.0.0.db. Beside the rows, the table earliest_r_measured says for each
#' release which run measured it, in which image, and which tests failed. The merge into the public database leaves it
#' out. `raw` holds the releases' files earliest-r-raw-<release>.tar.gz. Gives why the run must not be published, or nothing.
earliest_r_collect <- function(releases, raw, out, run) {
  dir.create(out, showWarnings = FALSE, recursive = TRUE)
  files <- file.path(out, c("earliest-r.db", sprintf("check-%s.db", EARLIEST_R_CHECK)))
  unlink(files)
  faults <- character()
  for (r in releases) {
    kept <- file.path(raw, sprintf("earliest-r-raw-%s.tar.gz", r))
    if (!file.exists(kept)) {
      faults <- c(faults, sprintf("R %s: it was not measured to its end; its job's log says why", r))
      next
    }
    dir <- tempfile("release")
    utils::untar(kept, exdir = dir)
    x <- tryCatch(earliest_r_rows(dir, r), error = function(e) conditionMessage(e))
    unlink(dir, recursive = TRUE)
    if (is.character(x)) {
      faults <- c(faults, x)
      next
    }
    faults <- c(faults, earliest_r_faults(x, r))
    named <- function(kind) unique(x$facts$name[x$facts$kind == kind])
    failed <- c(sub("^tests/", "", named("failed")), sprintf("check of %s", named("recommended-failed")))
    image <- c(x$facts$value[x$facts$kind == "system" & x$facts$name == "image"], NA)[1]
    con <- open_db(files[if (r == EARLIEST_R_CHECK) 2L else 1L])
    upsert_coverage(con, x$summary, NULL, NULL)
    DBI::dbWriteTable(con, "earliest_r_measured", append = TRUE, value = data.frame(
      version = r, run = run, image_sha256 = image, failed_tests = paste(failed, collapse = ", "), stringsAsFactors = FALSE))
    DBI::dbDisconnect(con)
  }
  faults
}

#' The table earliest_r_measured of a database, or an empty one.
earliest_r_measured <- function(con) {
  if (DBI::dbExistsTable(con, "earliest_r_measured")) return(DBI::dbReadTable(con, "earliest_r_measured"))
  data.frame(version = character(), run = character(), image_sha256 = character(), failed_tests = character(), stringsAsFactors = FALSE)
}

#' Puts a run's rows into the shard that holds all these releases, a new one when it isn't there. A release's rows take
#' the place of all that it had. Stops, and changes nothing, at a row that doesn't belong in it, when the shard would hold
#' releases of two images, and when it has rows of a newer run for one of these releases. A shard that has these very rows
#' is left as it is, so that it needn't be sent again. Gives the releases.
earliest_r_merge <- function(run_db, shard_db) {
  refuse <- function(...) stop(run_db, " ", ..., call. = FALSE)
  run <- DBI::dbConnect(RSQLite::SQLite(), run_db, flags = RSQLite::SQLITE_RO)
  rows <- DBI::dbGetQuery(run, "SELECT * FROM coverage_summary ORDER BY rowid")
  measured <- earliest_r_measured(run)
  DBI::dbDisconnect(run)
  later <- unique(rows$version[earliest_r_number(rows$version) >= "3.0.0"])
  if (length(later)) refuse("has rows of ", paste(later, collapse = ", "), ", which scripts/base_r.R measures")
  unknown <- setdiff(rows$version, EARLIEST_R_RELEASES)
  if (length(unknown)) refuse("has rows of ", paste(unknown, collapse = ", "), ", which is not in EARLIEST_R_RELEASES")
  if (!nrow(rows) || !all(rows$catalogue %in% "r" & rows$package %in% c(BASE_R_PACKAGES, EARLIEST_R_GONE))) {
    refuse("has a row that is not of R's own packages, or none at all")
  }
  releases <- unique(rows$version)
  image <- unique(measured$image_sha256)
  if (!setequal(measured$version, releases) || !isTRUE(image > "")) refuse("doesn't say in which image, one for all, its releases were measured")
  con <- open_db(shard_db)
  on.exit(DBI::dbDisconnect(con))
  tables <- intersect(c("coverage_summary", "earliest_r_measured"), DBI::dbListTables(con))
  if ("coverage_summary" %in% tables) {
    there <- DBI::dbGetQuery(con, "SELECT * FROM coverage_summary")
    was <- earliest_r_measured(con)
    kept <- setdiff(there$version, releases)
    other <- kept[!was$image_sha256[match(kept, was$version)] %in% image]
    if (length(other)) {
      refuse("has releases that were measured in another image than ", paste(other, collapse = ", "), " in the shard; measure all in one image")
    }
    newer <- releases[which(as.numeric(was$run[match(releases, was$version)]) > as.numeric(measured$run[match(releases, measured$version)]))]
    if (length(newer)) {
      refuse("is from run ", measured$run[1], ", and the shard has a newer run's rows of ", paste(newer, collapse = ", "))
    }
    text <- function(d, as) lapply(d[do.call(order, unname(d[intersect(c("version", "package"), names(d))])), intersect(names(as), names(d))], as.character)
    same <- function(old, new) identical(text(old[old$version %in% releases, ], new), text(new, new))
    if (same(there, rows) && same(was, measured)) return(releases)
  }
  DBI::dbWithTransaction(con, {
    for (table in tables) for (r in releases) DBI::dbExecute(con, sprintf("DELETE FROM %s WHERE version = ?", table), params = list(r))
    upsert_coverage(con, rows, NULL, NULL)
    DBI::dbWriteTable(con, "earliest_r_measured", measured, append = TRUE)
  })
  releases
}
