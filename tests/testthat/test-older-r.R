# What releases of R before 4.1.0 need to be measured: stand-ins for functions base R did not have yet
# (scripts/older_r.R), and covr, with what it needs, adapted to run in them (scripts/covr_for_older_r.R).

scripts <- test_path("..", "..", "scripts")

#' What scripts/older_r.R defines in R `version`, in an environment.
older_r <- function(version) {
  env <- new.env()
  env$getRversion <- function() numeric_version(version)
  sys.source(file.path(scripts, "older_r.R"), env)
  rm("getRversion", envir = env)
  env
}

test_that("each release gets the functions it lacks, and R 4.1.0 none", {
  has <- function(version) ls(older_r(version), all.names = TRUE)
  expect_identical(has("4.1.0"), character())
  expect_identical(has("4.0.0"), character())
  since <- c("4.0.0" = "unlink", "3.5.0" = "isFALSE", "3.3.0" = "startsWith", "3.3.0" = "endsWith", "3.3.0" = "validUTF8",
             "3.2.0" = "dir.exists", "3.2.0" = "file.size", "3.2.0" = "lengths", "3.2.0" = "trimws", "3.2.0" = "get0",
             "3.1.0" = "anyNA")
  # The last release without a function and the first with it.
  for (version in c("3.6.3", "3.5.0", "3.4.4", "3.3.0", "3.2.5", "3.2.0", "3.1.3", "3.1.0", "3.0.3", "3.0.0")) {
    expect_setequal(has(version), since[numeric_version(version) < names(since)])
  }
})

#' Expects the stand-in for the base function `name` to give what today's R gives for each of the calls,
#' which are lists of arguments.
expect_same <- function(name, ...) {
  stand_in <- older_r("3.0.0")[[name]]
  for (args in list(...)) {
    expect_identical(do.call(stand_in, args), do.call(get(name, baseenv()), args),
                     info = paste(name, paste(deparse(args), collapse = " ")))
  }
}

test_that("the stand-ins for functions of text give what R's own give", {
  files <- c("src/library/stats/R/lm.R", "src/main/eval.c", NA, "")
  expect_same("startsWith", list(files, "src/library/"), list(files, ""), list(character(), "src/"), list("src/main/eval.c", character()),
              list("src/main/eval.c", c("src/library/", "src/main/", "", NA)), list(files, c("src/library/", "src/library/", "a", "")),
              list("src", "src/library/"), list("\u00e9t\u00e9.R", "\u00e9t"))
  expect_same("endsWith", list(c("1*", "5", "*", "", NA), "*"), list(character(), "*"), list("5*", character()),
              list("eval.c", c(".c", ".R", "src/main/eval.c", "", NA)), list("\u00e9t\u00e9", "t\u00e9"))
  expect_same("trimws", list(c(" a b\t", "\r\n x \n", "", NA)), list(" a ", which = "left"), list(" a ", which = "right"),
              list("\t a \n", which = "both"), list(character()))
  expect_same("validUTF8", list(c("a", "\u00e9", "caf\xe9", "", NA)), list(character()))
})

test_that("the stand-ins for functions of files give what R's own give", {
  dir <- withr::local_tempdir()
  file <- file.path(dir, "a.rds")
  writeLines("some text", file)
  file.create(file.path(dir, "empty"))
  there <- c(dir, paste0(dir, "/"), file, file.path(dir, "empty"), file.path(dir, "missing"))
  expect_same("dir.exists", list(there), list(file), list(character()), list(NA_character_))
  expect_same("file.size", list(there[-(1:2)]), list(file.path(dir, "missing")), list(character()))
  # Neither R before 4.0.0 nor its unlink() has `expand`, so it mustn't be handed on.
  unlink_older <- older_r("3.6.3")$unlink
  expect_false("expand" %in% all.names(body(unlink_older)))
  expect_identical(unlink_older(c(file, file.path(dir, "missing")), expand = FALSE), 0L)
  expect_false(file.exists(file))
  expect_identical(unlink_older(character(), expand = FALSE), 0L)
  unlink_older(dir, recursive = TRUE, expand = FALSE)
  expect_false(dir.exists(dir))
  dir.create(dir)
})

test_that("the other stand-ins give what R's own give", {
  expect_same("lengths", list(list(a = 1:3, b = NULL, 4)), list(list(1:2, "a")), list(list()), list(NULL), list(c("a", "b")),
              list(list(a = 1:3), use.names = FALSE), list(regmatches("a1b22", gregexpr("[0-9]+", "a1b22"))))
  expect_same("anyNA", list(c("a", NA)), list("a"), list(NULL), list(character()), list(names(list(1))), list(list(1, NA)))
  expect_same("isFALSE", list(FALSE), list(TRUE), list(NA), list(NULL), list(c(FALSE, FALSE)), list(c(a = FALSE)), list("FALSE"), list(0))
  env <- list2env(list(number = 1, "_f" = mean), parent = baseenv())
  expect_same("get0", list("number", envir = env, inherits = FALSE), list("absent", envir = env, inherits = FALSE),
              list("absent", envir = env, ifnotfound = character()), list("number", envir = env, mode = "function", inherits = FALSE),
              list("_f", env, mode = "function", inherits = FALSE), list(".Call", envir = env, mode = "function"),
              list("sum", envir = env, inherits = FALSE))
  get0_older <- older_r("3.0.0")$get0
  here <- "in the frame it is called from"
  expect_identical(get0_older("here"), here)
})

#' Runs scripts/base_r_run.R in R `version` with a stand-in for the run itself, and gives what the run finds:
#' the scripts read before it, in their order, and whether options() was asked to keep text as text.
base_r_run_in <- function(version) {
  env <- new.env()
  env$found <- list(scripts = character(), options = list())
  env$getRversion <- function() numeric_version(version)
  env$source <- function(file, ...) env$found$scripts <- c(env$found$scripts, file)
  env$options <- function(...) env$found$options <- c(env$found$options, list(...))
  env$base_r_run <- function(args) env$ran <- env$found
  sys.source(file.path(scripts, "base_r_run.R"), env)
  env$ran
}

test_that("the run in the R that is measured has the stand-ins before the other scripts, and text stays text", {
  for (version in c("3.0.0", "3.6.3", "4.0.0", "4.6.2")) {
    ran <- base_r_run_in(version)
    expect_identical(ran$scripts, file.path("scripts", c("older_r.R", "config.R", "coverage.R", "base_r.R")), info = version)
    # data.frame() makes factors of text before R 4.0.0, and the option is on its way out after it.
    expect_identical(ran$options, if (version < "4") list(stringsAsFactors = FALSE) else list(), info = version)
  }
})

test_that("the scripts that the measured R reads have no syntax that R 3.0.0 can't read", {
  for (file in c("older_r.R", "instrument_base_r.R", "base_r_run.R", "config.R", "coverage.R", "base_r.R")) {
    d <- utils::getParseData(parse(file.path(scripts, file), keep.source = TRUE, encoding = "UTF-8"))
    # The pipe, \(x) and raw strings.
    newer <- d$token %in% c("PIPE", "PLACEHOLDER", "'\\\\'") | (d$token == "STR_CONST" & grepl("^[rR][\"']", d$text))
    expect_identical(d$line1[newer], integer(), info = file)
  }
})

#' A made-up copy of CRAN's index, as available.packages() gives it: `packages` maps each package to its
#' version, what it asks of R (NA for nothing) and what it imports.
cran_index <- function(packages) {
  field <- function(i) vapply(packages, function(p) as.character(c(p, NA, NA)[i]), "")
  r <- field(2)
  cbind(Package = names(packages), Version = field(1), Depends = ifelse(is.na(r), NA, sprintf("R (>= %s), methods", r)),
        Imports = field(3), LinkingTo = NA_character_)
}

#' Two copies of CRAN: covr, which asks for R 4.1.0, and the packages it needs, some of which ask for less in
#' the older copy. `newest` and `older` change the packages of each.
cran_copies <- function(newest = list(), older = list()) {
  imports <- "cli (>= 2.5.0), curl, digest, grDevices, httr2 (>= 1.0.4),\n        rex, rlang, utils, withr (>=\n        1.0.2), yaml"
  list("2026-12-12" = cran_index(utils::modifyList(list(
         covr = c("4.1.0", "4.1.0", imports), cli = c("3.6.6", "3.4.0", "utils"), rlang = c("1.3.0", "4.0.0", "utils"),
         withr = c("3.0.3", "3.6.0", "graphics, grDevices"), rex = "1.2.2", digest = c("0.6.39", "3.3.0"), yaml = "2.3.12",
         assertthat = "0.2.1"), newest)),
       "2019-06-03" = cran_index(utils::modifyList(list(
         covr = c("3.2.1", "3.1.0", "crayon"), cli = c("1.1.0", "2.10", "assertthat"), rlang = c("0.3.4", "3.1.0"), assertthat = "0.2.1",
         withr = c("2.1.2", "3.0.2"), rex = c("1.1.2", NA, "lazyeval"), digest = c("0.6.19", "3.1.0"), yaml = "2.2.0"), older)))
}

test_that("each package is the newest whose version allows the release, and covr the pinned one", {
  chosen <- covr_choose("3.6.3", cran_copies())
  expect_named(chosen, c("package", "version", "copy", "lifted"))
  expect_identical(tail(chosen$package, 1), "covr")
  rownames(chosen) <- chosen$package
  # covr's own requirement is always lifted, and what it needs for uploads alone is left out.
  expect_identical(chosen["covr", -1], data.frame(version = "4.1.0", copy = "2026-12-12", lifted = TRUE, row.names = "covr"))
  expect_setequal(chosen$package, c("cli", "digest", "rex", "rlang", "withr", "yaml", "covr"))
  expect_identical(chosen[c("cli", "rlang", "withr"), "version"], c("3.6.6", "0.3.4", "3.0.3"))
  expect_identical(chosen[c("cli", "rlang", "withr"), "copy"], c("2026-12-12", "2019-06-03", "2026-12-12"))
  expect_identical(chosen$package[chosen$lifted], "covr")
})

test_that("a package that no copy has for the release is the newest that asks for the least, with that lifted", {
  chosen <- covr_choose("3.0.0", cran_copies())
  expect_identical(chosen[chosen$package == "withr", ]$version, "2.1.2")
  expect_identical(chosen$package[chosen$lifted], c("withr", "covr"))
  # Both copies ask for as little: the newer one is taken.
  chosen <- covr_choose("3.0.0", cran_copies(newest = list(withr = c("3.0.3", "3.0.2"))))
  expect_identical(chosen[chosen$package == "withr", ]$version, "3.0.3")
  expect_true(chosen[chosen$package == "withr", ]$lifted)
})

test_that("what a package needs comes before it, once, and by the version that is taken", {
  chosen <- covr_choose("3.3.0", cran_copies(older = list(withr = c("2.1.2", "3.0.2", "assertthat"))))
  # cli 1.1.0 and withr 2.1.2 need assertthat, which the newer versions of them don't.
  expect_identical(chosen$package, c("assertthat", "cli", "digest", "rex", "rlang", "withr", "yaml", "covr"))
  expect_false("lazyeval" %in% chosen$package)
})

test_that("packages that don't run in the oldest releases have stand-ins, which are in no copy", {
  stand_ins <- function(r) with(covr_choose(r, cran_copies()), sort(package[is.na(copy)]))
  expect_identical(stand_ins("3.2.0"), character())
  expect_identical(stand_ins("3.1.3"), c("cli", "rlang"))
  expect_identical(stand_ins("3.1.0"), c("cli", "rlang"))
  expect_identical(stand_ins("3.0.3"), c("cli", "digest", "rlang", "yaml"))
  expect_false("assertthat" %in% covr_choose("3.1.3", cran_copies())$package)
})

test_that("a copy without a package that an older copy has stops the run, and so does a package in no copy", {
  copies <- cran_copies(newest = list(rex = NULL))
  expect_error(covr_choose("3.6.3", copies), "2026-12-12 has no rex.*2019-06-03")
  # An older copy that lacks a package says nothing: it may be from before there was one.
  expect_identical(nrow(covr_choose("3.6.3", cran_copies(older = list(rex = NULL)))), 7L)
  expect_error(covr_choose("3.6.3", cran_copies(newest = list(rex = NULL), older = list(rex = NULL))), "no copy .* has rex")
  # covr is never taken from an older copy.
  expect_error(covr_choose("3.6.3", cran_copies(newest = list(covr = NULL))), "2026-12-12 has no covr")
})

#' A folder laid out as Posit's dated copies of CRAN, with an index for each of `dates` that has one package,
#' as the address covr_read_copies() takes.
served_copies <- function(dates, envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  for (date in dates) {
    dir.create(file.path(root, date, "src/contrib"), recursive = TRUE)
    writeLines(c("Package: rex", paste0("Version: ", substr(date, 1, 4), ".1")), file.path(root, date, "src/contrib/PACKAGES"))
  }
  paste0("file://", normalizePath(root))
}

test_that("the copies are read by their dates, newest first, and one that can't be read stops the run", {
  # The snapshot everything else is measured with comes first.
  expect_identical(CRAN_COPIES[1], PPM_SNAPSHOT)
  expect_false(is.unsorted(rev(CRAN_COPIES[-1]), strictly = TRUE))
  served <- served_copies(c("2026-12-12", "2019-06-03"))
  copies <- covr_read_copies(c("2026-12-12", "2019-06-03"), served)
  expect_identical(vapply(copies, function(x) x["rex", "Version"], ""), c("2026-12-12" = "2026.1", "2019-06-03" = "2019.1"))
  said <- tryCatch(covr_read_copies(c("2026-12-12", "2020-06-01", "2019-06-03"), served), error = conditionMessage)
  expect_match(said, "^can't read the copy of CRAN of 2020-06-01: ")
  expect_length(gregexpr("can't read the copy", said, fixed = TRUE)[[1]], 1L)
  # An index that can be read but has no packages is no copy of CRAN.
  writeLines(character(), file.path(sub("file://", "", served), "2019-06-03/src/contrib/PACKAGES"))
  expect_error(covr_read_copies(c("2026-12-12", "2019-06-03"), served), "copy of CRAN of 2019-06-03")
})

#' covr's source as the snapshot that base-r.yml pins has it, unpacked in a new folder. It is downloaded once
#' in a run of the tests. Without a connection the test is skipped on a desk, and fails on GitHub.
covr_source <- function(envir = parent.frame()) {
  kept <- file.path(tempdir(), "covr-of-the-snapshot")
  if (!dir.exists(file.path(kept, "covr"))) {
    date <- yaml::read_yaml(test_path("..", "..", ".github", "workflows", "base-r.yml"))$env$PPM_SNAPSHOT
    dir.create(kept, showWarnings = FALSE)
    tryCatch({
      known <- covr_read_copies(date)
      covr <- data.frame(package = "covr", version = known[[1]]["covr", "Version"], copy = date, lifted = TRUE)
      covr_fetch(covr, known, kept)
    }, error = function(e) {
      if (nzchar(Sys.getenv("CI")) || !grepl("^can't (read|download)", conditionMessage(e))) stop(e)
      skip(conditionMessage(e))
    })
  }
  dir <- withr::local_tempdir(.local_envir = envir)
  file.copy(file.path(kept, "covr"), dir, recursive = TRUE)
  file.path(dir, "covr")
}

#' The files in `dir`, each with a hash of what is in it.
hashes <- function(dir) {
  files <- list.files(dir, recursive = TRUE, all.files = TRUE)
  stats::setNames(unname(tools::md5sum(file.path(dir, files))), files)
}

#' The lines of `file` in covr's source that adapting it takes out, and the ones it puts in.
changed_lines <- function(before, after, file) {
  lines <- lapply(c(before, after), function(dir) readLines(file.path(dir, file), encoding = "UTF-8"))
  list(out = trimws(setdiff(lines[[1]], lines[[2]])), new = trimws(setdiff(lines[[2]], lines[[1]])))
}

test_that("covr is changed in just the files each release needs changed, and no other", {
  always <- c("DESCRIPTION", "R/aaa-older-r.R", "R/base_r.R", "src/reassign.c")
  for (r in c("4.0.5", "3.2.5", "3.1.3", "3.0.3", "3.0.0")) {
    dir <- covr_source()
    before <- hashes(dir)
    did <- covr_adapt(dir, r)
    after <- hashes(dir)
    # What only covr's own tests and vignettes need goes, and with it the list of checksums.
    gone <- setdiff(names(before), names(after))
    expect_match(gone, "^(MD5$|build/|tests/|vignettes/)", info = r)
    expect_length(grep("^(MD5$|build/|tests/|vignettes/)", names(after)), 0L)
    changed <- names(after)[!after %in% before | !names(after) %in% names(before)]
    expected <- c(always, if (r < "3.1.0") "R/replace.R")
    expect_setequal(changed, expected)
    # The log names each of them.
    expect_setequal(unique(sub(": .*", "", did)), expected)
  }
})

test_that("covr's R code differs in the lines that need it, and gets the stand-ins as they are", {
  original <- covr_source()
  adapted <- function(r) { dir <- covr_source(parent.frame()); covr_adapt(dir, r); dir }
  loader <- list(out = 'key_line <- grep("key <- env[[n]]", lines, fixed = TRUE)',
                 new = 'key_line <- grep("^ *key <- (env\\\\[\\\\[n\\\\]\\\\]|getFromFrame\\\\(n, env\\\\)) *$", lines)')
  folder <- list(out = '"                if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)",',
                 new = '"                if (!file.exists(dir)) dir.create(dir, recursive = TRUE)",')
  address <- list(out = "skipped <- vcapply(mget(names[skip], envir = env), address)",
                  new = "skipped <- vcapply(names[skip], function(name) address(env[[name]]))")
  for (r in c("4.0.5", "3.2.0", "3.1.3", "3.1.0", "3.0.3")) {
    dir <- adapted(r)
    expected <- rbind(if (r < "3.1.0") address, loader, if (r < "3.2.0") folder)
    got <- changed_lines(original, dir, "R/base_r.R")
    expect_identical(got$out, unlist(expected[, "out"], use.names = FALSE), info = r)
    expect_identical(got$new, unlist(expected[, "new"], use.names = FALSE), info = r)
    expect_identical(readLines(file.path(dir, "R/aaa-older-r.R")), readLines(file.path(scripts, "older_r.R")))
  }
  got <- changed_lines(original, adapted("3.0.3"), "R/replace.R")
  expect_identical(got$out, "list(")
  expect_true("record(" %in% got$new)
})

#' The value that the only assignment to `name` in `file` of covr's source gets, as code. covr's source is read
#' here and never run: the tests evaluate what adapting it put in, and nothing else.
assigned <- function(dir, file, name) {
  look <- function(x) {
    if (is.call(x) && identical(x[[1]], as.name("<-")) && identical(x[[2]], as.name(name))) return(list(x[[3]]))
    if (is.call(x) || is.expression(x)) unlist(lapply(as.list(x), function(y) if (!missing(y)) look(y)), recursive = FALSE)
  }
  found <- look(parse(file.path(dir, file), keep.source = FALSE, encoding = "UTF-8"))
  expect_length(found, 1L)
  found[[1]]
}

test_that("covr finds where base's loader reads an environment, in the words of every release", {
  dir <- covr_source()
  covr_adapt(dir, "4.0.5")
  key_line <- assigned(dir, "R/base_r.R", "key_line")
  # The lines of base's loader around it, up to R 4.0.0 and from R 4.0.1 on.
  for (key in c("            key <- getFromFrame(n, env)", "            key <- env[[n]]")) {
    lines <- c("            e <- mkenv()", key, "            data <- lazyLoadDBfetch(key, datafile, compressed, envhook)",
               "                attributes(e) <- data$attributes")
    expect_identical(eval(key_line, list(lines = lines)), 2L, info = key)
  }
})

test_that("before R 3.1.0 covr's record of a function holds what a list of the same names would", {
  dir <- covr_source()
  covr_adapt(dir, "3.0.3")
  f <- function(x) x
  record <- eval(assigned(dir, "R/replace.R", "record"))(
    env = globalenv(), name = as.name("f"), orig_value = 1, target_value = f, new_value = NULL)
  # An environment: that R copies what it puts in a list, and covr changes the function itself.
  expect_true(is.environment(record))
  expect_setequal(ls(record), c("env", "name", "orig_value", "target_value", "new_value"))
  expect_identical(record$target_value, f)
  expect_identical(record$name, as.name("f"))
})

test_that("covr's DESCRIPTION asks for R 3.0.0, and for nothing that doesn't install", {
  dir <- covr_source()
  read <- function() {
    x <- read.dcf(file.path(dir, "DESCRIPTION"))
    lapply(stats::setNames(nm = colnames(x)), function(f) gsub("\\s+", " ", x[, f][[1]]))
  }
  before <- read()
  covr_adapt(dir, "3.0.0")
  after <- read()
  expect_identical(after$Depends, "methods, R (>= 3.0.0)")
  packages <- function(x) sub("[ (].*", "", trimws(strsplit(x, ",")[[1]]))
  expect_identical(packages(after$Imports), setdiff(packages(before$Imports), c("curl", "httr2")))
  expect_setequal(setdiff(names(before), names(after)), c("Suggests", "VignetteBuilder"))
  same <- setdiff(names(after), c("Depends", "Imports"))
  expect_identical(after[same], before[same])
})

test_that("covr's C code gets the two macros once, after its last #include", {
  dir <- covr_source()
  covr_adapt(dir, "3.0.0")
  lines <- readLines(file.path(dir, "src/reassign.c"))
  at <- function(text) grep(text, lines, fixed = TRUE)
  defined <- c(at("#define SHALLOW_DUPLICATE_ATTRIB(to, from) DUPLICATE_ATTRIB(to, from)"),
               at("#define MARK_NOT_MUTABLE(x) SET_NAMED(x, 2)"))
  expect_length(defined, 2L)
  expect_identical(lines[defined - 1L], sprintf("#if R_VERSION < R_Version(%s)", c("3, 3, 0", "3, 0, 3")))
  expect_identical(lines[defined + 1L], c("#endif", "#endif"))
  expect_gt(min(defined), max(at("#include")))
  expect_lt(max(defined), at("SEXP covr_reassign_function(SEXP old_fun")[1])
  # Nothing else is new.
  expect_identical(lines[-c(defined - 1L, defined, defined + 1L)], readLines(file.path(covr_source(), "src/reassign.c")))
})

test_that("a covr whose lines are gone, or there twice, is not adapted, and stays as it was", {
  stops <- function(r, file, text, to, fault) {
    dir <- covr_source()
    path <- file.path(dir, file)
    lines <- readLines(path)
    expect_length(grep(text, lines, fixed = TRUE), 1L)
    writeLines(sub(text, to, lines, fixed = TRUE), path)
    before <- hashes(dir)
    expect_error(covr_adapt(dir, r), fault)
    expect_identical(hashes(dir), before, info = paste(file, text))
  }
  twice <- function(text) paste(text, text, sep = "\n")
  loader <- 'key_line <- grep("key <- env[[n]]", lines, fixed = TRUE)'
  stops("4.0.5", "R/base_r.R", loader, "", "covr's R/base_r.R has .* 0 times, not once")
  stops("4.0.5", "R/base_r.R", loader, twice(loader), "covr's R/base_r.R has .* 2 times, not once")
  folder <- "if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)"
  stops("3.1.3", "R/base_r.R", folder, "", "covr's R/base_r.R has .* 0 times, not once")
  address <- "vcapply(mget(names[skip], envir = env), address)"
  stops("3.0.3", "R/base_r.R", address, twice(address), "covr's R/base_r.R has .* 2 times, not once")
  stops("3.0.3", "R/replace.R", "      env = env,", "", "covr's R/replace.R has .* 0 times, not once")
  stops("4.0.5", "DESCRIPTION", "R (>= 4.1.0)", "", "covr's DESCRIPTION has .* 0 times, not once")
  stops("4.0.5", "DESCRIPTION", "curl, digest", "digest", "covr's DESCRIPTION has ' curl,' 0 times, not once")
  last_include <- "#include <stdint.h> // for uint64_t"
  stops("4.0.5", "src/reassign.c", last_include, "", "covr's src/reassign.c has .* 0 times, not once")
  stops("4.0.5", "src/reassign.c", last_include, twice(last_include), "covr's src/reassign.c has .* 2 times, not once")
  dir <- covr_source()
  file.rename(file.path(dir, "R/replace.R"), file.path(dir, "R/replacing.R"))
  before <- hashes(dir)
  expect_error(covr_adapt(dir, "3.0.3"), "covr has no R/replace.R")
  expect_identical(hashes(dir), before)
})

test_that("covr gets the stand-ins as they are now, and a copy of them that fails stops the run", {
  dir <- covr_source()
  copy <- file.path(dir, "R/aaa-older-r.R")
  writeLines("# From an earlier run into the same folder.", copy)
  covr_adapt(dir, "4.0.5")
  expect_identical(readLines(copy), readLines(file.path(scripts, "older_r.R")))

  dir <- covr_source()
  before <- hashes(dir)
  adapt <- covr_adapt
  environment(adapt) <- list2env(list(OLDER_R = file.path(dir, "none.R")), parent = environment(covr_adapt))
  expect_error(adapt(dir, "4.0.5"), "can't copy .*none.R to covr's R/aaa-older-r.R")
  expect_identical(hashes(dir), before)
})

#' The folder of copies of CRAN that `copies` describes, as cran_copies() gives them, as the address
#' covr_read_copies() takes. Each package has a source with its DESCRIPTION, and covr is the pinned one.
served_sources <- function(copies, envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  covr <- covr_source()
  for (date in names(copies)) {
    contrib <- file.path(root, date, "src/contrib")
    dir.create(contrib, recursive = TRUE)
    write.dcf(copies[[date]], file.path(contrib, "PACKAGES"))
    for (p in rownames(copies[[date]])) {
      sources <- withr::local_tempdir()
      if (p == "covr") file.copy(covr, sources, recursive = TRUE) else dir.create(file.path(sources, p))
      if (p != "covr") write.dcf(copies[[date]][p, , drop = FALSE], file.path(sources, p, "DESCRIPTION"))
      withr::with_dir(sources, utils::tar(file.path(contrib, sprintf("%s_%s.tar.gz", p, copies[[date]][p, "Version"])), p, "gzip",
                                          tar = "internal"))
    }
  }
  paste0("file://", normalizePath(root))
}

test_that("the script writes the sources and their order, and says where each package is from", {
  copies <- cran_copies()
  served <- served_sources(copies)
  dir <- file.path(withr::local_tempdir(), "sources")
  log <- capture.output(covr_for_older_r("3.0.0", "4.1.0", dir, covr_read_copies(names(copies), served), served))
  order <- readLines(file.path(dir, "order.txt"))
  expect_identical(order, c("cli", "digest", "rex", "rlang", "withr", "yaml", "covr"))
  expect_setequal(list.files(dir), c(order, "order.txt"))
  expect_identical(log[seq_along(order)],
                   c("cli 3.1.0, a stand-in", "digest 0.6.15, a stand-in", "rex 1.2.2 from 2026-12-12", "rlang 0.3.4, a stand-in",
                     "withr 2.1.2 from 2019-06-03, which asks for a newer R", "yaml 2.3.0, a stand-in",
                     "covr 4.1.0 from 2026-12-12, which asks for a newer R"))
  expect_true("covr's R/replace.R: record() makes it" %in% log)
  described <- function(p) read.dcf(file.path(dir, p, "DESCRIPTION"))[1, ]
  # withr 2.1.2 asks for R 3.0.2, and rex, which asks for none, is as it was.
  expect_identical(described("withr")[["Depends"]], "R (>= 3.0.0), methods")
  expect_identical(described("withr")[["Version"]], "2.1.2")
  expect_false("Depends" %in% names(described("rex")))
  expect_identical(described("covr")[["Depends"]], "methods, R (>= 3.0.0)")
})

test_that("nothing is written when the snapshot's covr isn't the one the rows will name", {
  dir <- file.path(withr::local_tempdir(), "sources")
  expect_error(covr_for_older_r("3.6.3", "4.2.0", dir, cran_copies()), "2026-12-12 has covr 4.1.0, not 4.2.0")
  expect_false(dir.exists(dir))
})

test_that("a source that can't be downloaded stops the run, and no order is written", {
  copies <- cran_copies()
  served <- served_sources(copies)
  file.remove(file.path(sub("file://", "", served), "2019-06-03/src/contrib/withr_2.1.2.tar.gz"))
  dir <- file.path(withr::local_tempdir(), "sources")
  capture.output(expect_error(
    suppressWarnings(covr_for_older_r("3.0.0", "4.1.0", dir, covr_read_copies(names(copies), served), served)),
    "can't download withr 2.1.2 from the copy of CRAN of 2019-06-03"))
  expect_false(file.exists(file.path(dir, "order.txt")))
})

test_that("the stand-ins for packages have every function covr calls in them", {
  dir <- covr_source()
  covr_adapt(dir, "3.0.0")
  calls <- unlist(lapply(list.files(file.path(dir, "R"), full.names = TRUE), function(file) {
    d <- utils::getParseData(parse(file, keep.source = TRUE, encoding = "UTF-8"))
    at <- which(d$token == "NS_GET")
    paste0(d$text[at - 1L], "::", d$text[at + 1L])
  }))
  for (package in names(COVR_STAND_INS)) {
    code <- new.env()
    eval(parse(text = COVR_STAND_INS[[package]]$code), code)
    called <- sub(".*::", "", grep(paste0("^", package, "::"), calls, value = TRUE))
    expect_gt(length(called), 0L)
    expect_identical(setdiff(called, ls(code)), character(), info = package)
  }
})

test_that("the stand-ins for packages install, and give covr's messages", {
  dir <- withr::local_tempdir()
  lib <- withr::local_tempdir()
  for (package in names(COVR_STAND_INS)) covr_stand_in(package, dir)
  R <- function(command, args) {
    out <- suppressWarnings(system2(file.path(R.home("bin"), command), args, stdout = TRUE, stderr = TRUE, env = paste0("R_LIBS=", lib)))
    expect_null(attr(out, "status"), info = paste(out, collapse = "\n"))
    out
  }
  R("R", c("CMD", "INSTALL", "--no-docs", "--no-multiarch", paste0("--library=", lib), file.path(dir, names(COVR_STAND_INS))))
  said <- withr::local_tempfile(lines = c(
    "writeLines(cli::format_error(c(\"Can't find {.path x}.\", i = \"Look again.\"), .envir = environment()))",
    "writeLines(paste0(cli::style_bold(\"a\"), cli::make_ansi_style(\"orange\")(\"b\"), cli::col_red(\"c\")))",
    "cat(rlang::is_interactive(), is.null(rlang::check_installed(\"stats\")), \"\\n\")",
    "writeLines(tryCatch(rlang::check_installed(\"not.there\"), error = conditionMessage))",
    "writeLines(tryCatch(digest::digest(1), error = conditionMessage))"))
  expect_identical(R("Rscript", c("--vanilla", said)),
                   c("Can't find {.path x}.", "Look again.", "abc", "FALSE TRUE ", "not.there is not installed", "digest is a stand-in"))
})
