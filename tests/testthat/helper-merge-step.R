#' Runs update.yml's merge step in a new folder, against the fake public release of helper-publish.R.
#' `shards` and `prior` are database files: what the collect legs and base-r.yml left on the internal
#' release, and the public database as it was. `public` holds the other files of the public release
#' (name = text). `dictionary` is the dictionary.csv the step finds, and `scripts` replaces scripts by
#' lines of code. `fail` and `states` are as in local_fake_gh(). Gives the step's exit status and
#' output, the public database after it, the folder and the fake release.
publish_coverage <- function(shards, prior = NULL, dictionary = normalizePath(test_path("..", "..", "dictionary.csv"), mustWork = FALSE),
                             scripts = list(), public = list(), fail = character(0), env = parent.frame()) {
  gh <- local_fake_gh(c(if (!is.null(prior)) list("cran-coverage.db" = prior), public), fail = fail, env = env)
  root <- local_checkout(env = env)
  for (f in names(scripts)) writeLines(scripts[[f]], file.path(root, "scripts", f))
  if (file.exists(dictionary)) file.copy(dictionary, file.path(root, "dictionary.csv"))
  dir.create(file.path(root, "internal"))
  file.copy(shards, file.path(root, sprintf("internal/cran-coverage-shard-%d.db", seq_along(shards))))
  dir.create(file.path(root, "bin"))
  # The internal release is a folder; every other call is for the fake release.
  writeLines(c(
    "#!/usr/bin/env bash",
    "case \"$1 $2 $3\" in",
    "  'release view internal') for f in internal/*; do [ -e \"$f\" ] && jq -n --arg n \"$(basename \"$f\")\" '{name: $n}'; done |",
    "    jq -s '{assets: .}' | jq -r \"$7\" ;;",
    "  'release download internal') mkdir -p \"$7\"; cp internal/$5 \"$7\"/ ;;",
    "  *) exec \"$FAKE_GH_DIR/bin/gh\" \"$@\" ;;",
    "esac"), file.path(root, "bin", "gh"))
  # The code of -e goes through a file, since the sh of macOS reads the backslashes in it.
  writeLines(c("#!/usr/bin/env bash",
               "if [ \"$1\" = -e ]; then code=$(mktemp code.XXXXXX); printf '%s\\n' \"$2\" > \"$code\"; set -- \"$code\"; fi",
               sprintf("exec '%s' \"$@\"", file.path(R.home("bin"), "Rscript"))), file.path(root, "bin", "Rscript"))
  Sys.chmod(file.path(root, "bin", c("gh", "Rscript")), "755")
  got <- withr::with_envvar(
    c(PUBLIC_TAG = "current", INTERNAL_TAG = "internal"),
    withr::with_path(file.path(root, "bin"), action = "prefix",
                     run_step("Merge shard databases and publish the canonical database", root)))
  c(got, list(db = gh$path("cran-coverage.db"), root = root, gh = gh))
}

#' What `sql` gives in the database at `path`.
from_db <- function(path, sql) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbGetQuery(con, sql)
}
