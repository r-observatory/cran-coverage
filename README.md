# cran-coverage

Latest-version test coverage for CRAN packages, computed with covr in a fixed
deterministic environment and published as a rolling database plus raw covr
object tarballs.

## What it stores

- `coverage_summary` - one row per package/version: line and expression
  coverage, by-type coverage (tests/examples/vignettes), compiled-code
  coverage, the environment fingerprint, and the run status.
- `coverage_file`, `coverage_function` - per-file and per-function coverage,
  the latter joinable to the analyzer function records on (file, label).
- Raw covr objects, bundled by package first letter as `covr-raw-*.tar.gz`
  assets of the `internal-covr4` release.

## covr 3 and covr 4

Every current release was measured again with covr 4 in December 2026. Older
releases keep the covr 3 figures they had. covr 4 counts coverage more
strictly, so compare two figures only when the major versions in their
`covr_version` are the same. The `internal` release holds the raw covr objects
and shard databases of covr 3 as they were at the move. Nothing writes to it any
more.

## Determinism

en_US.UTF-8 locale, UTC, single-threaded, NOT_CRAN=true, all Suggests
installed best-effort, and a recorded RNG seed. covr runs a package's own
tests in subprocesses, so the seed set in the driving R session does not by
itself pin the coverage number; it is recorded for provenance, not as a
determinism guarantee. Every row in `coverage_summary` also records the
exact R, covr, and gcov versions, the locale, and the seed used to produce
it, so any coverage number can be traced back to the environment that made
it.

## Run

`Rscript scripts/update.R out/` processes one shard (packages that are new or
have a new release) against the prior database in `out/`, writing the updated
`coverage_summary`, `coverage_file`, and `coverage_function` tables plus any
raw covr objects under `out/raw/`. GitHub Actions runs shards on a schedule
inside `rocker/r2u:noble`. Each runner saves its part of the database on the
`internal-covr4` release every ten minutes and the raw-object tarballs at the
end of its run, and a last job merges the parts into the rolling `current`
release.

`data/requeue/requeue.tsv` lists package versions to measure again (package,
version, reason). Each collect leg measures up to `REQUEUE_PER_RUN` of them
per run, before its normal work, while the listed version is still the
current CRAN version and its raw covr object is missing from the shard's
bundle. A re-measure that succeeds replaces the stored rows and adds the
object to the bundle. One that fails leaves the stored rows as they were, and
the row is tried again on a later run, up to `REQUEUE_MAX_ATTEMPTS` failures.
A row drops out once its object is in the bundle, so the file needs no
editing. The run summary and `manifest.json` report how many rows were
queued, measured, failed and left.

`Rscript tests/testthat.R` runs the unit test suite.

## Coverage of R's own packages

`.github/workflows/base-r.yml` measures the 14 packages that ship with R:
base, compiler, datasets, graphics, grDevices, grid, methods, parallel,
splines, stats, stats4, tcltk, tools and utils. It runs once a week, and
measures only when the current R release (from r-hub) has not yet been measured
with the covr of the pinned PPM snapshot, so the same release is never
measured twice. It follows covr's article "Coverage of R itself":

1. Build R from its release source with gcov on and optimisation off.
2. Install covr into that R and instrument the base packages with
   `covr::instrument_base_r()`.
3. Run R's examples, then R's tests (what `make check-all` runs, without the
   examples), each counting into its own trace folder.
4. Collect with `covr::base_r_code_coverage()` and
   `covr::base_r_compiled_coverage()`, and split the result by package.

Each package gets one row in the same three tables as CRAN packages, named by
the package and R's version, with `catalogue` set to `r`. Everything that
counts CRAN packages leaves those rows out. The rows go on `internal-covr4` as
`cran-coverage-shard-base-r.db`, which only this workflow writes, and the
merge in `update.yml` folds it in last. The run's summary goes beside it as
`base-r-summary.md`.

- **The two figures.** `line_pct` is the share of the package's lines that R's
  tests ran, R code and compiled code together. `coverage_examples_pct` is the
  share R's examples ran.
- **Whose code is whose.** R code is split by its folder,
  `src/library/<package>/R`, and compiled code in `src/library/<package>/src`
  goes to that package. The interpreter and maths library (`src/main`,
  `src/nmath`, `src/appl`, `src/unix`) go to base. Compiled code no package
  folder owns (`src/modules`, `src/extra`, headers) is left out of every row
  and counted in the summary. R code no package owns stops the run.
- **R code joined into one file.** R's build joins tcltk's R files without
  saying where each begins, so covr sees one file. Its text is matched with
  R's sources, and each line is counted under its own file and line number. If
  the text doesn't match, the run stops and names the file.
- **Not measured.** covr does not instrument the functions R's checks inspect,
  functions whose body is a constant or only calls `UseMethod()`, and
  functions of base whose code can't be matched to its source.
  `functions_not_measured` counts them for each package. datasets has no
  functions, so it has nothing to measure.
- **Failures.** A failing check keeps the figures, and a package's other tests
  still run (`--no-stop-on-test-error`). A package gets
  `test_error` only when its own examples, or the tests in its own folder,
  failed, or its check stopped before running them. R's other failing tests are listed in the summary and blamed on no
  package. A package covr did not instrument gets `covr_error` and no figures.
- **Time limits.** The build, the examples, the tests and the collection each
  have a time limit. A step that reaches it publishes nothing, the run fails,
  and the shard on the release stays as it was.
- **A run that stops.** When the collection or the shard step fails, the run
  keeps what it had measured by then as the artifact `base-r-stopped`, for 90
  days: the two coverage objects, `info.rds`, `failures.rds` and `steps.tsv`.
  `base_r_rows()` in `scripts/base_r.R` splits them again, with `source_dir`
  set to R's unpacked source. A run has the artifact `base-r` only when its
  shard was made in full, and only that one can be published.

Run it by hand with `gh workflow run base-r.yml`. `-f force=true` measures
even when nothing has moved. `-f publish=false` measures and keeps the shard
and the summary only as the run's `base-r` artifact, for a look first.
`-f from_run=<run id>` then measures nothing and publishes that run's
artifact, so what is published is what was looked at. The
`publish` job waits for any `update.yml` run, and a newer one queued behind it
can cancel the wait. Then re-run that job alone (`gh run rerun <run> --job
<publish job id>`): it takes the shard from the artifact, which is kept 90
days.

## Feedback

Found a bug, a wrong number, or a missing package? Report it at [r-observatory/feedback](https://github.com/r-observatory/feedback/issues/new/choose). All feedback about R Observatory, the site, the data, and the pipelines, is tracked in one place.
