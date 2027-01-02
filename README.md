# cran-coverage

How much of each CRAN package's code its own tests run, measured with
[covr](https://covr.r-lib.org) in a fixed environment. The newest release of
every package is measured, and releases measured earlier stay. R's own packages
are measured too. The figures are in one SQLite database, `cran-coverage.db`
(about 180 MB, not compressed), on the rolling `current` release; the raw covr
objects are on a release of their own.

## Get the data

```sh
gh release download current --repo r-observatory/cran-coverage --pattern cran-coverage.db
```

```r
options(timeout = 600)  # R stops a download after 60 seconds otherwise
download.file(
  "https://github.com/r-observatory/cran-coverage/releases/download/current/cran-coverage.db",
  "cran-coverage.db", mode = "wb"
)
library(DBI)
con <- dbConnect(RSQLite::SQLite(), "cran-coverage.db")

# Every measured release of one package
dbGetQuery(con, "
  SELECT version, covr_status, line_pct, covr_version, r_version
  FROM coverage_summary
  WHERE package = 'jsonlite'
")

# Its functions the tests never reach
dbGetQuery(con, "
  SELECT version, file, label, lines_total
  FROM coverage_function
  WHERE package = 'jsonlite' AND lines_covered = 0
  ORDER BY lines_total DESC
")
dbDisconnect(con)
```

```python
import sqlite3
import urllib.request

urllib.request.urlretrieve(
    "https://github.com/r-observatory/cran-coverage/releases/download/current/cran-coverage.db",
    "cran-coverage.db",
)
con = sqlite3.connect("cran-coverage.db")
print(con.execute(
    "SELECT covr_status, COUNT(*) FROM coverage_summary GROUP BY covr_status"
).fetchall())
con.close()
```

For CRAN's data together with the other R Observatory sources, use
[r-observatory/data](https://github.com/r-observatory/data) or the site,
[observe.rstats.dev](https://observe.rstats.dev).

## What it stores

- `coverage_summary` - one row per package and version: line and expression
  coverage, by-type coverage (tests/examples/vignettes), compiled-code
  coverage, the environment fingerprint, and the run status. Key `package`,
  `version`.
- `coverage_file` - one row per file: `package`, `version`, `file`.
- `coverage_function` - one row per function, joinable to the analyzer's
  function records on (`file`, `label`): `package`, `version`, `file`, `label`.
- `data_dictionary` - what each table and column means.
- Raw covr objects, bundled by runner and package first letter as
  `covr-raw-s<runner>-<letter>.tar.gz` assets of the `internal-covr4` release.

The keys are what a row stands for; the three `coverage_` tables declare none.

## What to know before you use it

- `line_pct` of a CRAN package is the share its tests ran, the same figure as
  `coverage_tests_pct`. Examples and vignettes have columns of their own.
- Look at `covr_status` first. `no_tests` (about 14,000 rows) has no figure, and
  neither do `build_fail`, `covr_error` and `timeout`. Those are NULL, not 0, so an
  average leaves them out without saying so. `test_error` means a test failed, and
  the figure covers what ran.
- In the `test_error` rows of covr 3 (see below) compiled code was not counted. The
  three `compiled_` columns are NULL there, and `line_pct` and `expr_pct` are of the R
  code alone.
- `tests_passed` is 0 for every row that is not `ok`, a package without tests
  included.
- A package can have more than one version here. For CRAN as it is now, join on the
  package and its current version.
- Rows with `catalogue` set to `r` are R's own packages, once per release of R. Leave
  them out when you count CRAN.
- Eight columns are for R's own packages only, and NULL for CRAN's.
  `compiled_examples_covered` and `compiled_examples_pct` say how much of the compiled
  code R's examples ran, `compiled_either_covered` and `compiled_either_pct` how much
  the examples or the tests ran. All are out of `compiled_lines_total`, as
  `compiled_lines_covered` is, which stays what R's tests ran. `lines_examples_covered`
  and `lines_either_covered` say the same of the R code, out of `lines_total`. From 3.0.0
  on these two are there only for releases for which `compiled-by-examples.yml` has worked
  them out. `example_pages` and `example_pages_ok` are for releases before 3.0.0 alone.
- `covr_version` is NULL in the rows of R 0.49 to 2.15.3. covr can't run there, and
  counters in R's source counted the R code by covr's rules (see "The earliest releases
  of R" below).

## Updates

A run starts every 6 hours, at 00:00, 06:00, 12:00 and 18:00 UTC, measures what is
new on CRAN and replaces `cran-coverage.db` when it ends, after a few minutes on
most days and up to about 5 hours when there is a lot to measure. To see how fresh
the data is, read `generated_at` in
[manifest.json](https://github.com/r-observatory/cran-coverage/releases/download/current/manifest.json),
which also lists the rows per table and the size and sha256 of the database.

## covr 3 and covr 4

Every current release was measured again with covr 4 in December 2026. Older
releases keep the covr 3 figures they had. covr 4 counts differently, so
compare two figures only when the major versions in their `covr_version` are
the same. The `internal` release holds the raw covr objects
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
release. There an old file is deleted only when its replacement is whole on the
release, under the temporary name `incoming-<file>.<start of its sha256>.part`
(`scripts/publish.R`). A run that stops before it has renamed the replacement
fails, and the next run renames it before it merges.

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
splines, stats, stats4, tcltk, tools and utils. It measures one release of R in
each run: the current one, or by hand any release from 3.0.0 on. covr 4 asks for
R 4.1.0, so for a release before that the run adapts it (see "Releases before
4.1.0" below). R 0.49 to 2.15.3, where covr can't run at all, have a workflow of
their own (see "The earliest releases of R" below).

Once a week it looks at the current release (from r-hub), and measures it only
when it has not been measured with the covr of the pinned PPM snapshot. So a new
release of R is measured by itself, and the current one again when covr moves.
Earlier releases are measured when someone asks, and keep the figures of the
covr they were measured with. Each row names its covr.

A run follows covr's article "Coverage of R itself":

1. Build R from its release source with gcov on and optimisation off.
2. Install covr into that R and instrument the base packages with
   `covr::instrument_base_r()`.
3. Run R's examples, then R's tests (what `make check-all` runs, without the
   examples), each counting into its own trace folder.
4. Collect with `covr::base_r_code_coverage()` and
   `covr::base_r_compiled_coverage()`, and split the result by package.

Each package gets one row in the same three tables as CRAN packages, named by
the package and R's version, with `catalogue` set to `r`. Everything that
counts CRAN packages leaves those rows out.

Each release of R from 3.0.0 on has three files of its own on `internal-covr4`. This
workflow makes them. `compiled-by-examples.yml` (below) can add four figures to the
first, and nothing else writes them. For R 4.5.3 they are:

- `cran-coverage-shard-base-r-4.5.3.db`: the 14 rows, with their files and
  functions. The merge in `update.yml` takes every shard, and these come after
  CRAN's.
- `base-r-summary-4.5.3.md`: the run's summary.
- `base-r-raw-4.5.3.tar.gz`: what the rows were made of, about 25 MB. It holds
  the coverage objects of R's examples and of R's tests, `info.rds` (what covr
  instrumented), `failures.rds` (R's failing checks), `steps.tsv` (each step's
  time and exit code) and the summary. `base_r_rows()` in `scripts/base_r.R`
  can split them by package again without measuring for hours. Runs before
  23 December 2026 kept the coverage objects and the summary only, so theirs
  hold no more.

The version in these names is read from the shard's rows, not from what the run
was asked for. A shard with rows of two releases, with a package missing or with
a CRAN package in it is refused, and nothing is put on the release. So a run can
only replace the files of the release it measured.

- **The two figures.** `line_pct` is the share of the package's lines that R's
  tests ran, R code and compiled code together. `coverage_examples_pct` is the
  share R's examples ran.
- **Compiled code by itself.** `compiled_line_pct` is what R's tests ran of it,
  `compiled_examples_pct` what R's examples ran and `compiled_either_pct` what either
  of them ran, where a line that both ran counts once. All three are shares of the
  same lines, `compiled_lines_total`.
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
  still run (`--no-stop-on-test-error`, which R has since 3.4.0: before that, the
  tests after a package's first failing one don't run). A package gets
  `test_error` only when its own examples, or the tests in its own folder,
  failed, or its check stopped before running them. R's other failing tests are listed in the summary and blamed on no
  package. A package covr did not instrument gets `covr_error` and no figures.
- **Changes to R's source.** The older releases need up to three changes before
  they are built, and `base_r_prepare_source()` makes them. Only the last is in
  code that is measured. If the text to change isn't there just as often as
  expected, or is there in a release that shouldn't have it, the run stops before
  the build.
  - R 3.2.0, 3.2.1 and 3.3.0 to 4.2.3 refuse libcurl 8, which the image has, in one
    line of `configure`; that line now accepts it. Before 3.2.0 R asks nothing of
    libcurl, and 3.2.2 to 3.2.5 accept it as they are.
  - R up to 4.3.2 writes out the command that checks R's own packages in
    `tests/Makefile.common`, in one line up to 3.0.3 and in two from 3.1.0 on. They
    now take it from the make variable `R3`, as R 4.3.3 does, so that
    `--no-stop-on-test-error` reaches it.
  - R 3.5.0 to 4.2.1 stop in stats' test of `nlm()` on the Ubuntu the image has,
    over one estimate that is off by more than 2e-5; the test now allows 1e-4, as
    R 4.2.2 does.
  - The parser of R 3.1.0 doesn't clear a table between two files, so
    `getParseData()` gives wrong parents for some code. covr finds the code inside
    `if` and loops by them, and without the change it misses a fifth of the lines of
    R code. The parser (`src/main/gram.c`, part of base) now clears the table, as in
    R 3.1.1, on a line that is there already, so the number of lines stays.
- **Time limits.** The build, the instrumenting, the examples, the tests and the
  collection each have a time limit. When a step reaches it, nothing is
  published, the run fails, and the shard on the release stays as it was. Unless
  that step is the collection, only the logs are kept.
- **A run that stops.** When the collection or the shard step fails, the run
  keeps what it had measured by then as the artifact `base-r-stopped`, for 90
  days: up to five files, the two coverage objects, `info.rds`, `failures.rds`
  and `steps.tsv`. `base_r_rows()` splits them again, with `source_dir` set to
  R's unpacked source. A run has the artifact `base-r` only when its shard was
  made in full, and only that one can be published.

Run it by hand with `gh workflow run base-r.yml`, which does what the weekly run
does. Its inputs:

- `-f r_version=4.5.3` measures that release. It must be 3.0.0 or later and not
  newer than the current one. If its shard is on the release and of the covr in
  use, the run ends there.
- `-f force=true` measures even then.
- `-f publish=false` puts nothing on the release. The shard, the
  summary and what the rows were made of stay as the run's `base-r` artifact for
  90 days, for a look first.
- `-f from_run=<run id>` measures nothing and publishes that run's artifact, so
  what is published is what was looked at. Leave `r_version` out: the artifact
  says which release of R it is. An `r_version` doesn't change what is published,
  but one out of range still makes the run end as failed.

To add an earlier release, measure it, compare it with the next newer one that
has been measured, and publish it when each large difference has a known cause.
The comparison needs the packages DBI and RSQLite.

```
gh workflow run base-r.yml -f r_version=4.5.3 -f publish=false
gh run download <run id> -n base-r -D r-4.5.3
gh release download internal-covr4 -p cran-coverage-shard-base-r-4.6.2.db
Rscript scripts/compare_base_r.R r-4.5.3/cran-coverage.db cran-coverage-shard-base-r-4.6.2.db
gh workflow run base-r.yml -f from_run=<run id>
```

The comparison is a table of the 14 packages in both releases. For each package
whose share moved by 2 points or more, that has a share in only one of them, or
that didn't end `ok`, it lists the files and functions that moved the share most,
and the files that only one of the two has. Each has its effect in points of the
package's share, so new code that no test runs is listed too. The points of all
files and of compiled code add up to the change by R's tests.

R's tests include the checks of the recommended packages R ships with, so a newer
version of one of those can move a figure when R's own code has not changed.

The `publish` job waits for any `update.yml` run, and a newer one queued behind it
can cancel the wait. Then re-run that job alone (`gh run rerun --job <publish job
id>`): it takes the shard from the artifact. The figures reach the public database
with the next `update.yml` run.

### What the examples ran, for releases measured earlier

`compiled_examples_covered`, `compiled_examples_pct`, `compiled_either_covered` and
`compiled_either_pct` are worked out by `base_r_compiled_by_examples()` in
`scripts/base_r.R`. Shards made before that function was there lack them, as do those
of the 60 releases first measured, 3.0.0 to 4.6.2. For such shards,
`compiled-by-examples.yml` works them out from the raw file of each run, without
measuring again. It is started by hand:

- `gh workflow run compiled-by-examples.yml` prints the figures and changes nothing.
  Each release's are also kept for 90 days as an artifact of the run.
- `-f publish=true` writes them into the shards on `internal-covr4`. They reach the
  public database with the next `update.yml` run.
- `-f releases="4.5.3 4.6.2"` reads only those. Without it, every release with a raw
  file is read.

With `-f code="R code"` the same workflow works out `lines_examples_covered` and
`lines_either_covered`, which `base-r.yml` leaves empty for every release. It also takes
the release's source from CRAN, to tell the files of R code apart.

The raw file must give exactly the lines of compiled code, and the lines R's tests ran,
that the release's shard has. For R code every other figure that is made of it must be
as the shard has it: lines, expressions and shares, of both kinds of code. A shard that already has other figures in these columns is
not overwritten. In both cases that release stops, its shard stays as it was, and the
others go on.

Like that of `base-r.yml`, the `publish` job waits for any `update.yml` run, and a newer
one queued behind it can cancel the wait. Then re-run that job alone
(`gh run rerun --job <publish job id>`): it takes the figures from the run's artifacts.

Only these columns are written. If any other column of a row were to change, the shard
would stay as it was.

The first upload that fails ends the job, since `gh` deletes the old shard before it
uploads the new one. The run's log and summary then name the shard that may be missing
and the releases not written back, with the commands to put the one back from the run's
artifact and to try the others again. The public database keeps its rows meanwhile.
A shard that has its figures already is not sent again.

### Releases before 4.1.0

These are measured with the same version of covr as all others, adapted by
`scripts/covr_for_older_r.R`. What covr counts doesn't change: which lines there
are, and which of them ran, is worked out by covr's own code. From R 4.1.0 on
nothing here applies.

- **covr's packages.** covr needs a few other packages. Each is taken from CRAN as
  it was on a day when it still allowed that release of R, from Posit's dated
  copies (`CRAN_COPIES`). Where none does, the one that asks for the least is
  taken, and what it asks of R is lifted. The run stops when a copy can't be read,
  or lacks a package that an older copy has.
- **Stand-ins for packages.** cli and rlang don't run before R 3.2.0, and digest and
  yaml don't before 3.1.0. covr uses them for messages and for things that R's own
  coverage doesn't need, so small packages of the same names take their place.
- **covr itself.** It no longer asks for R 4.1.0, nor for httr2 and curl, which only
  its uploads use. `scripts/older_r.R` gives it the functions that base R did not
  have yet. It adds lines to the loader script of base, and now also knows the words
  that script had up to R 4.0.0. Its C code gets two macros that R has since 3.0.3
  and 3.3.0. Before 3.1.0 R copies a function that is put in a list, and covr has to
  change the function itself, so two places do without a list. If a line to change
  isn't there exactly once, the run stops and names the file.
- **Building R.** Before 4.0.0 the C and Fortran compilers are told to read the code
  as compilers did then (`-std=gnu99 -fcommon`, and `-std=legacy
  -fallow-argument-mismatch`), since today's stop at it. Their warnings are off. R's
  `configure` also gets two things that it finds by itself in later releases: the
  flags for newer Fortran (`FCFLAGS`), which it takes from `FFLAGS` since 3.6.0, and
  where Tcl and Tk are. Up to 3.6.0 it looks for those in `/usr/lib64`, where Ubuntu
  doesn't have them, and leaves out tcltk.
- **Time zone.** R's tests run in Vienna's time zone. In UTC, the container's, one
  test stops all of `reg-tests-1d.R` in R 3.4.0 to 4.0.5. From R 4.1.0 on that test
  names Vienna's zone itself.
- **A test that fails in R 3.0.** Up to R 3.1, R reads on at the wrong place in a file
  after its child processes end. So `multicore2`, a test of parallel, ends with an
  error in 3.0.x, after its last line, and parallel gets `test_error`. Its figures
  lose nothing by it: to R CMD check parallel has one test file, `Master.R`, which
  runs the others itself and goes on after one that fails.

### The earliest releases of R

`.github/workflows/earliest-r.yml` measures R 0.49 to 2.15.3: the 88 releases in
R's own list, as r-hub has it, and 0.60.1, which that list lacks. covr can't run in
them. So counters in R's source count their R code, by covr's rules, and gcov counts
their compiled code. `covr_version` is empty in these rows, and that tells them from
covr's own. The workflow runs by hand only, as these releases don't change.

Each package with code gets a row per release, with `catalogue` set to `r` and under
the name it had then. ctest, eda, lqs, mle, modreg, mva, nls, stepfun and ts are such
names. datasets has no code and no row. The columns are those of R 3.0.0 and later, with
these differences:

- `functions_not_measured` is empty.
- R 0.49 to 0.62 came without tests. Their figures for tests are empty, and they have
  no rows in `coverage_file` and `coverage_function`, which say what tests ran.
- `lines_examples_covered` and `lines_either_covered` say how much of the R code R's
  examples ran, and how much the examples or the tests. `base-r.yml` leaves them empty.

How the R code is counted:

- **Two builds.** Each release is built twice. One build has gcov, the other has
  counters in the source of R's own R code. So neither changes the figures of the other.
- **The counters.** `scripts/r_code_run.R` reads the old source with today's R. covr's
  own code says which expressions get a counter, and each gets one in its own line, so no
  line moves. The counter is a small function in C that is added to that R
  (`scripts/r_code_counter.c`). Afterwards covr's own code makes lines, files and
  functions of the counts. covr leaves out some functions of R 3.0.0, since R's tests look
  at their code. They are left out here too.
- **What covr doesn't see.** covr puts its counters into an R that is already built.
  By then the package methods has copied some of its functions, and covr doesn't see the
  copies run. Counters in the source do. In R 3.0.0 the tests run 54.7 % of the lines of
  methods counted this way, and 51.5 % by covr. For the R code of all packages it is
  54.7 % and 54.2 %. Nothing is changed to hide that.
- **Tests that look at R's own code.** Two of them stop at the counters. `primitives.R`
  compares the list of R's primitives with the one in its source, and is told of the
  counter. In 2.13.0 to 2.15.3 compiler's `basics.R` compares functions of stats with
  their compiled form, and is given them without counters. No line is left out for it.
  The summary names every other test that fails in the build with counters alone, such as
  `primitive-funs.R` up to 2.3.1. It runs to its end, and prints the counter's name too.

How a release is measured:

- **The system.** All are built and run in Debian 5 of 2009, for 64 bits, with gcc
  4.3, without optimisation and without a network. The image is made once, by
  `scripts/earliest_r_image.sh`, and kept on `internal-covr4` as
  `earliest-r-image.tar.zst`, with the list of its packages. Its sha256 is in
  `scripts/config.R`, and the measuring takes no other image.
- **The steps.** `scripts/earliest_r.sh` builds the release, starts R once, runs its
  examples, then its tests, and keeps the counts after each. A process that
  crashes or is killed leaves no counts of compiled code. Those of R code stay.
- **Memory.** R before 1.2.0 gets a fixed amount of memory when it starts. When that is
  full, R clears it, and its C code of that time can lose an object that it still needs.
  So its examples and tests ended early by chance. These releases now start with so much
  memory (10 million cells and 500 MB) that they hardly ever clear it. The makefiles of
  0.50 to 0.62.4 gave the examples 4 or 6 MB, and no longer do.
- **Examples.** R runs all examples of a package in one go, and an error ends it. Then
  each help page of that package is run by itself, and the row says how many there
  were (`example_pages`) and how many ended well (`example_pages_ok`). R 0.49 to
  0.62.4 run the examples of base's help pages alone.
- **Tests.** From 2.0.0 on they are R's own and the checks of the recommended
  packages in its archive, as for R 3.0.0 and later. Before that they are R's own
  alone. R 0.49 to 0.62 came without tests, and their figures for tests are empty. The
  archive of 0.62 also lacks the two files by which R joins its examples. Those of
  0.62.1 do it for 0.62's own help pages.
- **A test that is run only in part.** In 0.90 and 0.90.1 R leaves out a large part of
  its test `no-segfault`, and the exit code is 0: it calls each function with nothing,
  with `NULL` and the like, and `read.fwf(NULL, NULL)` starts a Perl script without a
  file, which reads nearly all of the rest of the test as its own input. So the functions
  of base that come after it in the alphabet, and those of all other packages, are not
  called. R 0.99 leaves `read.fwf` out of this test. This is part of the reason why the
  share by tests is lower before 0.99. R writes out each line of a test that it reads. So
  a run knows such a test when its last line is missing there, or 50 lines in a row. The
  summary names it.
- **The checks of R's own packages**, such as those in `src/library/stats/tests`. From
  3.0.0 on they are among the tests, for all code. From 2.0.0 to 2.15.3 they are for the
  R code, and the compiled code is measured without them. They would add 1.5 points
  to its share by tests in 2.0.0, 0.5 in 2.9.2 and 0.4 in 2.15.3. `line_pct` and
  `expr_pct`, which are of both kinds of code, have them for the R code alone. A check
  that fails is in that package's row, like a failed test.
- **Whose code is whose.** As for the later releases, with the folders that R had
  then: `src/math`, `src/applc`, `src/appl.c` and `src/graphics` go to base as well.
  Up to 0.61.3 R came with the same code in Fortran and in C. Only the C was
  compiled, and only it is counted. In 19 releases gcov names some lines that bison or
  yacc wrote after a file that isn't in R's archive, such as `y.tab.c`; these lines, at
  most 0.4 % of a release's, are left out.
- **Changes to R's source.** `scripts/earliest_r_source.pl` has all of them, each with
  its releases and the reason. They let old code be built and run by gcc 4.3, Perl
  5.10 and a 64-bit system, or give R more memory, and mend nothing of R itself. So
  R 0.49 is measured with a PostScript device, in which its examples draw, that never
  starts. No change adds or takes away a line that gcov counts. If a text to change isn't
  there just as often as expected, the release stops before the build.
- **What stops a run.** For each of the two builds: a release whose R did no more than
  start; a package of which neither examples nor tests ran a line, unless
  `EARLIEST_R_NOT_RUN` in `scripts/config.R` has it with the reason; and a step that its
  time limit ended. So do counts that are cut off or lack R's main folder, `src/main`. For
  the R code also a package without any counts, and one of which more than 1 % of the
  lines with a counter are not in the count, or the other way round. methods drops or
  replaces some functions while it is built, and these are listed in
  `EARLIEST_R_ONLY_IN_SOURCE`. And a
  release that isn't one of the 89, or a row of R 3.0.0 or later, which would take the
  place of one of `base-r.yml`.
- **The check.** With all 89, R 3.0.0 is measured this way too. The shares of its
  compiled code must be within 1.5 points of its published ones, all packages together.
  Those of its R code must be within 1 point of covr's, by examples and by tests, each
  package within 2, and methods within 4, for the reason above. Nothing is published
  until all of them are compared. R 3.0.0's rows are not published.

All these releases share one shard, `cran-coverage-shard-earliest-r.db`, as a
release on GitHub holds 1,000 files at most. What the rows were made of is in a file
per release, `earliest-r-raw-<release>.tar.gz`, with gcov's counts for every line, and
in its folder `r-code` the same for the R code. `earliest-r-summary.md` is the table of
all releases. All are on `internal-covr4`.

```
gh workflow run earliest-r.yml
gh run download <run id> -n earliest-r -D earliest-r
gh workflow run earliest-r.yml -f from_run=<run id> -f publish=true
```

The first line measures all 89 and R 3.0.0, and publishes nothing. `-f releases="1.0
2.15.3"` measures only these. The last line publishes what that run measured, and
measures nothing. Look at `earliest-r-summary.md` in between. For the R code and for the
compiled code it has a table of all releases, one per package, and each change from a
release to the next of 3 points or more, or 8 for a package. It also names the tests of
R and the checks of packages that failed, which no row has. `-f build_image=true` makes
the image anew. Its sum has to go into `scripts/config.R` before that run can be
published.

The compiled code of R 1.2.0 and later is not measured again. Its counts are taken from
the raw files on `internal-covr4`, so its figures stay as they are, unless there is a new
image. Before 1.2.0 it is measured with the R code, and its figures can change a little
each time. A release with a share of its compiled code that moves by 2 points or more is
named at the top of the summary, with the words that accept it, and publishing stops
without them:

```
gh workflow run earliest-r.yml -f from_run=<run id> -f publish=true -f accept_changes="0.90=39.1 1.0:examples=61.8"
```

This accepts the share by tests of 0.90 if it is now 39.1 %, or within half a point of it,
and that by examples of 1.0. `either` is the third share. All other shares of these
releases stay under the same rule. From 1.2.0 on any change of these figures has to be
accepted like this, also a smaller one. Once one share of such a release is accepted, its
other two may move by less than 2 points unasked, so look at all three in the summary.

Only runs on `main` publish. What they publish is from a run of this workflow on `main`
that ended well and measured R 3.0.0 too, so add it to single releases:
`-f releases="1.0 3.0.0"`. Publishing also stops when the shard would then hold releases
measured in two images, when it has rows of a newer run for a release of this one, and
when this run lacks a package that the shard has for that release. It stops too when a row
lacks a figure that every row has, or a package its files or functions. A release that
the run didn't measure keeps its rows.

Like that of `base-r.yml`, the `publish` job waits for any `update.yml` run, and a newer
one queued behind it can cancel the wait. Then give the last line again. It sends only
what the release doesn't have yet, so the same run can be published more than once. The
rows reach the public database with the next `update.yml` run.

`gh` deletes an old file before it uploads the new one. When the upload of the shard
fails or is cut off, the run keeps the shard with all its releases for 90 days, and its
log and summary have the commands that put it back. Until then the public database keeps
its rows, and no other run makes a new shard from a few releases alone.

## Feedback

Found a bug, a wrong number, or a missing package? Report it at [r-observatory/feedback](https://github.com/r-observatory/feedback/issues/new/choose). All feedback about R Observatory, the site, the data, and the pipelines, is tracked in one place.
