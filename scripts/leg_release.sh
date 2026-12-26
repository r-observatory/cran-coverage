# How a collect leg takes its banked work from the internal release and puts it
# back. Sourced by the steps of collect.yml, which set INTERNAL_TAG, GH_REPO and
# SHARD_INDEX; tested by tests/testthat/test-leg-release.R.

SHARD_ASSET="cran-coverage-shard-${SHARD_INDEX}.db"

# with_retries <attempts> <seconds> <command...>: waits that long before the
# second attempt, twice as long before the third, and so on. Every leg asks the
# API at about the same time, when a run starts and when it ends.
with_retries() {
  local attempts=$1 pause=$2 n
  shift 2
  for ((n = 1; ; n++)); do
    if "$@"; then return 0; fi
    if [ "$n" -ge "$attempts" ]; then return 1; fi
    echo "attempt $n of $attempts failed: $1 ${2:-} ${3:-}; trying again in $((n * pause)) s" >&2
    sleep $((n * pause))
  done
}

# Rows in a shard database; 0 when it is missing or cannot be read.
db_rows() {
  Rscript -e 'source("scripts/export.R"); cat(summary_row_count(commandArgs(TRUE)[1]))' "$1" 2>/dev/null || echo 0
}

# fetch_shard_db <release json>: put this leg's shard database in
# out/cran-coverage.db and print its rows. Prints 0, and leaves no database,
# when the release lists none or it did not download whole in three attempts.
fetch_shard_db() {
  local want rows
  want=$(jq -r --arg a "$SHARD_ASSET" '.assets[] | select(.name == $a) | .size' <<<"$1")
  rows=0
  if [ -n "$want" ] && with_retries 3 30 download_shard_db "$want"; then
    rows=$(db_rows out/cran-coverage.db)
  fi
  if [ "$rows" -eq 0 ]; then rm -f out/cran-coverage.db; fi
  echo "$rows"
}

download_shard_db() {
  rm -f "out/$SHARD_ASSET"
  gh release download "$INTERNAL_TAG" --pattern "$SHARD_ASSET" --dir out >&2 || return 1
  if [ "$(wc -c < "out/$SHARD_ASSET")" -ne "$1" ]; then
    echo "$SHARD_ASSET downloaded short of its $1 bytes" >&2
    return 1
  fi
  mv -f "out/$SHARD_ASSET" out/cran-coverage.db
}

# has_prior_work <release json>: does the release hold a shard database or raw
# bundles of this leg's?
has_prior_work() {
  jq -e --arg db "$SHARD_ASSET" --arg raw "covr-raw-s${SHARD_INDEX}-" \
    'any(.assets[].name; . == $db or startswith($raw))' <<<"$1" >/dev/null
}

# canonical_lost <asset names>: has the public release had a cran-coverage.db
# that it lacks now? The manifest goes up only after the database.
canonical_lost() {
  ! grep -qx cran-coverage.db <<<"$1" && grep -qx manifest.json <<<"$1"
}

# publish_db [now]: put out/cran-coverage.db on the release, at most every
# PUBLISH_EVERY seconds unless told "now". At most that much progress can be
# lost, and each upload is three API calls while shards of packages without
# tests take seconds. Only this leg ever writes its shard database, so legs
# cannot clobber each other. It refuses a database with fewer rows than the
# PRIOR_ROWS the leg started from, so a damaged one never replaces banked work.
#
# gh deletes the old asset before it uploads the new one, so a failed upload
# leaves the release without this shard database: the next one is due in two
# minutes rather than ten. At the end ("now") there is no next one, so it is
# tried for a quarter of an hour. db_failed is 1 while the release lacks it.
PUBLISH_EVERY=600
publish_due=0
db_failed=0
publish_db() {
  local rows tries="3 30"
  if [ "${1:-}" = now ]; then tries="6 60"; elif [ "$SECONDS" -lt "$publish_due" ]; then return 0; fi
  publish_due=$((SECONDS + PUBLISH_EVERY))
  [ -f out/cran-coverage.db ] || return 0
  rows=$(db_rows out/cran-coverage.db)
  if [ "$rows" -eq 0 ] || [ "$rows" -lt "$PRIOR_ROWS" ]; then
    echo "refusing to publish shard DB: new rows ($rows) < prior rows ($PRIOR_ROWS); keeping the released shard"
    return 0
  fi
  # gh treats file#name as a display LABEL, not the asset filename, so copy to
  # the target name before upload.
  cp -f out/cran-coverage.db "out/$SHARD_ASSET"
  # shellcheck disable=SC2086  # two words: attempts and pause
  if with_retries $tries gh release upload "$INTERNAL_TAG" "out/$SHARD_ASSET" --clobber; then
    db_failed=0
  else
    db_failed=1
    publish_due=$((SECONDS + 120))
  fi
}

# upload_bundles <dir>: put every .tar.gz in <dir> on the release and delete
# each one that is up. Fails when some are left. They go in one command, as gh
# looks the release up once for each command. gh stops at the first that fails,
# so the ones already up are taken out before the next try: sending them again
# would first delete them.
upload_bundles() {
  local n files
  for n in 1 2 3; do
    files=("$1"/*.tar.gz)
    if [ ! -e "${files[0]}" ]; then return 0; fi
    if gh release upload "$INTERNAL_TAG" "${files[@]}" --clobber; then
      rm -f "${files[@]}"
      return 0
    fi
    if [ "$n" -lt 3 ]; then sleep $((n * 120)); fi
    drop_uploaded "${files[@]}"
  done
  files=("$1"/*.tar.gz)
  [ ! -e "${files[0]}" ]
}

# Delete the files whose exact content the release already holds.
drop_uploaded() {
  local listed f
  listed=$(gh api "repos/$GH_REPO/releases/tags/$INTERNAL_TAG" \
    --jq '.assets[] | select(.state == "uploaded") | "\(.name) \(.digest)"') || return 0
  for f in "$@"; do
    if grep -qxF "$(basename "$f") sha256:$(sha256sum < "$f" | cut -d' ' -f1)" <<<"$listed"; then rm -f "$f"; fi
  done
}
