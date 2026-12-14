#!/usr/bin/env bash
# Does recompute.yml need another run? Reads what each leg reported
# (<reports_dir>/*/leg-report.json, from collect.yml) and prints one word:
#   go     work is left, or a leg did not report and may have some
#   done   every leg reported and none has anything left
#   stuck  work may be left but no leg measured anything, so another run would
#          do no better. Exits 1, so the chain of runs stops in red.
#
# Usage: next_run.sh <reports_dir> <number of legs>
set -uo pipefail
shopt -s nullglob
dir=$1
legs=$2
files=("$dir"/*/leg-report.json)
reported=${#files[@]}
processed=0
remaining=0
if [ "$reported" -gt 0 ]; then
  processed=$(jq -s 'map(.processed) | add' "${files[@]}") || exit 2
  remaining=$(jq -s 'map(.remaining) | add' "${files[@]}") || exit 2
fi
echo "$reported of $legs legs reported: $processed measured, $remaining left" >&2
if [ "$reported" -eq "$legs" ] && [ "$remaining" -eq 0 ]; then
  echo done
elif [ "$processed" -gt 0 ]; then
  echo go
else
  echo stuck
  exit 1
fi
