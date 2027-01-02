#!/usr/bin/env bash
# Every workflow that measures names one image and one PPM snapshot, the pair
# test.yml tests on. Run from the repository root.
set -uo pipefail
cd "${1:-.github/workflows}" || exit 1
image='rocker/r2u:noble@sha256:[0-9a-f]{64}'
tested=$(awk '
  /^ +image: rocker/     { image = $2 }
  /^ +PPM_SNAPSHOT: "/ { gsub(/"/, "", $2); print image, $2 }' test.yml)
status=0
for f in update.yml base-r.yml compiled-by-examples.yml earliest-r.yml; do
  images=$(grep -oE "$image" "$f" | sort -u)
  snapshots=$(grep -oE '(PPM_SNAPSHOT|snapshot): "[0-9a-z-]+"' "$f" | grep -oE '"[^"]+"' | tr -d '"' | sort -u)
  if [ "$(printf '%s\n' "$images" | grep -c .)" -ne 1 ] || [ "$(printf '%s\n' "$snapshots" | grep -c .)" -ne 1 ]; then
    echo "::error::$f must name one image and one snapshot, and names '$images' with '$snapshots'"
    status=1
  elif ! printf '%s\n' "$tested" | grep -qxF "$images $snapshots"; then
    echo "::error::$f runs on '$images' with snapshot $snapshots, which test.yml does not test; move them together"
    status=1
  else
    echo "$f: $images with snapshot $snapshots, tested"
  fi
done
exit $status
