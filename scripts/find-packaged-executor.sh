#!/usr/bin/env bash
# Prints the ad4m-executor that electron-builder packaged under the build folder $1 (its
# dist-electron): Linux puts extraResources in <dir>/resources, macOS in
# <name>.app/Contents/Resources. Fails when there is none.
# Used by scripts/check-browser-build.sh; tested by scripts/find-packaged-executor.test.sh.

set -euo pipefail

dist="${1:?usage: find-packaged-executor.sh <dist-electron dir>}"
found="$(find "$dist" -type f -name ad4m-executor \( -path '*/resources/*' -o -path '*/Contents/Resources/*' \) | sort | head -n 1)"
[ -n "$found" ] || { echo "no ad4m-executor in the packaged app under $dist" >&2; exit 1; }
echo "$found"
