#!/usr/bin/env bash
# Clones the commit of coasys/coasys-browser that browser.ref pins into a folder, unless the folder
# already holds a checkout (a web/package.json). The one place that reads the browser's repository:
# scripts/build-browser.sh and .github/actions/setup-build-browser/action.yml both call it.
#
#   scripts/fetch-browser.sh <folder> <commit>
set -euo pipefail

dir="${1:?usage: fetch-browser.sh <folder> <commit>}"
pin="${2:?usage: fetch-browser.sh <folder> <commit>}"
[ ! -f "$dir/web/package.json" ] || exit 0

echo "── fetch-browser: clone the Coasys browser at $pin into $dir"
mkdir -p "$dir"
git -C "$dir" init --quiet
git -C "$dir" fetch --quiet --depth 1 "${BROWSER_REPO:-https://github.com/coasys/coasys-browser.git}" "$pin"
git -C "$dir" checkout --quiet FETCH_HEAD
