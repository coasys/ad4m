#!/usr/bin/env bash
# Takes the documents for agents that another job made (scripts/browser-docs.sh) into this checkout, as
# data. That job runs the code of a browser commit nobody here has reviewed yet, so nothing it hands on
# is trusted: this script runs nothing of the browser. It copies one plain text file, when that is all
# there is and it is made of the commit browser.ref names, over rust-executor/src/mcp/docs/browser.md.
#
#   scripts/take-browser-docs.sh <folder>     the folder holds browser.md and nothing else
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
docs="$root/rust-executor/src/mcp/docs/browser.md"
from="${1:?usage: take-browser-docs.sh <folder>}"
# Three times what it has today.
most=262144

fail() {
  echo "take-browser-docs: $*" >&2
  exit 1
}

pin="$(tr -d '[:space:]' <"$root/browser.ref")"
[[ "$pin" =~ ^[0-9a-f]{40}$ ]] || fail "browser.ref does not hold a commit hash"

[ "$(find "$from" -mindepth 1 -printf x | wc -c)" = 1 ] || fail "$from does not hold one file and nothing else"
file="$from/browser.md"
{ [ -f "$file" ] && [ ! -L "$file" ]; } || fail "$from holds no plain file browser.md"
size="$(stat -c %s "$file")"
[ "$size" -le "$most" ] || fail "browser.md has $size bytes, and $most is the most"
# Text: UTF-8, and no control characters but the ends of lines.
iconv -f UTF-8 -t UTF-8 "$file" >/dev/null 2>&1 || fail "browser.md is not UTF-8"
if [ "$(LC_ALL=C tr -d '\n\040-\377' <"$file" | wc -c)" != 0 ]; then fail "browser.md has control characters"; fi
line="<!-- Made by scripts/agent-docs.mjs of coasys/coasys-browser@$pin. Do not change it by hand. -->"
[ "$(head -n 1 "$file")" = "$line" ] || fail "the first line of browser.md does not name $pin, the commit of browser.ref"

install -m 644 "$file" "$docs"
echo "take-browser-docs: ${docs#"$root"/} is from coasys-browser@$pin"
