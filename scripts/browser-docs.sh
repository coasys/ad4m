#!/usr/bin/env bash
# What an agent has to know to write a view for the Coasys browser: rust-executor/src/mcp/docs/browser.md,
# served by the MCP tool get_documentation (topics `views` and `components`). The browser makes these texts
# out of its own descriptions (its scripts/agent-docs.mjs), so they are never written here: this script
# runs that one at the commit browser.ref pins. The first line of the file names the commit.
#
#   scripts/browser-docs.sh            writes the file. Run it whenever browser.ref moves
#   scripts/browser-docs.sh --check    exit 1 when the file is not what the pinned browser says
#
# It needs Node 22.18 or later and git, and installs nothing.
#
# Environment:
#   BROWSER_DIR   a checkout of the browser at the pinned commit, without changes (default: a clone of
#                 that commit in a temporary folder, by scripts/fetch-browser.sh)
#   BROWSER_REPO  where scripts/fetch-browser.sh clones from
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
docs="$root/rust-executor/src/mcp/docs/browser.md"

fail() {
  echo "browser-docs: $*" >&2
  exit 1
}

check=
case "${1:-}" in
  "") ;;
  --check) check=1 ;;
  *) fail "usage: browser-docs.sh [--check]" ;;
esac

pin="$(tr -d '[:space:]' <"$root/browser.ref")"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
browser="${BROWSER_DIR:-$tmp/browser}"
"$root/scripts/fetch-browser.sh" "$browser" "$pin" >&2
[ -f "$browser/scripts/agent-docs.mjs" ] ||
  fail "the browser at $pin (browser.ref) has no scripts/agent-docs.mjs: move browser.ref to a commit that has it"

node "$browser/scripts/agent-docs.mjs" "$tmp/browser.md"
# The name of the commit, as the browser's script saw it: another commit, or changes that are not
# committed, make another line.
head -n 1 "$tmp/browser.md" | grep -qE "coasys-browser@$pin\b[^-]" ||
  fail "$browser is not the commit of browser.ref ($pin) without changes: $(head -n 1 "$tmp/browser.md")"

if [ -z "$check" ]; then
  cp "$tmp/browser.md" "$docs"
  echo "browser-docs: wrote ${docs#"$root"/} from coasys-browser@$pin"
elif cmp -s "$tmp/browser.md" "$docs"; then
  echo "browser-docs: ${docs#"$root"/} is what coasys-browser@$pin says"
else
  diff -u "$docs" "$tmp/browser.md" | head -n 40 >&2 || true
  fail "${docs#"$root"/} is not what the browser of browser.ref ($pin) says: run scripts/browser-docs.sh and commit it"
fi
