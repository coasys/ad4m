#!/usr/bin/env bash
# The rust-executor tests that depend on wall-clock time, from their one list
# (.config/timing-tests.txt): the nightly job rust-tests-timing runs exactly them, and
# rust-tests runs every other test.
#
#   timing-tests.sh filter   the nextest filterset that selects the listed tests;
#                            rust-tests runs `not (<filter>)`, so every test runs in
#                            one of the two jobs
#   timing-tests.sh skip     the libtest arguments that skip them, one per line:
#                            --exact, then --skip <name> for each
#
# A name that no longer names a test selects nothing: its test, if renamed, runs in
# rust-tests. TIMING_TESTS=<file> reads another list.

set -euo pipefail

LIST="${TIMING_TESTS:-$(cd "$(dirname "$0")/../.." && pwd)/.config/timing-tests.txt}"

die() { echo "timing-tests.sh: $*" >&2; exit 2; }

# The listed names, without comments and blank lines.
names() {
  [ -r "$LIST" ] || die "cannot read $LIST"
  local out
  out="$(sed -e 's/#.*//' -e 's/^[[:space:]]*//' -e 's/[[:space:]]*$//' "$LIST" | grep -v '^$' || true)"
  [ -n "$out" ] || die "$LIST lists no test"
  if grep -qvE '^[A-Za-z_][A-Za-z0-9_]*(::[A-Za-z_][A-Za-z0-9_]*)+$' <<<"$out"; then
    die "$LIST: not a test path: $(grep -vE '^[A-Za-z_][A-Za-z0-9_]*(::[A-Za-z_][A-Za-z0-9_]*)+$' <<<"$out" | head -1)"
  fi
  printf '%s\n' "$out"
}

case "${1:-}" in
  filter) names | sed 's/.*/test(=&)/' | paste -sd'|' - ;;
  skip) echo --exact; names | sed 's/^/--skip\n/' ;;
  *) die "usage: timing-tests.sh filter | skip" ;;
esac
