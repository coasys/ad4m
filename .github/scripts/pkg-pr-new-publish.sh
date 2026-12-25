#!/usr/bin/env bash
# Publish ./core, ./connect, ./connect-lib, ./identity-wasm and ./web-executor/npm (@coasys/ad4m-executor) to pkg.pr.new, and run the whole publish again when the service
# fails in the way that a new run fixes. Test: bash .github/scripts/pkg-pr-new-publish.test.sh
#
# pkg.pr.new answers some publishes with a 500. The CLI then retries inside its own run, and the
# retry gets "404 There is no workflow defined for <id>": the registration belongs to the first
# request. Only a new CLI run registers a new workflow. Any other error fails at once.
set -uo pipefail

ATTEMPTS="${PKG_PR_NEW_ATTEMPTS:-3}"
WAIT_S="${PKG_PR_NEW_WAIT_S:-20}"
out="$(mktemp)"
trap 'rm -f "$out"' EXIT

for ((try = 1; try <= ATTEMPTS; try++)); do
  pnpm dlx pkg-pr-new@0.0.88 publish --pnpm --commentWithSha ./core ./connect ./connect-lib ./identity-wasm ./web-executor/npm 2>&1 | tee "$out"
  status=${PIPESTATUS[0]}
  [ "$status" -eq 0 ] && exit 0
  if ! grep -q -e 'Server error (5[0-9][0-9])' -e 'There is no workflow defined' "$out"; then
    exit "$status"
  fi
  [ "$try" -lt "$ATTEMPTS" ] || break
  echo "pkg.pr.new failed on its side (attempt $try of $ATTEMPTS): publishing again in ${WAIT_S} s"
  sleep "$WAIT_S"
done
echo "pkg.pr.new still failed after $ATTEMPTS attempts" >&2
exit 1
