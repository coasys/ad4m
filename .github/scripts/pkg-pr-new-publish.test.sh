#!/usr/bin/env bash
# Tests for pkg-pr-new-publish.sh with a fake `pnpm` that fails as the service did in the
# issue's logs (a 500, then a 404 "no workflow"); no network, no waiting.
# Run: bash .github/scripts/pkg-pr-new-publish.test.sh
set -uo pipefail

SCRIPT="$(cd "$(dirname "$0")" && pwd)/pkg-pr-new-publish.sh"
FAILED=0
fail() { echo "  FAIL: $*"; FAILED=1; }
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT
mkdir -p "$TMP/bin"
# FAKE_FAIL_RUNS runs fail with FAKE_FAIL_TEXT; later runs pass.
cat > "$TMP/bin/pnpm" <<'EOS'
#!/usr/bin/env bash
n=$(($(cat "$TMP/calls" 2>/dev/null || echo 0) + 1))
echo "$n" > "$TMP/calls"
if [ "$n" -le "${FAKE_FAIL_RUNS:-0}" ]; then echo "$FAKE_FAIL_TEXT"; exit 1; fi
echo "published"
EOS
chmod +x "$TMP/bin/pnpm"
export TMP PATH="$TMP/bin:$PATH" PKG_PR_NEW_WAIT_S=0
# On CircleCI a non-interactive bash sources $BASH_ENV, which sets PATH again and puts the real
# pnpm ahead of the fake one.
unset BASH_ENV
SERVICE_FAIL=$'Server error (500). Retrying in 1s (attempt 1/3)...\nPublishing failed (404): There is no workflow defined for AlpEYbXZku'

run() { rm -f "$TMP/calls"; bash "$SCRIPT" 2>&1; }

out="$(FAKE_FAIL_RUNS=1 FAKE_FAIL_TEXT="$SERVICE_FAIL" run)" || fail "a service failure was not retried: $out"
[ "$(cat "$TMP/calls")" = 2 ] || fail "expected 2 runs, got $(cat "$TMP/calls")"

out="$(FAKE_FAIL_RUNS=99 FAKE_FAIL_TEXT="$SERVICE_FAIL" run)" && fail "a service that never recovers passed"
[ "$(cat "$TMP/calls")" = 3 ] || fail "expected 3 runs, got $(cat "$TMP/calls")"

out="$(FAKE_FAIL_RUNS=99 FAKE_FAIL_TEXT="Publishing failed (401): bad token" run)" && fail "another error passed"
[ "$(cat "$TMP/calls")" = 1 ] || fail "another error ran $(cat "$TMP/calls") times"

out="$(run)" || fail "a good publish failed: $out"
[ "$(cat "$TMP/calls")" = 1 ] || fail "a good publish ran $(cat "$TMP/calls") times"

[ "$FAILED" = 0 ] && echo "pkg-pr-new-publish.test.sh: all passed"
exit "$FAILED"
