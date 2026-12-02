#!/usr/bin/env bash
# Tests for the `free_disk` command in .circleci/config.yml (#2021). The step runs before
# checkout, so this test extracts its `command: |` block from the config and runs it with a
# fake `df` (free space comes from what is still on disk) in a scratch home and workdir.
# No network, about a second. Run: bash scripts/ci-free-disk.test.sh
set -uo pipefail

CONFIG="$(cd "$(dirname "$0")/.." && pwd)/.circleci/config.yml"
FAILED=0
fail() { echo "  FAIL: $*"; FAILED=1; }

STEP="$(awk '
    /^  free_disk:/ { in_cmd = 1; next }
    in_cmd && !in_body && /^ *command: \|$/ { in_body = 1; next }
    in_body {
        if ($0 ~ /^[[:space:]]*$/) { print ""; next }
        match($0, /^ */)
        if (!indent) indent = RLENGTH
        if (RLENGTH < indent) exit
        print substr($0, indent + 1)
    }
' "$CONFIG")"
if [ -z "$STEP" ] || ! grep -q 'free_disk: ERROR' <<<"$STEP"; then
    echo "FAIL: could not extract the free_disk command from $CONFIG"
    exit 1
fi

# Under $HOME, not /tmp: a runner's /tmp can be mounted noexec, and then bash skips the fakes
# below and runs the real df.
TMP="$(mktemp -d "$HOME/.ci-free-disk-test.XXXXXX")"
trap 'rm -rf "$TMP"' EXIT
mkdir -p "$TMP/bin"
# Fake df: FAKE_BASE_GB free, plus 20 GB once the artifacts dir is gone and 30 GB once target/ is.
cat > "$TMP/bin/df" <<'EOS'
#!/usr/bin/env bash
free=$FAKE_BASE_GB
[ -e "$HOME/.cache/ad4m-ci/coasys-spaces/artifacts" ] || free=$((free + 20))
[ -e "$FAKE_WORKDIR/target" ] || free=$((free + 30))
echo "Filesystem 1K-blocks Used Available Use% Mounted on"
echo "fake 999999999 1 $((free * 1048576)) 1% /"
EOS
chmod +x "$TMP/bin/df"
if [ "$(PATH="$TMP/bin:$PATH" command -v df)" != "$TMP/bin/df" ]; then
    echo "FAIL: the fake df in $TMP/bin does not run here (a noexec mount?)"
    exit 1
fi

# A fresh home and workdir. $1 = age of the artifacts: old or new.
setup() {
    rm -rf "$TMP/home" "$TMP/work"
    export HOME="$TMP/home" FAKE_WORKDIR="$TMP/work"
    mkdir -p "$HOME/.cache/ad4m-ci/coasys-spaces/artifacts" "$HOME/.cache/ad4m-ci/coasys-spaces/we" \
        "$HOME/.local/state/ad4m-ci" "$TMP/work/target"
    echo x > "$HOME/.cache/ad4m-ci/coasys-spaces/artifacts/shot.png"
    echo x > "$HOME/.cache/ad4m-ci/coasys-spaces/we/keep"
    echo x > "$HOME/.local/state/ad4m-ci/last-success"
    echo x > "$TMP/work/target/obj"
    echo '[package]' > "$TMP/work/Cargo.toml"
    # Everything is old except what a case touches.
    find "$HOME" "$TMP/work" -exec touch -d '3 hours ago' {} +
    [ "$1" = new ] && touch "$HOME/.cache/ad4m-ci/coasys-spaces/artifacts/shot.png"
    return 0
}
# Sets OUT and RC in this shell. $1 = the fake free GB; more args are env settings.
run() {
    local base="$1"; shift
    OUT="$(cd "$TMP/work" && env FAKE_BASE_GB="$base" "$@" PATH="$TMP/bin:$PATH" bash -eo pipefail -c "$STEP" 2>&1)"
    RC=$?
}

echo "enough space: nothing is removed"
setup old; run 50
[ "$RC" = 0 ] || fail "failed with enough space: $OUT"
[ -e "$HOME/.cache/ad4m-ci/coasys-spaces/artifacts" ] && [ -d "$TMP/work/target" ] || fail "removed something with enough space"

echo "low space: old artifacts go, then it passes; caches and state stay"
setup old; run 5
[ "$RC" = 0 ] || fail "did not pass after freeing artifacts: $OUT"
[ ! -e "$HOME/.cache/ad4m-ci/coasys-spaces/artifacts" ] || fail "old artifacts stayed"
[ -d "$TMP/work/target" ] || fail "removed target/ although the artifacts were enough"
[ -e "$HOME/.cache/ad4m-ci/coasys-spaces/we/keep" ] && [ -e "$HOME/.local/state/ad4m-ci/last-success" ] || fail "removed a cache or state"

echo "low space: a recent artifacts dir is kept (a concurrent job's); target/ goes"
setup new; run 0
[ "$RC" = 0 ] || fail "did not pass after target/ went: $OUT"
grep -q 'changed in the last 60 minutes' <<<"$OUT" || fail "did not say it kept the recent dir: $OUT"
[ -e "$HOME/.cache/ad4m-ci/coasys-spaces/artifacts/shot.png" ] || fail "removed a recent artifacts dir"
[ ! -e "$TMP/work/target" ] || fail "target/ stayed"

echo "still low: fails with the message and the largest directories, removes nothing else"
setup new; echo y > "$HOME/.cache/other"; touch -d '3 hours ago' "$HOME/.cache/other"
run -100
[ "$RC" = 1 ] || fail "did not fail (rc $RC): $OUT"
grep -q 'free_disk: ERROR: only' <<<"$OUT" || fail "no error message: $OUT"
grep -q 'largest directories' <<<"$OUT" || fail "no directory list: $OUT"
[ -e "$HOME/.cache/other" ] || fail "removed a file outside the CI paths"
[ -e "$HOME/.cache/ad4m-ci/coasys-spaces/artifacts/shot.png" ] || fail "removed a recent artifacts dir"

echo "a running executor's dir is kept"
setup old
printf '#!/bin/bash\necho "123 ad4m-executor run --data $HOME/.cache/ad4m-ci/coasys-spaces/artifacts"\n' > "$TMP/bin/pgrep"; chmod +x "$TMP/bin/pgrep"
run 5
rm -f "$TMP/bin/pgrep"
grep -q 'a running executor uses it' <<<"$OUT" || fail "did not keep the dir a running executor uses: $OUT"
[ -e "$HOME/.cache/ad4m-ci/coasys-spaces/artifacts" ] || fail "removed a dir in use"

echo "CI_MIN_FREE_GB is the limit"
setup old; run 30 CI_MIN_FREE_GB=60
[ ! -e "$HOME/.cache/ad4m-ci/coasys-spaces/artifacts" ] || fail "a 60 GB limit did not free the artifacts: $OUT"

[ "$FAILED" = 0 ] && echo "ci-free-disk.test.sh: all passed"
exit "$FAILED"
