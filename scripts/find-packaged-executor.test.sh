#!/usr/bin/env bash
# Tests for scripts/find-packaged-executor.sh: it finds the executor in the Linux package layout
# and in the macOS .app layout, and fails when the package has none.
# No network. Run: bash scripts/find-packaged-executor.test.sh

set -uo pipefail

SCRIPT="$(cd "$(dirname "$0")" && pwd)/find-packaged-executor.sh"
FAILED=0
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

fail() {
  echo "  FAIL: $*"
  FAILED=1
}

expect_found() {
  local name="$1" dist="$2" want="$3" got
  got="$(bash "$SCRIPT" "$dist" 2>&1)" || { fail "$name: exited non-zero: $got"; return; }
  if [ "$got" = "$want" ]; then echo "  ok: $name"; else fail "$name: got '$got', want '$want'"; fi
}

# Linux: dist-electron/linux-unpacked/resources/ad4m-executor
mkdir -p "$TMP/linux/linux-unpacked/resources"
touch "$TMP/linux/linux-unpacked/resources/ad4m-executor"
expect_found "linux layout" "$TMP/linux" "$TMP/linux/linux-unpacked/resources/ad4m-executor"

# macOS: dist-electron/mac-arm64/Coasys Staging.app/Contents/Resources/ad4m-executor
mkdir -p "$TMP/mac/mac-arm64/Coasys Staging.app/Contents/Resources"
touch "$TMP/mac/mac-arm64/Coasys Staging.app/Contents/Resources/ad4m-executor"
expect_found "macOS layout" "$TMP/mac" "$TMP/mac/mac-arm64/Coasys Staging.app/Contents/Resources/ad4m-executor"

# An executor outside the resources folders (a build leftover) is not the packaged one.
mkdir -p "$TMP/none/linux-unpacked"
touch "$TMP/none/linux-unpacked/ad4m-executor"
if bash "$SCRIPT" "$TMP/none" >/dev/null 2>&1; then fail "a package with no resources executor passed"; else echo "  ok: no executor fails"; fi

exit "$FAILED"
