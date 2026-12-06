#!/usr/bin/env bash
# drop-foreign-units.sh against a fake target/. No Rust build.
# Run: bash .circleci/scripts/drop-foreign-units.test.sh
set -euo pipefail

ROOT=$(cd "$(dirname "$0")/../.." && pwd)
SCRIPT="$ROOT/.circleci/scripts/drop-foreign-units.sh"
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT

# No target/ is success, and the script still logs how long it looked.
( cd "$TMP" && bash "$SCRIPT" > "$TMP/none" )
grep -Eq 'drop-foreign-units: no target/release in [0-9]+\.[0-9]+s' "$TMP/none" || {
  echo "missing elapsed time on empty tree: $(cat "$TMP/none")" >&2
  exit 1
}

cd "$TMP"
mkdir -p target/release/deps \
  target/release/.fingerprint/holochain_types-aaaaaaaaaaaaaaaa \
  target/release/.fingerprint/holochain_types-bbbbbbbbbbbbbbbb \
  target/release/build/holochain_types-aaaaaaaaaaaaaaaa \
  target/release/incremental/holochain_types-aaaaaaaaaaaaaaaa \
  "$TMP/outside"
echo RMETA > target/release/deps/libholochain_types-aaaaaaaaaaaaaaaa.rmeta
echo DECOY > target/release/deps/libdecoy-aaaaaaaaaaaaaaaa0.rmeta
echo FP > target/release/.fingerprint/holochain_types-aaaaaaaaaaaaaaaa/lib-holochain_types
echo BUILD > target/release/build/holochain_types-aaaaaaaaaaaaaaaa/output
echo INC > target/release/incremental/holochain_types-aaaaaaaaaaaaaaaa/s
printf '%s\n' /home/marvin/ci-workdir-2/target/release/deps/holochain_types-aaaaaaaaaaaaaaaa.d \
  > target/release/deps/holochain_types-aaaaaaaaaaaaaaaa.d
# The output path names a file outside this tree. It must still be there.
echo OUTSIDE > "$TMP/outside/marker"
printf '%s: src.rs\n' "$TMP/outside/marker" >> target/release/deps/holochain_types-aaaaaaaaaaaaaaaa.d

here=$(pwd -P)
printf '%s/target/release/deps/holochain_types-bbbbbbbbbbbbbbbb.d: src.rs\n' "$here" \
  > target/release/deps/holochain_types-bbbbbbbbbbbbbbbb.d
echo KEEP > target/release/deps/libholochain_types-bbbbbbbbbbbbbbbb.rmeta
echo KEEPFP > target/release/.fingerprint/holochain_types-bbbbbbbbbbbbbbbb/lib-holochain_types
# A fingerprint with no .d, whose json names the other workdir.
mkdir -p target/release/.fingerprint/holochain_keystore-cccccccccccccccc
printf '{"paths":["%s"]}\n' /home/marvin/ci-workdir-2/target/release/deps/libholochain_keystore-cccccccccccccccc.rmeta \
  > target/release/.fingerprint/holochain_keystore-cccccccccccccccc/lib-holochain_keystore.json
echo KS > target/release/deps/libholochain_keystore-cccccccccccccccc.rmeta
# Unhashed dep-info. Only the deps/ copy is removed, not a top-level binary.
printf '%s\n' /home/marvin/ci-workdir-2/target/release/deps/libad4m_ldk.rlib \
  > target/release/deps/ad4m_ldk.d
echo LDK > target/release/deps/libad4m_ldk.rlib
echo BIN > target/release/ad4m-executor

# A symlink under deps must be unlinked, not the file it points at.
echo LINKED > "$TMP/outside/linked"
ln -s "$TMP/outside/linked" target/release/deps/libholochain_types-aaaaaaaaaaaaaaaa.rlib

bash "$SCRIPT" > "$TMP/out"
grep -Eq 'removed .* \(2 units\) in [0-9]+\.[0-9]+s' "$TMP/out" || {
  echo "unexpected summary: $(cat "$TMP/out")" >&2
  exit 1
}
[ ! -e target/release/deps/libholochain_types-aaaaaaaaaaaaaaaa.rmeta ]
[ ! -e target/release/deps/holochain_types-aaaaaaaaaaaaaaaa.d ]
[ ! -e target/release/deps/libholochain_types-aaaaaaaaaaaaaaaa.rlib ]
[ ! -e target/release/.fingerprint/holochain_types-aaaaaaaaaaaaaaaa ]
[ ! -e target/release/build/holochain_types-aaaaaaaaaaaaaaaa ]
[ ! -e target/release/incremental/holochain_types-aaaaaaaaaaaaaaaa ]
[ ! -e target/release/deps/libholochain_keystore-cccccccccccccccc.rmeta ]
[ ! -e target/release/.fingerprint/holochain_keystore-cccccccccccccccc ]
[ ! -e target/release/deps/libad4m_ldk.rlib ]
[ "$(cat target/release/deps/libholochain_types-bbbbbbbbbbbbbbbb.rmeta)" = KEEP ]
[ "$(cat target/release/.fingerprint/holochain_types-bbbbbbbbbbbbbbbb/lib-holochain_types)" = KEEPFP ]
[ "$(cat target/release/deps/libdecoy-aaaaaaaaaaaaaaaa0.rmeta)" = DECOY ]
[ "$(cat target/release/ad4m-executor)" = BIN ]
[ "$(cat "$TMP/outside/marker")" = OUTSIDE ]
[ "$(cat "$TMP/outside/linked")" = LINKED ]

echo "drop-foreign-units tests: passed"
