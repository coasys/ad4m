#!/usr/bin/env bash
# release-units.sh against a fake target/: the newest non-test unit is saved,
# an older rlib and a cfg(test) unit are not, and restore moves mtimes forward.
# No Rust build. Run: bash .circleci/scripts/release-units.test.sh
set -euo pipefail

ROOT=$(cd "$(dirname "$0")/../.." && pwd)
SCRIPT="$ROOT/.circleci/scripts/release-units.sh"
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT

cd "$TMP"
mkdir -p target/release/.fingerprint target/release/deps target/release/build target/release/examples

old=target/release/.fingerprint/ad4m-executor-aaaaaaaaaaaaaaaa
new=target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb
testu=target/release/.fingerprint/ad4m-executor-dddddddddddddddd
run=target/release/.fingerprint/ad4m-executor-cccccccccccccccc
mkdir -p "$old" "$new" "$testu" "$run"
echo old > "$old/lib-rust_executor"
echo new > "$new/lib-rust_executor"
echo test > "$testu/test-lib-rust_executor"
echo run > "$run/run-build-script-build-script-build"
# The unit file decides, not the directory. The old unit's directory is newer
# (a later feature set created it); its file is older. The new file must win.
touch -d '2020-01-01' "$old/lib-rust_executor"
touch -d '2020-06-01' "$old"
touch -d '2020-01-02' "$testu/test-lib-rust_executor" "$testu"
touch -d '2020-01-03' "$new/lib-rust_executor"
touch -d '2020-01-01' "$new"
touch -d '2020-01-04' "$run/run-build-script-build-script-build" "$run"

echo OLDRLIB > target/release/deps/librust_executor-aaaaaaaaaaaaaaaa.rlib
echo NEWRLIB > target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib
echo TESTRLIB > target/release/deps/librust_executor-dddddddddddddddd.rlib
mkdir -p target/release/build/ad4m-executor-cccccccccccccccc/out
echo OUTPUT > target/release/build/ad4m-executor-cccccccccccccccc/output
echo dna > target/release/build/ad4m-executor-cccccccccccccccc/out/alliance.dna
echo BIN > target/release/ad4m-executor

# A different package whose name starts with ad4m must not be taken as ad4m.
mkdir -p target/release/.fingerprint/ad4m-client-eeeeeeeeeeeeeeee
echo client > target/release/.fingerprint/ad4m-client-eeeeeeeeeeeeeeee/lib-ad4m_client
echo CLIENT > target/release/deps/libad4m_client-eeeeeeeeeeeeeeee.rlib

# A cdylib+rlib crate has no hash in the artifact name. It must still be saved
# with the lib unit. An unhashed rlib with no selected unit must not.
mkdir -p target/release/.fingerprint/ad4m-ldk-ffffffffffff0000
echo ldk > target/release/.fingerprint/ad4m-ldk-ffffffffffff0000/lib-ad4m_ldk
touch -d '2020-01-05' target/release/.fingerprint/ad4m-ldk-ffffffffffff0000/lib-ad4m_ldk \
  target/release/.fingerprint/ad4m-ldk-ffffffffffff0000
echo LDK > target/release/deps/libad4m_ldk.rlib
echo SO > target/release/deps/libad4m_ldk.so
echo 'libad4m_ldk.rlib:' > target/release/deps/ad4m_ldk.d
echo OTHER > target/release/deps/libnot_selected.rlib

tar=$TMP/units.tar
bash "$SCRIPT" save "$tar"

# Inspect the archive from a clean tree.
rm -rf target
mkdir -p target
tar -tf "$tar" > "$TMP/list"
grep -q 'librust_executor-bbbbbbbbbbbbbbbb.rlib' "$TMP/list"
grep -q 'ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor' "$TMP/list"
grep -q 'ad4m-executor-cccccccccccccccc/output' "$TMP/list"
grep -q 'alliance.dna' "$TMP/list"
grep -q 'target/release/ad4m-executor' "$TMP/list"
grep -q 'libad4m_client-eeeeeeeeeeeeeeee.rlib' "$TMP/list"
grep -q 'deps/libad4m_ldk.rlib' "$TMP/list"
grep -q 'deps/libad4m_ldk.so' "$TMP/list"
grep -q 'deps/ad4m_ldk.d' "$TMP/list"
if grep -q 'libnot_selected.rlib' "$TMP/list"; then
  echo "unrelated unhashed rlib was saved" >&2
  exit 1
fi
if grep -q 'aaaaaaaaaaaaaaaa' "$TMP/list"; then
  echo "old unit was saved" >&2
  exit 1
fi
if grep -q 'dddddddddddddddd' "$TMP/list"; then
  echo "cfg(test) unit was saved" >&2
  exit 1
fi

echo oldsrc > src.rs
touch -d '2020-01-01' src.rs
bash "$SCRIPT" restore "$tar"
[ "$(cat target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib)" = NEWRLIB ]
[ "$(cat target/release/deps/libad4m_ldk.rlib)" = LDK ]
[ "$(cat target/release/deps/libad4m_ldk.so)" = SO ]
[ "$(cat target/release/build/ad4m-executor-cccccccccccccccc/output)" = OUTPUT ]
src_m=$(stat -c %Y src.rs)
mtime=$(stat -c %Y target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib)
ldk_m=$(stat -c %Y target/release/deps/libad4m_ldk.rlib)
if [ "$mtime" -le "$src_m" ]; then
  echo "restored mtime $mtime is not after the checkout stand-in $src_m" >&2
  exit 1
fi
now=$(date +%s)
if [ "$mtime" -gt $((now + 120)) ]; then
  echo "restored mtime $mtime is more than two minutes ahead of $now" >&2
  exit 1
fi
if [ "$mtime" != "$ldk_m" ]; then
  echo "restored mtimes differ ($mtime vs $ldk_m); a newer dep would rebuild the unit" >&2
  exit 1
fi
echo "release-units tests: passed"
