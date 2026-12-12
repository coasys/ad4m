#!/usr/bin/env bash
# release-units.sh against a fake target/: the newest non-test unit is saved,
# an older rlib and a cfg(test) unit are not, and restore moves mtimes forward.
# Fixtures that have no start marker set RELEASE_UNITS_TEST_ALLOW_MISSING_MARKER.
# Without that opt-out, save refuses and writes no archive.
# No Rust build. Run: bash .circleci/scripts/release-units.test.sh
set -euo pipefail

ROOT=$(cd "$(dirname "$0")/../.." && pwd)
SCRIPT="$ROOT/.circleci/scripts/release-units.sh"
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT

# The caller's marker must not change these fixtures. The opt-out is what
# lets a fixture with no marker save. A positive marker still filters.
unset RELEASE_UNITS_SINCE
export RELEASE_UNITS_TEST_ALLOW_MISSING_MARKER=1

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
# No sibling rmeta, so the rlib itself is scanned for dependency hashes.
# abcdef0123456789 has files. 0123456789abcdef does not, and is skipped.
printf 'CLIENT -abcdef0123456789 -0123456789abcdef\n' \
  > target/release/deps/libad4m_client-eeeeeeeeeeeeeeee.rlib
echo SERDE > target/release/deps/libserde-abcdef0123456789.rlib
# The rmeta sibling is what gets scanned (the rlib is not, once the rmeta exists).
printf 'serde-meta -fedcba9876543210\n' > target/release/deps/libserde-abcdef0123456789.rmeta
echo NEXT > target/release/deps/libnext-fedcba9876543210.rlib
mkdir -p target/release/.fingerprint/serde-abcdef0123456789
echo SERDEFP > target/release/.fingerprint/serde-abcdef0123456789/lib-serde
echo UNRELATED > target/release/deps/libother-9999999999999999.rlib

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

# Older than the checkout stand-in, and different from each other. Restore
# must move both forward to one timestamp. A restore that skipped the touch
# would leave these and fail the assertions below.
touch -d '2019-01-01' target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib
touch -d '2019-06-01' target/release/deps/libad4m_ldk.rlib

# Host profile. The included serde unit's json names a build-script unit by
# the little-endian u64 of its 16-hex unit file, and that unit names a host
# serde the same way. The host rmeta then names another fingerprint, whose
# json names a further rlib that contains no `-HASH` text. The byte scan
# cannot see that rlib. An unrelated host rlib must stay out.
python3 - << 'PY'
import json
from pathlib import Path

def u64(text):
    return int.from_bytes(bytes.fromhex(text), "little")

def unit(directory, filename, text):
    path = Path("target/release/.fingerprint") / directory
    path.mkdir(parents=True, exist_ok=True)
    (path / filename).write_bytes(text.encode("ascii"))

unit("serde-1111111111111111", "build-script-build-script-build", "0011223344556677")
unit("serde-2222222222222222", "lib-serde", "8899aabbccddeeff")
unit("serde-5555555555555555", "lib-serde", "aabbccddeeff0011")
parent = Path("target/release/.fingerprint/serde-abcdef0123456789")
parent.mkdir(parents=True, exist_ok=True)
(parent / "run-build-script-build-script-build.json").write_text(
    json.dumps({"deps": [[1, "build_script_build", False, u64("0011223344556677")]]})
)
build = Path("target/release/.fingerprint/serde-1111111111111111")
(build / "build-script-build-script-build.json").write_text(
    json.dumps({"deps": [[2, "serde", False, u64("8899aabbccddeeff")]]})
)
hop = Path("target/release/.fingerprint/serde-4444444444444444")
hop.mkdir(parents=True, exist_ok=True)
(hop / "lib-serde.json").write_text(
    json.dumps({"deps": [[3, "serde", False, u64("aabbccddeeff0011")]]})
)
Path("target/release/deps/libserde-2222222222222222.rlib").write_bytes(b"HOSTSERDE")
Path("target/release/deps/libserde-2222222222222222.rmeta").write_bytes(
    b"host-meta -4444444444444444\n"
)
Path("target/release/deps/libserde-5555555555555555.rlib").write_bytes(b"NOHASH5555")
Path("target/release/deps/libserde-3333333333333333.rlib").write_bytes(b"OTHERHOST")
out = Path("target/release/build/serde-1111111111111111")
out.mkdir(parents=True, exist_ok=True)
(out / "output").write_text("BSOUT")
PY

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
grep -q 'libserde-abcdef0123456789.rlib' "$TMP/list"
grep -q 'libserde-abcdef0123456789.rmeta' "$TMP/list"
grep -q 'libnext-fedcba9876543210.rlib' "$TMP/list"
grep -q 'serde-abcdef0123456789/lib-serde' "$TMP/list"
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
if grep -q '0123456789abcdef' "$TMP/list"; then
  echo "a hash with no file was saved" >&2
  exit 1
fi
if grep -q '9999999999999999' "$TMP/list"; then
  echo "an unrelated registry rlib was saved" >&2
  exit 1
fi
grep -q 'libserde-2222222222222222.rlib' "$TMP/list"
grep -q 'serde-1111111111111111/build-script-build-script-build' "$TMP/list"
grep -q 'build/serde-1111111111111111/output' "$TMP/list"
grep -q 'libserde-5555555555555555.rlib' "$TMP/list"
if grep -q '3333333333333333' "$TMP/list"; then
  echo "an unrelated host rlib was saved" >&2
  exit 1
fi
got=$(tar -xOf "$tar" release-units.root)
[ "$got" = "$(pwd -P)" ] || { echo "archive root is '$got', want $(pwd -P)" >&2; exit 1; }
if [ -e "$tar.root" ]; then
  echo "save left a sidecar beside the archive" >&2
  exit 1
fi

echo oldsrc > src.rs
touch -d '2020-01-01' src.rs
bash "$SCRIPT" restore "$tar"
[ ! -e release-units.root ] || { echo "restore left release-units.root in the workdir" >&2; exit 1; }
[ ! -e release-units/release-units.root ] || {
  echo "restore left the archive root file in the tree" >&2
  exit 1
}
[ "$(tr -d '\n' < release-units/root)" = "$(pwd -P)" ] || {
  echo "restore did not record the build root" >&2
  exit 1
}
[ ! -e target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib ] || {
  echo "restore wrote into target/; that mixes with the next compile on this runner" >&2
  exit 1
}
[ "$(cat release-units/target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib)" = NEWRLIB ]
[ "$(cat release-units/target/release/deps/libad4m_ldk.rlib)" = LDK ]
[ "$(cat release-units/target/release/deps/libad4m_ldk.so)" = SO ]
[ "$(cat release-units/target/release/build/ad4m-executor-cccccccccccccccc/output)" = OUTPUT ]
src_m=$(stat -c %Y src.rs)
mtime=$(stat -c %Y release-units/target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib)
ldk_m=$(stat -c %Y release-units/target/release/deps/libad4m_ldk.rlib)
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

if bash "$SCRIPT" restore "$TMP/no-such-units.tar" >/dev/null 2>&1; then
  echo "a missing archive was not a failure" >&2
  exit 1
fi

# Restoring onto another directory keeps the build's absolute paths. Rewriting
# them changes Cargo's fingerprint hash. `wd-src-01` and `wd-dst-02` are the
# same length, as the CI workdirs are. The recorded root is the build's.
s1=$TMP/wd-src-01
s2=$TMP/wd-dst-02
mkdir -p "$s1/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb" \
  "$s1/target/release/.fingerprint/ad4m-executor-cccccccccccccccc" \
  "$s1/target/release/deps" \
  "$s1/target/release/build/ad4m-executor-cccccccccccccccc" \
  "$s2"
echo new > "$s1/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor"
echo run > "$s1/target/release/.fingerprint/ad4m-executor-cccccccccccccccc/run-build-script-build-script-build"
s1p=$(cd "$s1" && pwd -P)
s2p=$(cd "$s2" && pwd -P)
[ "${#s1p}" -eq "${#s2p}" ] || { echo "same-length fixture is not ($s1p vs $s2p)" >&2; exit 1; }
printf 'rlib %s\n' "$s1p" > "$s1/target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib"
printf '%s/out\n' "$s1p" > "$s1/target/release/build/ad4m-executor-cccccccccccccccc/root-output"
printf '{"paths":["%s/dapp/dist/index.html"]}\n' "$s1p" \
  > "$s1/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor.json"
python3 - "$s1p" "$s1/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/dep-lib-rust_executor" << 'PY'
import struct, sys
root, dest = sys.argv[1:]
path = f"{root}/dapp/dist/index.html".encode()
out = bytearray(b"\x01\x00\x00\x00\xff\x01")
out += struct.pack("<I", 1)
out.append(1)
out += struct.pack("<I", len(path))
out += path
out.append(0)
out += struct.pack("<I", 0)
open(dest, "wb").write(out)
PY
( cd "$s1" && bash "$SCRIPT" save "$TMP/re.tar" )
mkdir -p "$s2"
( cd "$s2" && bash "$SCRIPT" restore "$TMP/re.tar" )
root_out=$(cat "$s2/release-units/target/release/build/ad4m-executor-cccccccccccccccc/root-output")
[ "$root_out" = "$s1p/out" ] || { echo "root-output is '$root_out', want $s1p/out" >&2; exit 1; }
[ "$(tr -d '\n' < "$s2/release-units/root")" = "$s1p" ] || {
  echo "recorded root is not the build workdir" >&2
  exit 1
}
[ ! -e "$s2/target/release/.release-units-root" ] || {
  echo "restore wrote the root file into target/" >&2
  exit 1
}
grep -q "$s1p/dapp/dist/index.html" \
  "$s2/release-units/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor.json"
rlib=$(cat "$s2/release-units/target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib")
[ "$rlib" = "rlib $s1p" ] || { echo "rlib was rewritten: $rlib" >&2; exit 1; }
python3 - "$s1p" "$s2/release-units/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/dep-lib-rust_executor" << 'PY'
import struct, sys
root, path = sys.argv[1:]
data = open(path, "rb").read()
assert data[:5] == b"\x01\x00\x00\x00\xff", data[:5]
# magic 5, version 1, nfiles 4, type 1, then the path length.
n = struct.unpack_from("<I", data, 11)[0]
want = f"{root}/dapp/dist/index.html".encode()
got = data[15:15 + n]
if got != want:
    raise SystemExit(f"dep-info path {got!r}, want {want!r}")
PY

# A different-length restore root also leaves the dep-info and the text sidecar
# as saved. The mount, not a rewrite, makes the build's path resolve.
short=$TMP/aa
long=$TMP/bbbb
mkdir -p "$short/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb" \
  "$short/target/release/.fingerprint/ad4m-executor-cccccccccccccccc" \
  "$short/target/release/deps" \
  "$short/target/release/build/ad4m-executor-cccccccccccccccc" \
  "$long"
echo new > "$short/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor"
echo run > "$short/target/release/.fingerprint/ad4m-executor-cccccccccccccccc/run-build-script-build-script-build"
echo RLIB > "$short/target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib"
sp=$(cd "$short" && pwd -P)
lp=$(cd "$long" && pwd -P)
[ "${#sp}" -ne "${#lp}" ] || { echo "length fixture unexpectedly matches" >&2; exit 1; }
printf '%s/out\n' "$sp" > "$short/target/release/build/ad4m-executor-cccccccccccccccc/root-output"
python3 - "$sp" "$short/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/dep-lib-rust_executor" << 'PY'
import struct, sys
root, dest = sys.argv[1:]
path = f"{root}/dapp/x".encode()
out = bytearray(b"\x01\x00\x00\x00\xff\x01")
out += struct.pack("<I", 1)
out.append(1)
out += struct.pack("<I", len(path))
out += path
out.append(0)
out += struct.pack("<I", 0)
open(dest, "wb").write(out)
PY
( cd "$short" && bash "$SCRIPT" save "$TMP/re2.tar" )
( cd "$long" && bash "$SCRIPT" restore "$TMP/re2.tar" )
[ "$(cat "$long/release-units/target/release/build/ad4m-executor-cccccccccccccccc/root-output")" = "$sp/out" ]
[ "$(tr -d '\n' < "$long/release-units/root")" = "$sp" ]
python3 - "$sp" "$long/release-units/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/dep-lib-rust_executor" << 'PY'
import struct, sys
root, path = sys.argv[1:]
data = open(path, "rb").read()
n = struct.unpack_from("<I", data, 11)[0]
want = f"{root}/dapp/x".encode()
got = data[15:15 + n]
if n != len(want) or got != want:
    raise SystemExit(f"dep-info len {n} path {got!r}, want {len(want)} {want!r}")
if data[15 + n] != 0:
    raise SystemExit("checksum flag shifted")
PY

# The newest identity-core slot is from before the start marker, and it is
# newer than the slot this build's feature set left behind. It must not be
# archived. A unit written after the marker is archived, and so is an older
# registry file that unit names.
marked=$TMP/marked
mkdir -p "$marked/target/release/.fingerprint/ad4m-identity-core-1111111111111111" \
  "$marked/target/release/.fingerprint/ad4m-identity-core-2222222222222222" \
  "$marked/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb" \
  "$marked/target/release/deps"
echo STALE > "$marked/target/release/.fingerprint/ad4m-identity-core-1111111111111111/lib-ad4m_identity_core"
echo REUSED > "$marked/target/release/.fingerprint/ad4m-identity-core-2222222222222222/lib-ad4m_identity_core"
echo STALERLIB > "$marked/target/release/deps/libad4m_identity_core-1111111111111111.rlib"
echo REUSEDRLIB > "$marked/target/release/deps/libad4m_identity_core-2222222222222222.rlib"
echo NEW > "$marked/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor"
echo NEWRLIB > "$marked/target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib"
printf 'dep -abcdef0123456789\n' > "$marked/target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rmeta"
echo SERDE > "$marked/target/release/deps/libserde-abcdef0123456789.rlib"
touch -d '2020-03-01' \
  "$marked/target/release/.fingerprint/ad4m-identity-core-2222222222222222/lib-ad4m_identity_core"
touch -d '2020-06-01' \
  "$marked/target/release/.fingerprint/ad4m-identity-core-1111111111111111/lib-ad4m_identity_core" \
  "$marked/target/release/deps/libad4m_identity_core-1111111111111111.rlib"
touch -d '2019-01-01' "$marked/target/release/deps/libserde-abcdef0123456789.rlib"
touch -d '2020-07-01' "$marked/target/release/.release-units-since"
touch -d '2020-08-01' \
  "$marked/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor" \
  "$marked/target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib" \
  "$marked/target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rmeta"
( cd "$marked" && env -u RELEASE_UNITS_SINCE bash "$SCRIPT" save "$TMP/marked.tar" )
tar -tf "$TMP/marked.tar" > "$TMP/marked.list"
grep -q 'librust_executor-bbbbbbbbbbbbbbbb.rlib' "$TMP/marked.list"
grep -q 'libserde-abcdef0123456789.rlib' "$TMP/marked.list"
if grep -q 'release-units-since' "$TMP/marked.list"; then
  echo "the start marker was archived" >&2
  exit 1
fi
if grep -q '1111111111111111' "$TMP/marked.list"; then
  echo "a unit from before the start marker was saved" >&2
  exit 1
fi
if grep -q '2222222222222222' "$TMP/marked.list"; then
  echo "a pre-marker slot nothing links was saved" >&2
  exit 1
fi

# No positive marker: save fails and does not publish an archive. The opt-out
# above is what the other fixtures use. A unit is present, so the old
# newest-slot path would have written a tar.
nomark=$TMP/nomark
mkdir -p "$nomark/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb" \
  "$nomark/target/release/deps"
echo NEW > "$nomark/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor"
echo NEWRLIB > "$nomark/target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib"
out=$TMP/nomark.tar
rm -f "$out"
: > "$TMP/nomark.err"
if ( cd "$nomark" && env -u RELEASE_UNITS_SINCE -u RELEASE_UNITS_TEST_ALLOW_MISSING_MARKER \
     bash "$SCRIPT" save "$out" ) >"$TMP/nomark.out" 2>>"$TMP/nomark.err"; then
  echo "save with no marker exited 0" >&2
  exit 1
fi
if [ -e "$out" ]; then
  echo "save with no marker wrote $out" >&2
  exit 1
fi
if compgen -G "$TMP/release-units.tar.*" > /dev/null; then
  echo "save with no marker left a partial archive" >&2
  exit 1
fi
if ! grep -q 'positive start marker' "$TMP/nomark.err"; then
  echo "save with no marker did not name the missing marker" >&2
  cat "$TMP/nomark.err" >&2
  exit 1
fi
for bad in 0 -1; do
  if ( cd "$nomark" && env -u RELEASE_UNITS_TEST_ALLOW_MISSING_MARKER \
       RELEASE_UNITS_SINCE="$bad" bash "$SCRIPT" save "$out" ) \
       >"$TMP/nomark.out" 2>>"$TMP/nomark.err"; then
    echo "save with RELEASE_UNITS_SINCE=$bad exited 0" >&2
    exit 1
  fi
  if [ -e "$out" ]; then
    echo "save with RELEASE_UNITS_SINCE=$bad wrote $out" >&2
    exit 1
  fi
done

# Same whole second as the marker. The unit from earlier in that second, and
# one stamped at the marker itself, stay out. The unit from later in that
# second is archived. Whole-second mtimes cannot tell these apart.
same=$TMP/same-second
mkdir -p "$same/target/release/.fingerprint/ad4m-identity-core-1111111111111111" \
  "$same/target/release/.fingerprint/ad4m-literal-cccccccccccccccc" \
  "$same/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb" \
  "$same/target/release/deps"
echo EARLY > "$same/target/release/.fingerprint/ad4m-identity-core-1111111111111111/lib-ad4m_identity_core"
echo EXACT > "$same/target/release/.fingerprint/ad4m-literal-cccccccccccccccc/lib-ad4m_literal"
echo LATE > "$same/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor"
echo LATEBIN > "$same/target/release/ad4m-executor"
echo EARLYRLIB > "$same/target/release/deps/libad4m_identity_core-1111111111111111.rlib"
echo LATERLIB > "$same/target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib"
touch -d '2020-01-01 00:00:00.100000000' \
  "$same/target/release/.fingerprint/ad4m-identity-core-1111111111111111/lib-ad4m_identity_core" \
  "$same/target/release/deps/libad4m_identity_core-1111111111111111.rlib"
touch -d '2020-01-01 00:00:00.500000000' \
  "$same/target/release/.release-units-since" \
  "$same/target/release/.fingerprint/ad4m-literal-cccccccccccccccc/lib-ad4m_literal"
touch -d '2020-01-01 00:00:00.900000000' \
  "$same/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor" \
  "$same/target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib" \
  "$same/target/release/ad4m-executor"
( cd "$same" && env -u RELEASE_UNITS_SINCE bash "$SCRIPT" save "$TMP/same.tar" )
tar -tf "$TMP/same.tar" > "$TMP/same.list"
grep -q 'bbbbbbbbbbbbbbbb' "$TMP/same.list"
grep -q 'target/release/ad4m-executor$' "$TMP/same.list"
if grep -q '1111111111111111' "$TMP/same.list"; then
  echo "a unit from earlier in the marker second was saved" >&2
  exit 1
fi
if grep -q 'cccccccccccccccc' "$TMP/same.list"; then
  echo "a unit stamped at the marker instant was saved" >&2
  exit 1
fi

# The env var carries the same sub-second instant and wins over the file.
frac=$(LC_ALL=C stat -c %.Y "$same/target/release/.release-units-since")
( cd "$same" && RELEASE_UNITS_SINCE="$frac" bash "$SCRIPT" save "$TMP/same-env.tar" )
tar -tf "$TMP/same-env.tar" > "$TMP/same-env.list"
grep -q 'bbbbbbbbbbbbbbbb' "$TMP/same-env.list"
grep -q 'target/release/ad4m-executor$' "$TMP/same-env.list"
if grep -q '1111111111111111' "$TMP/same-env.list"; then
  echo "RELEASE_UNITS_SINCE let a unit from earlier in its second through" >&2
  exit 1
fi
if grep -q 'cccccccccccccccc' "$TMP/same-env.list"; then
  echo "RELEASE_UNITS_SINCE kept a unit stamped at the marker instant" >&2
  exit 1
fi

# Cargo reused every unit: both slots are older than the marker, and the
# binary is a hard link to the older deps file. The hash Cargo reported is
# archived. The other slot, even though its unit file is newer, is not.
reused=$TMP/reused
mkdir -p "$reused/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb" \
  "$reused/target/release/.fingerprint/ad4m-executor-1111111111111111" \
  "$reused/target/release/deps"
echo KEPT > "$reused/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor"
echo STALE > "$reused/target/release/.fingerprint/ad4m-executor-1111111111111111/lib-rust_executor"
echo KEPTBIN > "$reused/target/release/deps/ad4m-executor-bbbbbbbbbbbbbbbb"
ln "$reused/target/release/deps/ad4m-executor-bbbbbbbbbbbbbbbb" \
  "$reused/target/release/ad4m-executor"
echo STALERLIB > "$reused/target/release/deps/librust_executor-1111111111111111.rlib"
touch -d '2020-01-01 00:00:00.100000000' \
  "$reused/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor" \
  "$reused/target/release/deps/ad4m-executor-bbbbbbbbbbbbbbbb"
touch -d '2020-01-01 00:00:00.400000000' \
  "$reused/target/release/.fingerprint/ad4m-executor-1111111111111111/lib-rust_executor" \
  "$reused/target/release/deps/librust_executor-1111111111111111.rlib"
touch -d '2020-01-01 00:00:00.900000000' "$reused/target/release/.release-units-since"
# No keep file: save has nothing newer than the marker, so it must not publish.
if ( cd "$reused" && env -u RELEASE_UNITS_SINCE -u RELEASE_UNITS_TEST_ALLOW_MISSING_MARKER \
     bash "$SCRIPT" save "$TMP/reused-empty.tar" ) >"$TMP/reused-empty.out" 2>"$TMP/reused-empty.err"; then
  echo "save of only pre-marker units exited 0" >&2
  exit 1
fi
if [ -e "$TMP/reused-empty.tar" ]; then
  echo "save of only pre-marker units wrote an archive" >&2
  exit 1
fi
# The binary is older than the marker and there is no keep file, so
# bin_hash_kept runs on an empty list. That must be "nothing to save",
# not an unbound-variable abort under set -u.
if ! grep -q 'nothing to save' "$TMP/reused-empty.err"; then
  echo "save of only pre-marker units did not report an empty archive" >&2
  cat "$TMP/reused-empty.err" >&2
  exit 1
fi
if grep -q 'unbound variable' "$TMP/reused-empty.err"; then
  echo "empty keep list aborted save" >&2
  cat "$TMP/reused-empty.err" >&2
  exit 1
fi
# The binary path has no hash. record follows the hard link.
printf '%s\n' \
  '{"reason":"compiler-artifact","filenames":["target/release/ad4m-executor","target/release/deps/libignored-dddddddddddddddd.rmeta"]}' \
  | ( cd "$reused" && bash "$SCRIPT" record )
grep -qx 'bbbbbbbbbbbbbbbb' "$reused/target/release/.release-units-keep"
grep -qx 'dddddddddddddddd' "$reused/target/release/.release-units-keep"
if grep -qx '1111111111111111' "$reused/target/release/.release-units-keep"; then
  echo "record stored a hash cargo did not report" >&2
  exit 1
fi
# A second record in the same build merges. The first hashes stay.
printf '%s\n' \
  '{"reason":"compiler-artifact","filenames":["target/release/deps/libother-eeeeeeeeeeeeeeee.rlib"]}' \
  | ( cd "$reused" && bash "$SCRIPT" record )
grep -qx 'bbbbbbbbbbbbbbbb' "$reused/target/release/.release-units-keep"
grep -qx 'dddddddddddddddd' "$reused/target/release/.release-units-keep"
grep -qx 'eeeeeeeeeeeeeeee' "$reused/target/release/.release-units-keep"
( cd "$reused" && env -u RELEASE_UNITS_SINCE bash "$SCRIPT" save "$TMP/reused.tar" )
tar -tf "$TMP/reused.tar" > "$TMP/reused.list"
grep -q 'bbbbbbbbbbbbbbbb' "$TMP/reused.list"
grep -q 'target/release/ad4m-executor$' "$TMP/reused.list"
if grep -q '1111111111111111' "$TMP/reused.list"; then
  echo "a pre-marker slot cargo did not report was saved" >&2
  exit 1
fi
if grep -q 'release-units-keep' "$TMP/reused.list"; then
  echo "the artifact-hash list was archived" >&2
  exit 1
fi

# No keep file, and the script is under set -u (line 88, and this file).
# A current unit is archived. A top-level binary older than the marker is
# not: an empty keep list means not kept. ${#keep_hash[@]} on that empty
# associative array aborts save on bash 5.2.
grep -q '^set -euo pipefail$' "$SCRIPT"
nokepp=$TMP/no-keep
mkdir -p "$nokepp/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb" \
  "$nokepp/target/release/deps"
echo NEW > "$nokepp/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor"
echo NEWRLIB > "$nokepp/target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib"
echo OLDBIN > "$nokepp/target/release/ad4m-executor"
touch -d '2020-01-01' "$nokepp/target/release/ad4m-executor"
touch -d '2020-06-01' "$nokepp/target/release/.release-units-since"
touch -d '2020-07-01' \
  "$nokepp/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor" \
  "$nokepp/target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib"
[ ! -e "$nokepp/target/release/.release-units-keep" ]
rm -f "$TMP/no-keep.tar"
if ( cd "$nokepp" && env -u RELEASE_UNITS_SINCE -u RELEASE_UNITS_TEST_ALLOW_MISSING_MARKER \
     bash "$SCRIPT" save "$TMP/no-keep.tar" ) >"$TMP/no-keep.out" 2>"$TMP/no-keep.err"; then
  :
else
  echo "save with no keep file failed" >&2
  cat "$TMP/no-keep.err" >&2
  exit 1
fi
if grep -q 'unbound variable' "$TMP/no-keep.err"; then
  echo "empty keep list aborted save under set -u" >&2
  cat "$TMP/no-keep.err" >&2
  exit 1
fi
tar -tf "$TMP/no-keep.tar" > "$TMP/no-keep.list"
grep -q 'bbbbbbbbbbbbbbbb' "$TMP/no-keep.list"
if grep -q 'target/release/ad4m-executor$' "$TMP/no-keep.list"; then
  echo "a pre-marker binary with no keep file was saved" >&2
  exit 1
fi

# build removes the keep file once, before the first record. A later record
# merges into that file, so there is no second removal between the two calls.
cfg=$ROOT/.circleci/config.yml
records=$(grep -c 'release-units.sh record' "$cfg" || true)
clears=$(grep -c 'rm -f target/release/.release-units-keep' "$cfg" || true)
if [ "$records" -lt 2 ]; then
  echo "expected two release-units record steps, found $records" >&2
  exit 1
fi
if [ "$clears" -ne 1 ]; then
  echo "expected one clear of .release-units-keep, found $clears" >&2
  exit 1
fi
first_record=$(grep -n 'release-units.sh record' "$cfg" | head -1 | cut -d: -f1)
clear_at=$(grep -n 'rm -f target/release/.release-units-keep' "$cfg" | head -1 | cut -d: -f1)
if [ "$clear_at" -ge "$first_record" ]; then
  echo "keep file is cleared at line $clear_at, after the first record at $first_record" >&2
  exit 1
fi

# The identity-client test, the cargo build that records its bins, and the
# cargo test --no-run that records the dev-dependency graph pass one feature
# list. A shorter list on the build is a second registry graph.
feats='ad4m-identity-client/ws,ad4m-identity-client/test-vault,ad4m-identity-client/store,ad4m-client/vendored'
feat_n=$(grep -c -F "$feats" "$cfg" || true)
if [ "$feat_n" -ne 3 ]; then
  echo "expected the identity build, its test --no-run, and the cli test to pass the same features, found $feat_n" >&2
  exit 1
fi

# A reused cdylib+rlib unit is older than the marker and its rlib has no
# hash in the filename, so record cannot keep it. The executor this build
# compiled names that unit. The unhashed library is archived with it. An
# older unreferenced slot of the same package is not.
unhashed=$TMP/unhashed
mkdir -p "$unhashed/target/release/.fingerprint/ad4m-ldk-aaaaaaaaaaaaaaaa" \
  "$unhashed/target/release/.fingerprint/ad4m-ldk-ffffffffffffffff" \
  "$unhashed/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb" \
  "$unhashed/target/release/deps"
printf '%s' 0123456789abcdef \
  > "$unhashed/target/release/.fingerprint/ad4m-ldk-aaaaaaaaaaaaaaaa/lib-ad4m_ldk"
printf '%s' fedcba9876543210 \
  > "$unhashed/target/release/.fingerprint/ad4m-ldk-ffffffffffffffff/lib-ad4m_ldk"
printf '%s' bbbbbbbbbbbbbbbb \
  > "$unhashed/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor"
echo LDKRLIB > "$unhashed/target/release/deps/libad4m_ldk.rlib"
echo LDKSO > "$unhashed/target/release/deps/libad4m_ldk.so"
echo EXEC > "$unhashed/target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib"
ldk_u64=$(python3 -c 'print(int.from_bytes(bytes.fromhex("0123456789abcdef"), "little"))')
printf '%s\n' "{\"deps\":[[1,\"ad4m_ldk\",false,${ldk_u64}]]}" \
  > "$unhashed/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor.json"
touch -d '2020-01-01' \
  "$unhashed/target/release/.fingerprint/ad4m-ldk-aaaaaaaaaaaaaaaa/lib-ad4m_ldk" \
  "$unhashed/target/release/.fingerprint/ad4m-ldk-ffffffffffffffff/lib-ad4m_ldk" \
  "$unhashed/target/release/deps/libad4m_ldk.rlib" \
  "$unhashed/target/release/deps/libad4m_ldk.so"
touch -d '2020-06-01' "$unhashed/target/release/.release-units-since"
touch -d '2020-07-01' \
  "$unhashed/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor" \
  "$unhashed/target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor.json" \
  "$unhashed/target/release/deps/librust_executor-bbbbbbbbbbbbbbbb.rlib"
[ ! -e "$unhashed/target/release/.release-units-keep" ]
( cd "$unhashed" && env -u RELEASE_UNITS_SINCE bash "$SCRIPT" save "$TMP/unhashed.tar" )
tar -tf "$TMP/unhashed.tar" > "$TMP/unhashed.list"
grep -q 'libad4m_ldk.rlib$' "$TMP/unhashed.list" || {
  echo "reused cdylib rlib was not archived" >&2
  exit 1
}
grep -q 'libad4m_ldk.so$' "$TMP/unhashed.list" || {
  echo "reused cdylib so was not archived" >&2
  exit 1
}
grep -q 'ad4m-ldk-aaaaaaaaaaaaaaaa/' "$TMP/unhashed.list" || {
  echo "the ldk unit the executor links was not archived" >&2
  exit 1
}
if grep -q 'ffffffffffffffff' "$TMP/unhashed.list"; then
  echo "an unreferenced ldk slot was archived" >&2
  exit 1
fi

# A later compile overwrites the unhashed ldk outputs and may add a new
# fingerprint directory. unshelter puts the sheltered outputs back and
# removes the directory the sheltered compile did not have.
shelter=$TMP/shelter-work
mkdir -p "$shelter/target/release/.fingerprint/ad4m-ldk-aaaaaaaaaaaaaaaa" \
  "$shelter/target/release/build/ad4m-ldk-aaaaaaaaaaaaaaaa" \
  "$shelter/target/release/deps"
echo OLDRLIB > "$shelter/target/release/deps/libad4m_ldk.rlib"
echo OLDSO > "$shelter/target/release/deps/libad4m_ldk.so"
echo OLDUNIT > "$shelter/target/release/.fingerprint/ad4m-ldk-aaaaaaaaaaaaaaaa/lib-ad4m_ldk"
echo OLDBUILD > "$shelter/target/release/build/ad4m-ldk-aaaaaaaaaaaaaaaa/out"
(
  cd "$shelter"
  bash "$SCRIPT" shelter "$TMP/shelter-copy"
  echo NEWRLIB > target/release/deps/libad4m_ldk.rlib
  echo NEWUNIT > target/release/.fingerprint/ad4m-ldk-aaaaaaaaaaaaaaaa/lib-ad4m_ldk
  mkdir -p target/release/.fingerprint/ad4m-ldk-bbbbbbbbbbbbbbbb \
    target/release/build/ad4m-ldk-bbbbbbbbbbbbbbbb
  echo NEWUNIT > target/release/.fingerprint/ad4m-ldk-bbbbbbbbbbbbbbbb/lib-ad4m_ldk
  echo KEPT > target/release/deps/libserde_json-cccccccccccccccc.rlib
  bash "$SCRIPT" unshelter "$TMP/shelter-copy"
)
[ "$(cat "$shelter/target/release/deps/libad4m_ldk.rlib")" = OLDRLIB ] || {
  echo "unshelter left the overwritten ldk rlib" >&2
  exit 1
}
[ "$(cat "$shelter/target/release/deps/libad4m_ldk.so")" = OLDSO ] || {
  echo "unshelter left the overwritten ldk so" >&2
  exit 1
}
[ "$(cat "$shelter/target/release/.fingerprint/ad4m-ldk-aaaaaaaaaaaaaaaa/lib-ad4m_ldk")" = OLDUNIT ] || {
  echo "unshelter left the overwritten ldk unit" >&2
  exit 1
}
[ "$(cat "$shelter/target/release/build/ad4m-ldk-aaaaaaaaaaaaaaaa/out")" = OLDBUILD ] || {
  echo "unshelter left the overwritten ldk build output" >&2
  exit 1
}
if [ -e "$shelter/target/release/.fingerprint/ad4m-ldk-bbbbbbbbbbbbbbbb" ]; then
  echo "unshelter kept the ldk fingerprint the sheltered compile did not have" >&2
  exit 1
fi
if [ -e "$shelter/target/release/build/ad4m-ldk-bbbbbbbbbbbbbbbb" ]; then
  echo "unshelter kept the ldk build dir the sheltered compile did not have" >&2
  exit 1
fi
[ "$(cat "$shelter/target/release/deps/libserde_json-cccccccccccccccc.rlib")" = KEPT ] || {
  echo "unshelter removed a hashed registry crate" >&2
  exit 1
}

echo "release-units tests: passed"
