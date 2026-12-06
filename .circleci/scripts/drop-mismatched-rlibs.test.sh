#!/usr/bin/env bash
# drop-mismatched-rlibs.sh against a fake target/. No Rust build.
# A client whose metadata window is in the registry file stays. A mismatched
# client is deleted, including an older rmeta of the same crate, and so is a
# crate that links the dropped one. An older rmeta of a crate whose newest
# rmeta is over the full-scan limit is left in place (the executor).
# Run: bash .circleci/scripts/drop-mismatched-rlibs.test.sh
set -euo pipefail

ROOT=$(cd "$(dirname "$0")/../.." && pwd)
SCRIPT="$ROOT/.circleci/scripts/drop-mismatched-rlibs.sh"
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT

cd "$TMP"
mkdir -p target/release/deps target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb
echo fingerprint > target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor

python3 - << 'PY'
import os

good = b"AAAAAAAAAAAAA"
bad = b"BBBBBBBBBBBBB"
ident = b"CCCCCCCCCCCCC"
trailer = b"\x00\x02\x11"
serde_hash = b"56abb26d57572ec9"
exec_hash = b"bbbbbbbbbbbbbbbb"
deps = "target/release/deps"

def write(name, data):
    with open(os.path.join(deps, name), "wb") as handle:
        handle.write(data)

write("libserde-56abb26d57572ec9.rmeta", b"serde-file-" + good + b"-end")
# A `-HASH` without the metadata trailer must not drop the client, even when
# the bytes before it are absent from serde. The real reference follows it.
write(
    "libad4m_client-aaaaaaaaaaaaaaaa.rmeta",
    bad + b"xxxx-" + serde_hash + good + trailer + b"-" + serde_hash,
)
write("libad4m_client-aaaaaaaaaaaaaaaa.rlib", b"KEEP")
write(
    "libad4m_client-dddddddddddddddd.rmeta",
    bad + trailer + b"-" + serde_hash,
)
write(
    "libad4m_executor-bbbbbbbbbbbbbbbb.rmeta",
    bad + trailer + b"-" + serde_hash + ident + (b"x" * 80),
)
write("libad4m_executor-bbbbbbbbbbbbbbbb.rlib", b"DROP")
write("ad4m_executor-bbbbbbbbbbbbbbbb.d", b"DROPDEP")
# Older than bbbb. bbbb is over the full-scan limit, so this historical
# rmeta is not read. A mismatched one of the executor's size must not make
# the build open every previous executor rmeta.
write(
    "libad4m_executor-cccccccccccccccc.rmeta",
    bad + trailer + b"-" + serde_hash + b"old-executor",
)
os.utime(os.path.join(deps, "libad4m_executor-cccccccccccccccc.rmeta"), (1, 1_000_000))
os.utime(os.path.join(deps, "libad4m_executor-bbbbbbbbbbbbbbbb.rmeta"), (1, 2_000_000))
write(
    "libidentity_store-eeeeeeeeeeeeeeee.rmeta",
    ident + trailer + b"-" + exec_hash,
)
write("libidentity_store-eeeeeeeeeeeeeeee.rlib", b"DROP2")
write("libother-9999999999999999.rlib", b"REG")
os.utime(os.path.join(deps, "libad4m_client-dddddddddddddddd.rmeta"), (1, 1_000_000))
os.utime(os.path.join(deps, "libad4m_client-aaaaaaaaaaaaaaaa.rmeta"), (1, 2_000_000))
PY

# bbbb is the big crate (over this limit). Clients stay under it, so every
# client rmeta is checked.
log=$TMP/drop.log
DROP_MISMATCHED_FULL_SCAN_MAX_BYTES=80 bash "$SCRIPT" 2>"$log"
# identity_store links the executor, so its files go first.
ident_line=$(grep -n 'libidentity_store-' "$log" | head -1 | cut -d: -f1)
exec_line=$(grep -n 'libad4m_executor-bbbbbbbbbbbbbbbb' "$log" | head -1 | cut -d: -f1)
[ -n "$ident_line" ] && [ -n "$exec_line" ] && [ "$ident_line" -lt "$exec_line" ] || {
  echo "dependent was not removed before the executor" >&2
  cat "$log" >&2
  exit 1
}

deps=target/release/deps
[ -f "$deps/libad4m_client-aaaaaaaaaaaaaaaa.rmeta" ]
[ "$(cat "$deps/libad4m_client-aaaaaaaaaaaaaaaa.rlib")" = KEEP ]
[ ! -e "$deps/libad4m_client-dddddddddddddddd.rmeta" ]
[ -f "$deps/libad4m_executor-cccccccccccccccc.rmeta" ]
[ ! -e "$deps/libad4m_executor-bbbbbbbbbbbbbbbb.rmeta" ]
[ ! -e "$deps/libad4m_executor-bbbbbbbbbbbbbbbb.rlib" ]
[ ! -e "$deps/ad4m_executor-bbbbbbbbbbbbbbbb.d" ]
[ ! -e "$deps/libidentity_store-eeeeeeeeeeeeeeee.rmeta" ]
[ ! -e "$deps/libidentity_store-eeeeeeeeeeeeeeee.rlib" ]
[ "$(cat "$deps/libserde-56abb26d57572ec9.rmeta")" = "serde-file-AAAAAAAAAAAAA-end" ]
[ "$(cat "$deps/libother-9999999999999999.rlib")" = REG ]
[ "$(cat target/release/.fingerprint/ad4m-executor-bbbbbbbbbbbbbbbb/lib-rust_executor)" = fingerprint ]

empty=$TMP/empty
mkdir -p "$empty"
( cd "$empty" && bash "$SCRIPT" )

echo "drop-mismatched-rlibs tests: passed"
