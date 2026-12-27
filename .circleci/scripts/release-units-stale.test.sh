#!/usr/bin/env bash
# A function body changes between two builds on one target. The first build's
# unit is still the newest slot. save, with the start marker build writes,
# must not archive it. restore's fresh stamp must not make Cargo run the old
# body. Run: bash .circleci/scripts/release-units-stale.test.sh
set -euo pipefail

ROOT=$(cd "$(dirname "$0")/../.." && pwd)
SCRIPT="$ROOT/.circleci/scripts/release-units.sh"
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT

unset CARGO_TARGET_DIR
unset RELEASE_UNITS_SINCE
export CARGO_NET_OFFLINE=true
export CARGO_TERM_COLOR=never

mkdir -p "$TMP/identity/src" "$TMP/identity/tests" "$TMP/literal/src"
cat > "$TMP/Cargo.toml" << 'EOF'
[workspace]
resolver = "2"
members = ["identity", "literal"]
EOF
cat > "$TMP/identity/Cargo.toml" << 'EOF'
[package]
name = "ad4m-identity-core"
version = "0.1.0"
edition = "2021"
EOF
cat > "$TMP/literal/Cargo.toml" << 'EOF'
[package]
name = "ad4m-literal"
version = "0.1.0"
edition = "2021"
EOF
cat > "$TMP/literal/src/lib.rs" << 'EOF'
pub fn ready() -> bool {
    true
}
EOF
cat > "$TMP/identity/src/lib.rs" << 'EOF'
pub fn body() -> i32 {
    1
}
EOF

cd "$TMP"
cargo build --release -p ad4m-identity-core
mapfile -t units < <(find target/release/.fingerprint -name 'lib-ad4m_identity_core' -type f)
[ "${#units[@]}" -eq 1 ] || {
  echo "expected one identity-core lib unit, found ${#units[@]}" >&2
  exit 1
}
unit=${units[0]}
# The marker has to be strictly newer than that unit. stat is whole seconds.
for _ in 1 2 3 4 5; do
  touch target/release/.release-units-since
  mark=$(stat -c %Y target/release/.release-units-since)
  old=$(stat -c %Y "$unit")
  [ "$old" -lt "$mark" ] && break
  sleep 1
done
[ "$old" -lt "$mark" ] || { echo "unit mtime $old is not before the marker $mark" >&2; exit 1; }

# This build produces a different crate. It does not recompile identity-core,
# so the old function body stays the newest slot for that crate.
cargo build --release -p ad4m-literal

# The checked-out source now has a different function body. The struct did
# not change, so a reused unit still links.
cat > "$TMP/identity/src/lib.rs" << 'EOF'
pub fn body() -> i32 {
    2
}
EOF
cat > "$TMP/identity/tests/body.rs" << 'EOF'
#[test]
fn body_is_current() {
    let got = ad4m_identity_core::body();
    assert_eq!(got, 2, "stale unit returned {got}");
}
EOF

stale=$(basename "$(dirname "$unit")")
stale=${stale##*-}
mapfile -t lits < <(find target/release/.fingerprint -name 'lib-ad4m_literal' -type f)
[ "${#lits[@]}" -eq 1 ] || {
  echo "expected one literal lib unit, found ${#lits[@]}" >&2
  exit 1
}
fresh=$(basename "$(dirname "${lits[0]}")")
fresh=${fresh##*-}

tar=$TMP/units.tar
bash "$SCRIPT" save "$tar"
list=$TMP/list
tar -tf "$tar" > "$list"
if grep -q "$stale" "$list"; then
  echo "stale identity-core unit $stale was archived" >&2
  exit 1
fi
grep -q "$fresh" "$list" || {
  echo "the unit this build produced ($fresh) was not archived" >&2
  exit 1
}

rm -rf target
bash "$SCRIPT" restore "$tar"
mv release-units/target target
# The test checkout is older than restore's stamp, which is what makes Cargo
# trust an archived unit. Every source file, not the restored outputs.
find . -path ./target -prune -o -path ./release-units -prune -o -type f -exec touch -d '2020-01-01' {} +
cargo test --release -p ad4m-identity-core --test body

echo "release-units stale-body test: passed"
