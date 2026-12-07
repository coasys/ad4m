#!/usr/bin/env bash
# clippy-snapshot.sh: a snapshot miss writes stubs and no stamp; a hit keeps
# the real outputs; an existing dapp/dist is not replaced. No snapshot compile.
# Run: bash .circleci/scripts/clippy-snapshot.test.sh
set -euo pipefail

ROOT=$(cd "$(dirname "$0")/../.." && pwd)
SCRIPT="$ROOT/.circleci/scripts/clippy-snapshot.sh"
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT

cat > "$TMP/snap.sh" << 'EOF'
#!/usr/bin/env bash
# The real snapshot script cds into rust-executor before it writes.
cd rust-executor
code=$(cat "$SNAPSHOT_FAKE_CODE")
if [[ "$code" == 0 ]]; then
  printf 'real snapshot\n' > CUSTOM_DENO_SNAPSHOT.bin
  printf 'pub static RESIDUAL_LAZY_ESM_SOURCES: &[(&str, &str)] = &[];\n' > CUSTOM_DENO_SNAPSHOT.residual_esm.rs
  printf 'pub static RESIDUAL_LAZY_JS_SOURCES: &[(&str, &str)] = &[];\n' > CUSTOM_DENO_SNAPSHOT.residual_js.rs
  printf 'deadbeef real\n' > CUSTOM_DENO_SNAPSHOT.inputs
fi
exit "$code"
EOF

run_at() {
  local dir=$1 code=$2
  mkdir -p "$dir/rust-executor"
  printf '%s\n' "$code" > "$dir/code"
  SNAPSHOT_FAKE_CODE="$dir/code" \
    CLIPPY_SNAPSHOT_ROOT="$dir" \
    SNAPSHOT_SCRIPT="$TMP/snap.sh" \
    bash "$SCRIPT"
}

# Miss: stubs, no stamp, and the tables are valid Rust.
miss=$TMP/miss
mkdir -p "$miss/rust-executor"
printf 'old stamp\n' > "$miss/rust-executor/CUSTOM_DENO_SNAPSHOT.inputs"
run_at "$miss" 2
[[ ! -e "$miss/rust-executor/CUSTOM_DENO_SNAPSHOT.inputs" ]] || {
  echo "miss left a stamp" >&2
  exit 1
}
[[ "$(cat "$miss/rust-executor/CUSTOM_DENO_SNAPSHOT.bin")" == "clippy snapshot stub" ]]
grep -q 'pub static RESIDUAL_LAZY_ESM_SOURCES: \&\[(&' "$miss/rust-executor/CUSTOM_DENO_SNAPSHOT.residual_esm.rs"
grep -q 'pub static RESIDUAL_LAZY_JS_SOURCES: \&\[(&' "$miss/rust-executor/CUSTOM_DENO_SNAPSHOT.residual_js.rs"
[[ "$(cat "$miss/dapp/dist/.clippy-stub")" == "clippy dapp stub" ]]
cat > "$miss/check.rs" << EOF
include!("$miss/rust-executor/CUSTOM_DENO_SNAPSHOT.residual_esm.rs");
include!("$miss/rust-executor/CUSTOM_DENO_SNAPSHOT.residual_js.rs");
fn main() {
    let _ = RESIDUAL_LAZY_ESM_SOURCES;
    let _ = RESIDUAL_LAZY_JS_SOURCES;
}
EOF
rustc --edition 2021 -o "$miss/check" "$miss/check.rs"

# Hit: the script's outputs and an existing dapp stay.
hit=$TMP/hit
mkdir -p "$hit/dapp/dist"
printf 'keep me\n' > "$hit/dapp/dist/app.js"
run_at "$hit" 0
[[ "$(cat "$hit/rust-executor/CUSTOM_DENO_SNAPSHOT.bin")" == "real snapshot" ]]
[[ "$(cat "$hit/rust-executor/CUSTOM_DENO_SNAPSHOT.inputs")" == "deadbeef real" ]]
[[ "$(cat "$hit/dapp/dist/app.js")" == "keep me" ]]
[[ ! -e "$hit/dapp/dist/.clippy-stub" ]]

# A real failure is not turned into stubs.
bad=$TMP/bad
if run_at "$bad" 7; then
  echo "exit 7 was swallowed" >&2
  exit 1
fi
[[ ! -e "$bad/rust-executor/CUSTOM_DENO_SNAPSHOT.bin" ]]
[[ ! -d "$bad/dapp" ]]

echo "clippy-snapshot tests: passed"
