#!/usr/bin/env bash
# cli/build.rs reruns when the git metadata it watches changes, and not otherwise.
# The crate is a copy of that build script in a temp repo. No ad4m target/.
# Run: bash .circleci/scripts/cli-build-rerun.test.sh
set -euo pipefail

ROOT=$(cd "$(dirname "$0")/../.." && pwd)
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT

git -C "$TMP" init -q
git -C "$TMP" config user.email test@example.com
git -C "$TMP" config user.name test

mkdir -p "$TMP/cli/src"
cp "$ROOT/cli/build.rs" "$TMP/cli/build.rs"
cat > "$TMP/cli/Cargo.toml" << 'EOF'
[package]
name = "ad4m"
version = "0.0.0"
edition = "2021"
EOF
echo 'fn main() {}' > "$TMP/cli/src/main.rs"
echo outside > "$TMP/outside.txt"
git -C "$TMP" add cli/build.rs cli/Cargo.toml cli/src/main.rs outside.txt
git -C "$TMP" commit -q -m init

export CARGO_TARGET_DIR="$TMP/target"
unset RUSTC_WRAPPER CARGO_BUILD_RUSTC_WRAPPER || true

build() {
  local log=$1
  if ! cargo build --offline --manifest-path "$TMP/cli/Cargo.toml" -v >"$log" 2>&1; then
    echo "cargo failed" >&2
    cat "$log" >&2
    exit 1
  fi
}

reran() {
  grep -q 'build-script-build' "$1"
}

expect_ran() {
  local log=$1 why=$2
  if ! reran "$log"; then
    echo "build script did not rerun: $why" >&2
    cat "$log" >&2
    exit 1
  fi
}

expect_fresh() {
  local log=$1 why=$2
  if reran "$log"; then
    echo "build script reran: $why" >&2
    cat "$log" >&2
    exit 1
  fi
}

build "$TMP/1.log"
expect_ran "$TMP/1.log" "first build"

build "$TMP/2.log"
expect_fresh "$TMP/2.log" "nothing changed"

printf '\n// edited\n' >> "$TMP/cli/src/main.rs"
build "$TMP/3.log"
expect_ran "$TMP/3.log" "tracked file inside the package"

build "$TMP/4.log"
expect_fresh "$TMP/4.log" "after the package edit"

echo edited >> "$TMP/outside.txt"
build "$TMP/5.log"
expect_ran "$TMP/5.log" "tracked file outside the package"

build "$TMP/6.log"
expect_fresh "$TMP/6.log" "after the outside edit"

echo untracked > "$TMP/untracked.txt"
build "$TMP/7.log"
expect_fresh "$TMP/7.log" "untracked file"

git -C "$TMP" commit -q --allow-empty -m loose
build "$TMP/8.log"
expect_ran "$TMP/8.log" "empty commit updates the loose branch ref"

build "$TMP/9.log"
expect_fresh "$TMP/9.log" "after the loose-ref commit"

git -C "$TMP" pack-refs --all --prune
ref=$(git -C "$TMP" symbolic-ref HEAD)
loose=$(git -C "$TMP" rev-parse --path-format=absolute --git-path "$ref")
if [ -f "$loose" ]; then
  echo "pack-refs --prune left the loose ref $loose" >&2
  exit 1
fi
# Record the packed state. The loose ref does not exist yet, so this build
# must not need it. The empty commit below only creates that file.
build "$TMP/10.log"
expect_ran "$TMP/10.log" "pack-refs rewrites packed-refs"
build "$TMP/11.log"
expect_fresh "$TMP/11.log" "packed state is settled"

git -C "$TMP" commit -q --allow-empty -m packed
build "$TMP/12.log"
expect_ran "$TMP/12.log" "empty commit creates the loose ref after pack-refs --prune"
build "$TMP/13.log"
expect_fresh "$TMP/13.log" "after the packed-ref commit"

rm "$TMP/outside.txt"
build "$TMP/14.log"
expect_ran "$TMP/14.log" "deleted tracked file is still in the previous dep-info"

build "$TMP/15.log"
expect_fresh "$TMP/15.log" "the deleted path is not emitted again"

echo "cli build.rs rerun tests: passed"
