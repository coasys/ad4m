#!/usr/bin/env bash
# Save and restore the non-test release units `build` compiles, so a later job
# can link them instead of compiling ad4m-executor again.
#
# `cargo test -p ad4m --release` needs the normal rust_executor rlib. The
# rust-tests job does not have it: nextest compiles that crate only as a
# cfg(test) harness (there is no rust-executor/tests/ crate that links the
# rlib). The rlib `build` produced is the one to reuse. It is fresh for this
# commit only when Cargo's mtime checks agree. The test job checks out before
# it restores, which makes every source newer than the dep-info, so `restore`
# sets every restored file's mtime to the same instant, now (after that
# checkout, before the next one). Cargo treats a dependency output newer than
# the unit that links it as stale, and an equal mtime as fresh. A day-ahead
# mtime would still look newer than the next job's checkout and that job would
# link this commit's rlib.
#
# Usage, from the repo root:
#   release-units.sh save  <tar>
#   release-units.sh restore <tar>
set -euo pipefail

# Workspace packages whose release rlib or bin the crate tests link, plus the
# path crates the executor's rlib was built against. A stale checkout mtime on
# any of them marks the executor stale.
packages=(
  ad4m-executor
  ad4m
  ad4m-client
  ad4m-identity-client
  identity-store
  ad4m-literal
  ad4m-hash-chain
  ad4m-identity-core
  ad4m-ldk
  ad4m-model-derive
)

# Non-test unit files inside a fingerprint directory. `test-*` is the cfg(test)
# harness, a different compile, and is not reusable here.
is_unit_file() {
  case "$1" in
    lib-* | bin-* | example-* | run-build-script-* | build-script-*) return 0 ;;
    *) return 1 ;;
  esac
}

# Newest fingerprint directory of each non-test unit, then the deps and build
# outputs named with that directory's hash.
collect() {
  local pkg dir base hash name slot mtime prev_m
  local fp=target/release/.fingerprint
  declare -A newest_m newest_dir
  for pkg in "${packages[@]}"; do
    for dir in "$fp/$pkg"-*; do
      [ -d "$dir" ] || continue
      base=$(basename "$dir")
      hash=${base##*-}
      name=${base%-"$hash"}
      [[ "$name" == "$pkg" && "$hash" =~ ^[0-9a-f]{16}$ ]] || continue
      for slot in "$dir"/*; do
        [ -f "$slot" ] || continue
        is_unit_file "$(basename "$slot")" || continue
        # The unit file's mtime, not the directory's. Rewriting a unit in
        # place does not change the directory mtime, and a directory created
        # later for an older feature set would otherwise win.
        mtime=$(stat -c %Y "$slot")
        slot=$(basename "$slot")
        prev_m=${newest_m[$pkg:$slot]:-}
        if [[ -z "$prev_m" || "$mtime" -gt "$prev_m" ]]; then
          newest_m[$pkg:$slot]=$mtime
          newest_dir[$pkg:$slot]=$dir
        fi
      done
    done
  done

  declare -A seen
  local key dep slot_name crate extra
  for key in "${!newest_dir[@]}"; do
    dir=${newest_dir[$key]}
    pkg=${key%%:*}
    base=$(basename "$dir")
    hash=${base##*-}
    [ -n "${seen[$dir]:-}" ] || {
      seen[$dir]=1
      find "$dir" -type f -print
    }
    if [ -d "target/release/deps" ]; then
      for dep in target/release/deps/*"$hash"*; do
        [ -f "$dep" ] || continue
        # The hash is its own token, not a substring of a longer one.
        [[ "$dep" =~ (^|[^0-9a-f])$hash([^0-9a-f]|$) ]] || continue
        echo "$dep"
      done
    fi
    if [ -d "target/release/build/$pkg-$hash" ]; then
      find "target/release/build/$pkg-$hash" -type f -print
    fi
    # cdylib+rlib crates (ad4m-ldk) emit unhashed artifacts. The fingerprint
    # hash is not in the filename, so the glob above misses them. Restoring
    # the fingerprint without the rlib makes Cargo treat the unit as fresh
    # and rustc then fails with "can't find crate".
    slot_name=${key#*:}
    case "$slot_name" in
      lib-*)
        crate=${slot_name#lib-}
        for extra in \
          "target/release/deps/lib${crate}.rlib" \
          "target/release/deps/lib${crate}.so" \
          "target/release/deps/lib${crate}.dylib" \
          "target/release/deps/lib${crate}.rmeta" \
          "target/release/deps/${crate}.d" \
          "target/release/deps/lib${crate}.d"
        do
          if [ -f "$extra" ]; then
            echo "$extra"
          fi
        done
        ;;
    esac
  done

  local bin
  for bin in ad4m ad4m-executor identity-store examples/holder; do
    if [ -e "target/release/$bin" ]; then
      echo "target/release/$bin"
    fi
  done
}

save() {
  local dest=$1 list
  list=$(mktemp)
  # shellcheck disable=SC2312
  collect | sort -u > "$list"
  if [ ! -s "$list" ]; then
    echo "release-units: nothing to save (no release units under target/)" >&2
    rm -f "$list"
    exit 1
  fi
  echo "release-units: packing $(wc -l < "$list" | tr -d ' ') files"
  mkdir -p "$(dirname "$dest")"
  tar -cf "$dest.tmp" -T "$list"
  mv "$dest.tmp" "$dest"
  echo "release-units: saved $(wc -l < "$list" | tr -d ' ') files ($(du -h "$dest" | cut -f1)) to $dest"
  rm -f "$list"
}

restore() {
  local src=$1 f stamp
  [ -s "$src" ] || { echo "release-units: missing $src" >&2; exit 1; }
  tar -xf "$src"
  # One stamp for every file. See the header.
  stamp=$(date +%Y-%m-%dT%H:%M:%S)
  while IFS= read -r f; do
    if [ -f "$f" ]; then
      touch -d "$stamp" "$f"
    fi
  done < <(tar -tf "$src")
  echo "release-units: restored $(tar -tf "$src" | wc -l | tr -d ' ') entries from $src"
}

case "${1:-}" in
  save) save "${2:?}" ;;
  restore) restore "${2:?}" ;;
  *) echo "usage: release-units.sh save|restore <tar>" >&2; exit 2 ;;
esac
