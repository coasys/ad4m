#!/usr/bin/env bash
# Files the Rust compile embeds, for the clippy job, which does not wait for
# `build`.
#
# The Deno snapshot is restored from the host-wide cache when one matches
# these inputs. A miss does not compile: SNAPSHOT_NO_BUILD makes
# build-deno-snapshot.sh exit 2 and write nothing, and this script then
# writes the empty residual tables `include!` expects and a dummy snapshot
# blob, and deletes any stamp. A stamp would make the next real build embed
# the stubs. The statics match rust-executor/src/bin/generate_snapshot.rs.
#
# `dapp/dist` is created only when it is missing. A dist a previous build
# left in this workdir is left alone. `build` runs `pnpm build-dapp` before
# it compiles, so a stub here cannot become the executor's dapp.
#
#   CLIPPY_SNAPSHOT_ROOT   directory to treat as the repo root (tests)
#   SNAPSHOT_SCRIPT        snapshot script to run (tests)
set -euo pipefail

root=${CLIPPY_SNAPSHOT_ROOT:-$(cd "$(dirname "$0")/../.." && pwd)}
cd "$root"
script=${SNAPSHOT_SCRIPT:-rust-executor/scripts/build-deno-snapshot.sh}

set +e
SNAPSHOT_NO_BUILD=1 bash "$script"
rc=$?
set -e

if [[ "$rc" -eq 2 ]]; then
  rm -f rust-executor/CUSTOM_DENO_SNAPSHOT.inputs
  write_table() {
    local file=$1 name=$2
    cat > "rust-executor/$file" << EOF
// Compile-only stub written by .circleci/scripts/clippy-snapshot.sh.
// The Deno snapshot was not cached. This is not stamped: the next real
// build must compile the snapshot rather than embed these empty tables.
pub static ${name}: &[(&str, &str)] = &[];
EOF
  }
  write_table CUSTOM_DENO_SNAPSHOT.residual_esm.rs RESIDUAL_LAZY_ESM_SOURCES
  write_table CUSTOM_DENO_SNAPSHOT.residual_js.rs RESIDUAL_LAZY_JS_SOURCES
  # include_bytes! only needs the file to exist and be non-empty.
  printf 'clippy snapshot stub\n' > rust-executor/CUSTOM_DENO_SNAPSHOT.bin
elif [[ "$rc" -ne 0 ]]; then
  exit "$rc"
fi

if [[ ! -d dapp/dist ]]; then
  mkdir -p dapp/dist
  printf 'clippy dapp stub\n' > dapp/dist/.clippy-stub
fi
