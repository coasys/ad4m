#!/usr/bin/env bash
# Format the whole workspace, including the executor's modules.
#
# rust-executor/src/lib.rs pulls its crate roots in with `include!`, and rustfmt
# does not follow `include!`. So `cargo fmt --all` alone skips every module of
# the executor and still exits 0. This script runs rustfmt on the two roots too.
#
# Usage: scripts/fmt.sh          (format)
#        scripts/fmt.sh --check  (check only; what CI runs)
set -euo pipefail
# ${check[@]+...}: an empty array under set -u is an unbound variable in bash 3.2 (macOS).
cd "$(git rev-parse --show-toplevel)"
check=()
if [ "${1:-}" = "--check" ]; then check=(--check); fi
cargo fmt --all -- ${check[@]+"${check[@]}"}
rustfmt --edition 2021 ${check[@]+"${check[@]}"} rust-executor/src/lib_native.rs rust-executor/src/lib_wasm.rs
