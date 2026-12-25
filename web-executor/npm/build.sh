#!/usr/bin/env bash
# Builds @coasys/ad4m-executor: the web executor for the browser, then the assets Connect fetches,
# into web-executor/npm/dist. Needs the wasm-bindgen CLI at the Cargo.lock version (see
# scripts/web-executor/build.sh). From anywhere: bash web-executor/npm/build.sh
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
cd "$ROOT"
bash scripts/web-executor/build.sh web
pnpm --filter @coasys/web-executor-js install --frozen-lockfile
rm -rf web-executor/npm/dist
NODE_ENV=production node connect/scripts/build_web_executor_assets.js web-executor/npm/dist
