#!/usr/bin/env bash
# The web executor's reliability run (tests/web-executor/e2e/reliability.mjs): one session in a
# real headless Chromium against a real staging neighbourhood — fresh start, join, sync,
# reload ×3, second tab, frozen leader, add a link — one PASS/FAIL/BLOCKED line per step.
# From the repo root:
#   bash scripts/web-executor/reliability.sh
#
# Same preparation as e2e.sh (each step only when its output is missing; E2E_REBUILD=1 rebuilds
# the Wasm). Needs the network (language stores, link-staging.ad4m.dev). Env: see the header of
# reliability.mjs (RELIABILITY_NH, RELIABILITY_ROOM, RELIABILITY_REPORT, ...).
# Not run by CI yet: no CI job provisions a Chromium browser, and the staging server is shared.

set -euo pipefail

ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
cd "$ROOT"
DEPS="${E2E_DEPS:-$HOME/.cache/ad4m-web-e2e}"
PLAYWRIGHT_VERSION="${PLAYWRIGHT_VERSION:-1.63.0}"

if [ "${E2E_REBUILD:-0}" = 1 ] || [ ! -f web-executor/pkg/web/web_executor_bg.wasm ]; then
    bash scripts/web-executor/build.sh web
fi

mkdir -p "$DEPS"
[ -f "$DEPS/package.json" ] || echo '{"private": true}' >"$DEPS/package.json"
if [ ! -f "$DEPS/node_modules/playwright-core/package.json" ]; then
    npm install --prefix "$DEPS" --no-audit --no-fund "playwright-core@$PLAYWRIGHT_VERSION"
fi
if [ ! -f web-executor/js/node_modules/brotli-wasm/package.json ]; then
    (cd web-executor/js && npm ci --no-audit --no-fund)
fi
if [ ! -d link-server/node_modules/esbuild ]; then
    (cd link-server && npm ci --no-audit --no-fund)
fi

E2E_DEPS="$DEPS" exec node tests/web-executor/e2e/reliability.mjs
