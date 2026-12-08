#!/usr/bin/env bash
# The web executor's real-browser e2e (phase A5): headless Chromium through playwright-core,
# the browser build served from a local static server. From the repo root:
#   bash scripts/web-executor/e2e.sh
#
# What it does first, each step only when its output is missing:
#   - `build.sh web` (web-executor/pkg/web; needs the wasm-bindgen CLI of Cargo.lock's version);
#     E2E_REBUILD=1 rebuilds it anyway (after a Rust change);
#   - playwright-core and node-turn into $E2E_DEPS (default ~/.cache/ad4m-web-e2e),
#     outside the repo (node-turn is test 5's local TURN relay);
#   - web-executor/js: `npm ci` (brotli-wasm, the Worker's brotli fallback);
#   - link-server: `npm ci && npm run build` (esbuild for the bundles, and test 4/5's server).
# The browser: $CHROMIUM, else playwright's own Chromium (`npx playwright install chromium`
# in $E2E_DEPS), else `chromium`/`google-chrome` on the PATH.
#
# Test 4 (neighbourhood through the link-server) also needs server-link-language's deps
# (`pnpm install` at the root) and the ad4m-ldk build; without them it SKIPs with the reason.
# In Chromium its commits go through the Worker's Wasm brotli (web-executor/js/brotli-shim.ts).
#
# Env passed through to run.mjs: E2E_ONLY, E2E_HEADED, E2E_VERBOSE, E2E_CORE_LOG, CHROMIUM.
# Not run by CI: no CI job provisions a Chromium browser; run this script locally.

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
if [ ! -f "$DEPS/node_modules/node-turn/package.json" ]; then
    npm install --prefix "$DEPS" --no-audit --no-fund node-turn
fi

if [ ! -f web-executor/js/node_modules/brotli-wasm/package.json ]; then
    (cd web-executor/js && npm ci --no-audit --no-fund)
fi

if [ ! -f link-server/dist/index.js ] || [ ! -d link-server/node_modules/esbuild ]; then
    (cd link-server && npm ci --no-audit --no-fund && npm run build)
fi

E2E_DEPS="$DEPS" exec node tests/web-executor/e2e/run.mjs
