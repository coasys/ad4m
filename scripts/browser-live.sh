#!/usr/bin/env bash
# CircleCI's browser-live job: does the Coasys browser still work with this checkout? It
#   1. builds the browser's web app against this checkout (scripts/build-browser.sh web, on the
#      development universe),
#   2. runs what the browser's own CI (.github/workflows/checks.yml) runs: typecheck, units,
#      `cargo test`, and its two page checks (scripts/check.mjs, check-harm.mjs) on the served page,
#   3. starts the executor of this checkout (target/release/ad4m-executor, from the job's
#      `restore_binaries`) as the browser's scripts/ad4m-world.mjs does, and opens the page against
#      it headless (scripts/browser-smoke.mjs).
#
#   scripts/browser-live.sh
#
# Environment:
#   BROWSER_DIR     the browser checkout (default: browser/; see scripts/build-browser.sh)
#   AD4M_EXECUTOR   the executor to start (default: target/release/ad4m-executor)
#   PORT            the port to serve the checks build on (default 4177; a port in use is an error)
#   CHROME          the Chrome the checks use (default /usr/bin/chromium; check.mjs and
#                   check-harm.mjs of the browser name that path themselves)
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
browser="${BROWSER_DIR:-$root/browser}"
case "$browser" in
  /*) ;;
  *) browser="$PWD/$browser" ;;
esac
export BROWSER_DIR="$browser"
export PORT="${PORT:-4177}"
# The checks build (the browser's scripts/serve.sh) takes this checkout's @coasys packages, as the release build does.
export AD4M_DIR="$root"
executor="${AD4M_EXECUTOR:-$root/target/release/ad4m-executor}"

fail() {
  echo "browser-live: $*" >&2
  exit 1
}
[ -f "$executor" ] || fail "no executor at $executor: build it, or set AD4M_EXECUTOR"
[ "$(tr -d '[:space:]' <"$root/seeds/default-universe.txt")" = development ] || fail "browser-live runs on the development universe"
[ -f /usr/bin/chromium ] || [ -n "${CHROME:-}" ] || fail "no Chrome: install chromium at /usr/bin/chromium (the checks of the browser name that path)"

echo "── browser-live: build the web app"
"$root/scripts/build-browser.sh" web
browser="$(cd "$browser" && pwd)"

world="$(mktemp -d)"
cleanup() {
  AD4M_WORLD="$world" node "$browser/scripts/ad4m-world.mjs" stop 2>/dev/null || true
  (cd "$browser" && bash scripts/serve.sh stop) || true
  rm -rf "$world"
}
trap cleanup EXIT

unset NODE_ENV
cd "$browser"
(cd web && CI=true pnpm install --frozen-lockfile)

echo "── browser-live: the browser's checks"
(cd web && pnpm exec tsc --noEmit)
node scripts/units.mjs
cargo test -q
bash scripts/serve.sh
node scripts/check.mjs
node scripts/check-harm.mjs

echo "── browser-live: the page against this checkout's executor"
# The world folder must be empty: ad4m-world.mjs makes its data folder in it.
AD4M_WORLD="$world" AD4M_EXECUTOR="$executor" node scripts/ad4m-world.mjs start
node "$root/scripts/browser-smoke.mjs" "$browser" "$PORT" "$world"
