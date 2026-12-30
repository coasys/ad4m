#!/usr/bin/env bash
# CircleCI's browser-live job: does the Coasys browser still work with this checkout? It
#   1. builds the browser's web app against this checkout (scripts/build-browser.sh web, on the
#      development universe),
#   2. type-checks the browser's page against this checkout's @coasys/ad4m and @coasys/connect (`tsc
#      --noEmit`; the rest of what the browser's own CI runs does not depend on ad4m and stays there),
#   3. starts the local universe (identity store, identity services, mail catcher, identity site,
#      link server, bootstrap store gateway) and two executors of this checkout in it, each with
#      its own ad4m-custody and a vouched identity made through the email check
#      (scripts/browser-live-world.mjs: a space shared over the link server, a token that may read
#      and one that may write),
#   4. opens the page headless against the first executor (scripts/browser-smoke.mjs): with the read
#      token it connects and is answered; with the write token it makes a record, shows it again
#      after a reload, and the second executor, which joined the shared space, gets it too.
#
#   scripts/browser-live.sh
#
# Environment:
#   BROWSER_DIR     the browser checkout (default: a folder in ~/.cache/coasys-browser, outside this
#                   checkout; see scripts/build-browser.sh)
#   AD4M_EXECUTOR   the executor to start (default: target/release/ad4m-executor)
#   AD4M_CUSTODY    the custody service (default: target/release/ad4m-custody; build it with
#                   `cargo build --release -p ad4m-custody --bin ad4m-custody`)
#   AD4M_IDENTITY_STORE  the identity store (default: the newer of target/release and target/debug)
#   PORT            the port to serve the page on (default 4177; a port in use is an error)
#   AD4M_LOCAL_IDENTITY_SERVICES  the coasys/identity-services checkout, installed (default
#                   ../identity-services). The universe's services take free ports; the gateway
#                   takes the fixed port of universes.json (8787), which must be free
#   CHROME          the Chrome the smoke test uses. Without it, the browser's scripts/lib.mjs
#                   takes /usr/bin/chromium or /opt/google/chrome/google-chrome, and with neither
#                   the Chromium of the browser's own Playwright, which this script installs
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
export PORT="${PORT:-4177}"
# The served page (the browser's scripts/serve.sh) takes this checkout's @coasys packages, as the release build does.
export AD4M_DIR="$root"
executor="${AD4M_EXECUTOR:-$root/target/release/ad4m-executor}"
custody="${AD4M_CUSTODY:-$root/target/release/ad4m-custody}"

fail() {
  echo "browser-live: $*" >&2
  exit 1
}
[ -f "$executor" ] || fail "no executor at $executor: build it, or set AD4M_EXECUTOR"
[ -f "$custody" ] || fail "no custody service at $custody: build it, or set AD4M_CUSTODY"
[ "$(tr -d '[:space:]' <"$root/seeds/default-universe.txt")" = development ] || fail "browser-live runs on the development universe"

echo "── browser-live: build the web app"
"$root/scripts/build-browser.sh" web
# The folder build-browser.sh built in: BROWSER_DIR, or its default, the cache folder of the pin.
browser="${BROWSER_DIR:-${XDG_CACHE_HOME:-$HOME/.cache}/coasys-browser/$(tr -d '[:space:]' <"$root/browser.ref")}"
case "$browser" in
  /*) ;;
  *) browser="$PWD/$browser" ;;
esac
browser="$(cd "$browser" && pwd)"
export BROWSER_DIR="$browser"

# The browser's scripts/lib.mjs launches CHROME or a system Chrome, else Playwright's own Chromium.
if [ -z "${CHROME:-}" ] && [ ! -f /usr/bin/chromium ] && [ ! -f /opt/google/chrome/google-chrome ]; then
  echo "── browser-live: install the Chromium of the browser's Playwright"
  # Playwright's host check knows no package names of a newer Ubuntu; the launch checks the libraries.
  (cd "$browser/web" && PLAYWRIGHT_SKIP_VALIDATE_HOST_REQUIREMENTS=1 pnpm exec playwright install chromium)
fi

world="$(mktemp -d)"
cleanup() {
  local status=$?
  # A process of the world that outlives stop would hold its ports on the runner: the job fails.
  if [ -f "$world/world.json" ] && ! AD4M_WORLD="$world" node "$root/scripts/browser-live-world.mjs" stop; then
    echo "browser-live: the world did not stop" >&2
    status=1
  fi
  (cd "$browser" && bash scripts/serve.sh stop) || true
  # A failed run keeps the logs of the universe and its executors (TEST_ARTIFACTS in CI), but not
  # world.json or the state folder's secrets: those hold the world's credentials.
  if [ "$status" -ne 0 ] && [ -n "${TEST_ARTIFACTS:-}" ]; then
    mkdir -p "$TEST_ARTIFACTS/browser-live"
    cp -r "$world"/universe/logs "$TEST_ARTIFACTS/browser-live/" 2>/dev/null || true
  fi
  rm -rf "$world"
  exit "$status"
}
trap cleanup EXIT

unset NODE_ENV
cd "$browser"
(cd web && CI=true pnpm install --frozen-lockfile)

echo "── browser-live: the page against this checkout's SDK"
(cd web && pnpm exec tsc --noEmit)
bash scripts/serve.sh

echo "── browser-live: the link server"
# The link server is not part of the browser build: build it from this checkout. The universe
# builds it only when link-server/dist is missing, and an older one would lack this commit's changes.
(cd "$root" && CI=true pnpm install --frozen-lockfile --filter @coasys/link-server && pnpm --filter @coasys/link-server build)

echo "── browser-live: the page against this checkout's executors"
# The world folder must be empty: the universe makes its state folder in it.
AD4M_WORLD="$world" AD4M_EXECUTOR="$executor" AD4M_CUSTODY="$custody" node "$root/scripts/browser-live-world.mjs" start
node "$root/scripts/browser-smoke.mjs" "$browser" "$PORT" "$world"
