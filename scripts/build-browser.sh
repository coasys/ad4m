#!/usr/bin/env bash
# Builds one target of the Coasys browser (the commit of coasys/coasys-browser that `browser.ref`
# pins, checked out in ~/.cache/coasys-browser/<commit>) against the ad4m code of this checkout. The
# release workflows, the PR check, CircleCI's browser-live job and a developer all run this script. A
# folder without a web/package.json (the browser has no package.json at its root) is filled with a
# clone of the pinned commit (scripts/fetch-browser.sh). The checkout must lie outside this one: pnpm
# looks upward for a workspace file, and inside this checkout it would install ad4m's workspace instead
# of the browser's. The browser's own releases are the browser's: this script only calls its entry script.
#
#   scripts/build-browser.sh <web|electron-linux|electron-mac|...>
#
# The target goes to the browser's scripts/release.sh as it is: the browser decides which targets
# exist. This script knows the OS each electron target builds on, and checks the build of the targets
# listed in scripts/check-browser-build.sh.
#
# The ad4m JS packages the browser imports (@coasys/ad4m from core/, @coasys/connect from
# connect-lib/) are built first, and the browser is told where they are (AD4M_DIR). The desktop
# app carries the executor and custody binaries built from this checkout.
#
# A build belongs to one universe, development, staging or production, which the default universe of
# the checkout names (seeds/default-universe.txt; scripts/universe-seed.cjs seals it for a staging or
# production release, and the committed default is development's). This script gives it to the
# browser as COASYS_UNIVERSE, so the app's name, application id and identity site are the universe's.
# Nothing in the build reads the universe from anywhere else. The build fails when the executor in the
# app does not hold the universe's seed, or when what was built is not the universe's
# (scripts/check-browser-build.sh).
#
# The browser's wasm engine needs the wasm-bindgen CLI of the version its Cargo.lock pins. One on PATH
# at that version is used; otherwise the release is downloaded once into
# ${XDG_CACHE_HOME:-~/.cache}/wasm-bindgen-<version>.
#
# The files to release are copied to target/browser/<target>/.
#
# Environment:
#   BROWSER_DIR      the browser checkout (default: ${XDG_CACHE_HOME:-~/.cache}/coasys-browser/<commit of
#                    browser.ref>; a relative path is read from the folder you run the script in; a
#                    folder inside this checkout is refused). A checkout at another commit than
#                    browser.ref is built with a warning, and fails in CI (CI=true)
#   BROWSER_REPO     where scripts/fetch-browser.sh clones from (default: the browser's GitHub repository)
#   AD4M_EXECUTOR    electron: the executor to package (default target/release/ad4m-executor, from
#                    `pnpm build-libs`)
#   AD4M_CUSTODY     electron: the ad4m-custody to package (default: built here)
#   VERSION          the release version of the app (default: the version of this checkout)
#
# Signing. A build is unsigned unless these are set:
#   electron-mac  CSC_LINK, CSC_KEY_PASSWORD, APPLE_ID, APPLE_APP_SPECIFIC_PASSWORD, APPLE_TEAM_ID
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
browser="${BROWSER_DIR:-}"
# The script changes directory: a relative path must name the same place afterwards.
case "$browser" in
  "" | /*) ;;
  *) browser="$PWD/$browser" ;;
esac
custody="${AD4M_CUSTODY:-}"
case "$custody" in
  "" | /*) ;;
  *) custody="$PWD/$custody" ;;
esac
target="${1:-}"

fail() {
  echo "build-browser: $*" >&2
  exit 1
}

case "$target" in
  web) ;;
  electron-linux) [ "$(uname -s)" = Linux ] || fail "electron-linux builds on Linux" ;;
  electron-mac) [ "$(uname -s)" = Darwin ] || fail "electron-mac builds on macOS" ;;
  # A Windows target (electron-windows) comes with its checks in check-browser-build.sh.
  *) fail "usage: build-browser.sh <web|electron-linux|electron-mac>" ;;
esac

pin="$(tr -d '[:space:]' <"$root/browser.ref")"
case "$pin" in
  *[!0-9a-f]* | "") fail "browser.ref does not hold a commit hash" ;;
esac
[ -n "$browser" ] || browser="${XDG_CACHE_HOME:-$HOME/.cache}/coasys-browser/$pin"
case "$browser" in
  /*) ;;
  *) browser="$PWD/$browser" ;; # a relative XDG_CACHE_HOME
esac
root_physical="$(cd "$root" && pwd -P)"
case "$browser/" in
  "$root/"* | "$root_physical/"*)
    fail "the browser checkout $browser is inside this checkout: pnpm would install the ad4m workspace there instead of the browser's own. Use a folder outside of it (BROWSER_DIR)"
    ;;
esac
"$root/scripts/fetch-browser.sh" "$browser" "$pin"
browser="$(cd "$browser" 2>/dev/null && pwd)" || fail "BROWSER_DIR ${BROWSER_DIR:-} is not a directory"
browser_head="$(git -C "$browser" rev-parse HEAD 2>/dev/null || true)"
if [ "$browser_head" != "$pin" ]; then
  if [ "${CI:-}" = true ]; then
    fail "$browser is at ${browser_head:-no commit}, but browser.ref pins $pin"
  fi
  echo "build-browser: warning: $browser is at ${browser_head:-no commit}, but browser.ref pins $pin" >&2
fi
[ -f "$browser/scripts/release.sh" ] || fail "$browser has no scripts/release.sh"

# The browser's engine needs the wasm-bindgen CLI of the release its Cargo.lock pins: the CLI refuses
# a wasm file of another schema version. A CLI on PATH at that version is used; otherwise the release
# is downloaded once into the cache.
bindgen="$(awk '/^name = "wasm-bindgen"$/{getline; gsub(/[^0-9.]/,"",$3); print $3; exit}' "$browser/Cargo.lock" 2>/dev/null || true)"
[ -n "$bindgen" ] || fail "$browser/Cargo.lock names no wasm-bindgen"
if [ "$(wasm-bindgen --version 2>/dev/null)" != "wasm-bindgen $bindgen" ]; then
  bindgen_dir="${XDG_CACHE_HOME:-$HOME/.cache}/wasm-bindgen-$bindgen"
  if [ ! -x "$bindgen_dir/wasm-bindgen" ]; then
    case "$(uname -sm)" in
      "Linux x86_64") triple=x86_64-unknown-linux-musl ;;
      "Darwin arm64") triple=aarch64-apple-darwin ;;
      *) fail "no wasm-bindgen $bindgen release for $(uname -sm): install wasm-bindgen-cli $bindgen" ;;
    esac
    echo "── build-browser: download wasm-bindgen $bindgen"
    rm -rf "$bindgen_dir.part"
    mkdir -p "$bindgen_dir.part"
    curl -fsSL "https://github.com/rustwasm/wasm-bindgen/releases/download/$bindgen/wasm-bindgen-$bindgen-$triple.tar.gz" |
      tar xz -C "$bindgen_dir.part" --strip-components=1
    rm -rf "$bindgen_dir"
    mv "$bindgen_dir.part" "$bindgen_dir"
  fi
  export PATH="$bindgen_dir:$PATH"
  # Each bash script of the build would run BASH_ENV first, and CircleCI's puts its own PATH (with
  # its own wasm-bindgen) back in front. This shell already ran it.
  unset BASH_ENV
fi

cargo_target="${CARGO_TARGET_DIR:-$root/target}"
case "$cargo_target" in
  /*) ;;
  *) cargo_target="$PWD/$cargo_target" ;;
esac
out="$root/target/browser/$target"

# The universe of this build is the default universe of the checkout. A COASYS_UNIVERSE from outside
# may only agree with it.
universe="$(node -e 'const u = require(process.argv[1]); console.log(u.parseDefault(require("fs").readFileSync(u.DEFAULT_FILE, "utf8")))' "$root/scripts/universe-seed.cjs")" ||
  fail "seeds/default-universe.txt names no universe"
if [ -n "${COASYS_UNIVERSE:-}" ] && [ "$COASYS_UNIVERSE" != "$universe" ]; then
  fail "COASYS_UNIVERSE is $COASYS_UNIVERSE, and seeds/default-universe.txt of this checkout names $universe: a build has the universe of its seed"
fi
export COASYS_UNIVERSE="$universe"

# Checked before the long builds, so that a missing input says so at once.
case "$target" in
  electron-*)
    executor="${AD4M_EXECUTOR:-$cargo_target/release/ad4m-executor}"
    [ -f "$executor" ] || fail "no executor at $executor: build it with 'pnpm build-libs', or set AD4M_EXECUTOR"
    executor="$(cd "$(dirname "$executor")" && pwd)/$(basename "$executor")"
    # The executor in the app compiles in the seed of this universe, and no other.
    node "$root/scripts/universe-seed.cjs" check "$executor" "$universe" || fail "the executor $executor is not a $universe build"
    [ -z "$custody" ] || [ -f "$custody" ] || fail "AD4M_CUSTODY names $custody, and there is nothing there"
    ;;
esac

# The ad4m install rewrites the lockfile. Put it back, whatever happens.
backup="$(mktemp -d)"
cp "$root/pnpm-lock.yaml" "$backup/pnpm-lock.yaml"
restore() {
  cp "$backup/pnpm-lock.yaml" "$root/pnpm-lock.yaml"
  rm -rf "$backup"
}
trap restore EXIT

export HUSKY=0
# The builds need devDependencies, which pnpm skips under NODE_ENV=production; vite sets its own mode.
unset NODE_ENV
# The browser pins its own pnpm version in `packageManager`; ad4m's differs.
export npm_config_manage_package_manager_versions=true

echo "── build-browser: ad4m client packages"
(
  cd "$root"
  # CI=true: pnpm must redo a developer's install without stopping to ask.
  CI=true pnpm install --no-frozen-lockfile --filter "@coasys/connect..."
  pnpm --filter "@coasys/connect..." run build
)

case "$target" in
  electron-*)
    if [ -z "$custody" ]; then
      (cd "$root" && CARGO_TARGET_DIR="$cargo_target" cargo build --release --locked -p ad4m-custody --bin ad4m-custody)
      custody="$cargo_target/release/ad4m-custody"
    fi
    # actions/download-artifact drops the executable bit.
    chmod +x "$executor" "$custody"
    export AD4M_EXECUTOR="$executor" AD4M_CUSTODY="$custody"
    # An unsigned mac build must not look for a certificate in the keychain.
    if [ "$target" = electron-mac ] && [ -z "${CSC_LINK:-}" ]; then
      export CSC_IDENTITY_AUTO_DISCOVERY=false
    fi
    ;;
esac

export AD4M_DIR="$root"
export VERSION="${VERSION:-$(node -p "require('$root/package.json').version")}"

echo "── build-browser: $target ($universe)"
rm -rf "$browser/out/$target"
(cd "$browser" && NODE_OPTIONS='--max-old-space-size=8192' scripts/release.sh "$target")
[ -d "$browser/out/$target" ] || fail "the browser's release.sh left no out/$target"

"$root/scripts/check-browser-build.sh" "$target" "$universe" "$browser/out/$target"

rm -rf "$out"
mkdir -p "$out"
cp -R "$browser/out/$target/." "$out/"
echo "── build-browser: $out"
ls -l "$out"
