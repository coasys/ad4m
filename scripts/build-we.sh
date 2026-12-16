#!/usr/bin/env bash
# Builds one target of the Coasys app (the WE commit that `we.ref` pins, checked out in `we/`, built
# with WE's seed seeds/coasys.seed.json) against the ad4m code of this checkout. The release
# workflows, the PR check and a developer all run this script. A folder without a package.json is
# filled with a clone of the pinned commit. WE's own releases and deploys (its default seed, its
# agent tools) are WE's, not built here.
#
#   scripts/build-we.sh <web|electron-linux|electron-mac|android|verify>
#
# `verify` builds nothing to release: it runs WE's live tests (`pnpm verify:ad4m`) against the
# executor.
#
# Every `@coasys/*` package comes from this checkout (scripts/link-we.cjs), the phone's Rust is
# built from this checkout's ad4m-phone-custody, and the desktop app carries the executor and
# custody binaries built from it. No tracked file in `we/` is edited: the lockfiles a build
# rewrites are put back on exit.
# The Android app is built with the identity store of rust-executor/src/mainnet_seed.json, the seed
# the executor of the same release compiles in (scripts/we-store-config.cjs). Both release channels
# use that seed. The build fails when the store is empty, or when the built app does not
# hold it.
# The files to release are copied to target/we/<target>/ (the web build stays in
# we/apps/we-web/dist).
#
# Environment:
#   WE_DIR           the WE checkout (default: we/ of this checkout; a relative path is read
#                    from the folder you run the script in). A checkout at another commit
#                    than we.ref is built with a warning, and fails in CI (CI=true)
#   AD4M_EXECUTOR    electron, verify: the executor to package or test (default
#                    target/release/ad4m-executor, from `pnpm build-libs`)
#   AD4M_CUSTODY     electron: the ad4m-custody to package (default: built here)
#   WE_VERSION_NAME  the release version of the desktop and Android apps
#   WE_VERSION_CODE  Android versionCode (default: from WE_VERSION_NAME,
#                    scripts/we-version-code.cjs)
#   WE_DEV_FEATURES  web: "true" to build with WE's developer features
#   AD4M_IDENTITY_STORE_URL, AD4M_IDENTITY_STORE_KEYS
#                    android: another identity store than the seed's, for local work (keys
#                    comma-separated). A URL needs its keys: the seed's keys never pair with it
#
# Signing. A build is unsigned unless these are set:
#   electron-mac  CSC_LINK, CSC_KEY_PASSWORD, APPLE_ID, APPLE_APP_SPECIFIC_PASSWORD, APPLE_TEAM_ID
#   android       WE_RELEASE_STORE_FILE, WE_RELEASE_STORE_PASSWORD, WE_RELEASE_KEY_ALIAS,
#                 WE_RELEASE_KEY_PASSWORD (without them: the debug APK)
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
we="${WE_DIR:-$root/we}"
# The script changes directory: a relative path must name the same place afterwards.
case "$we" in
  /*) ;;
  *) we="$PWD/$we" ;;
esac
custody="${AD4M_CUSTODY:-}"
case "$custody" in
  "" | /*) ;;
  *) custody="$PWD/$custody" ;;
esac
target="${1:-}"

fail() {
  echo "build-we: $*" >&2
  exit 1
}

case "$target" in
  web | android | verify) ;;
  electron-linux) [ "$(uname -s)" = Linux ] || fail "electron-linux builds on Linux" ;;
  electron-mac) [ "$(uname -s)" = Darwin ] || fail "electron-mac builds on macOS" ;;
  *) fail "usage: build-we.sh <web|electron-linux|electron-mac|android|verify>" ;;
esac

pin="$(tr -d '[:space:]' <"$root/we.ref")"
case "$pin" in
  *[!0-9a-f]* | "") fail "we.ref does not hold a commit hash" ;;
esac
if [ ! -f "$we/package.json" ]; then
  echo "── build-we: clone WE at $pin into $we"
  mkdir -p "$we"
  git -C "$we" init --quiet
  git -C "$we" fetch --quiet --depth 1 https://github.com/coasys/we.git "$pin"
  git -C "$we" checkout --quiet FETCH_HEAD
fi
we_head="$(git -C "$we" rev-parse HEAD 2>/dev/null || true)"
if [ "$we_head" != "$pin" ]; then
  if [ "${CI:-}" = true ]; then
    fail "$we is at ${we_head:-no commit}, but we.ref pins $pin"
  fi
  echo "build-we: warning: $we is at ${we_head:-no commit}, but we.ref pins $pin" >&2
fi

cargo_target="${CARGO_TARGET_DIR:-$root/target}"
case "$cargo_target" in
  /*) ;;
  *) cargo_target="$PWD/$cargo_target" ;;
esac
out="$root/target/we/$target"

# Checked before the long builds, so that a missing input says so at once.
if [ -n "${WE_VERSION_NAME:-}" ] && [ -z "${WE_VERSION_CODE:-}" ]; then
  WE_VERSION_CODE="$(node "$root/scripts/we-version-code.cjs" "$WE_VERSION_NAME")"
  export WE_VERSION_CODE
fi
case "$target" in
  android)
    store="$(node "$root/scripts/we-store-config.cjs")"
    { read -r AD4M_IDENTITY_STORE_URL && read -r AD4M_IDENTITY_STORE_KEYS; } <<<"$store"
    export AD4M_IDENTITY_STORE_URL AD4M_IDENTITY_STORE_KEYS
    ;;
esac
case "$target" in
  electron-* | verify)
    executor="${AD4M_EXECUTOR:-$cargo_target/release/ad4m-executor}"
    [ -f "$executor" ] || fail "no executor at $executor: build it with 'pnpm build-libs', or set AD4M_EXECUTOR"
    executor="$(cd "$(dirname "$executor")" && pwd)/$(basename "$executor")"
    [ -z "$custody" ] || [ -f "$custody" ] || fail "AD4M_CUSTODY names $custody, and there is nothing there"
    ;;
  android)
    [ -n "${ANDROID_HOME:-}" ] || fail "set ANDROID_HOME to the Android SDK"
    command -v cargo-ndk >/dev/null || fail "cargo-ndk is missing: cargo install cargo-ndk --version 4.1.2 --locked"
    ;;
esac

# The ad4m install and the phone's Rust build rewrite lockfiles. Put them back, whatever happens.
backup="$(mktemp -d)"
saved=()
keep() {
  [ -f "$1" ] || return 0
  cp "$1" "$backup/${#saved[@]}"
  saved+=("$1")
}
restore() {
  local i
  for i in "${!saved[@]}"; do
    cp "$backup/$i" "${saved[$i]}"
  done
  rm -rf "$backup"
}
trap restore EXIT
keep "$root/pnpm-lock.yaml"
keep "$we/apps/we-mobile/rust/Cargo.lock"

export HUSKY=0
# The builds need devDependencies, which pnpm skips under NODE_ENV=production; vite sets its own mode.
unset NODE_ENV
# A later pnpm command must not reinstall over the links scripts/link-we.cjs makes.
export npm_config_verify_deps_before_run=false
# WE pins its own pnpm version in `packageManager`; ad4m's differs.
export npm_config_manage_package_manager_versions=true

echo "── build-we: ad4m client packages"
(
  cd "$root"
  # CI=true: pnpm must redo a developer's install without stopping to ask.
  CI=true pnpm install --no-frozen-lockfile
  pnpm run build-npm-packages
)

echo "── build-we: install WE"
(
  cd "$we"
  CI=true pnpm install --frozen-lockfile
  node "$root/scripts/link-we.cjs" "$we"
)

cd "$we"
mkdir -p "$out"
# Every target is the Coasys app: built with its seed, never WE's default.
export WE_SEED=seeds/coasys.seed.json

build_we() {
  NODE_OPTIONS='--max-old-space-size=8192' pnpm "$@"
}

case "$target" in
  web)
    export WE_DEV_FEATURES="${WE_DEV_FEATURES:-false}"
    build_we build
    AD4M_SHA="$(git -C "$root" rev-parse HEAD)" WE_SHA="$(git -C "$we" rev-parse HEAD)" \
      node "$root/scripts/we-build-info.cjs" "$we"
    echo "── build-we: web build in $we/apps/we-web/dist"
    ;;

  verify)
    # The live tests import these by package name, which resolves to their built output.
    pnpm --filter "@we/backend-ad4m^..." --filter "@we/backend-conformance..." build
    # A downloaded or restored executor may have lost its executable bit.
    chmod +x "$executor"
    AD4M_EXECUTOR="$executor" AD4M_COMMIT="$(git -C "$root" rev-parse HEAD)" pnpm verify:ad4m
    ;;

  electron-*)
    if [ -z "$custody" ]; then
      (cd "$root" && CARGO_TARGET_DIR="$cargo_target" cargo build --release --locked -p ad4m-custody --bin ad4m-custody)
      custody="$cargo_target/release/ad4m-custody"
    fi
    # actions/download-artifact drops the executable bit.
    chmod +x "$executor" "$custody"
    export AD4M_EXECUTOR="$executor" AD4M_CUSTODY="$custody" AD4M_CHECKOUT="$root" CARGO_TARGET_DIR="$cargo_target"
    build_we build
    # electron-builder must not publish on its own, whatever tokens the job holds.
    builder_args=(--publish never)
    [ -z "${WE_VERSION_NAME:-}" ] || builder_args+=("-c.extraMetadata.version=$WE_VERSION_NAME")
    if [ "$target" = electron-mac ] && [ -z "${CSC_LINK:-}" ]; then
      export CSC_IDENTITY_AUTO_DISCOVERY=false
    fi
    rm -rf apps/we-electron/dist-electron
    build_we --filter @we/app-electron electron:build "${builder_args[@]}"
    if [ "$target" = electron-linux ]; then
      cp apps/we-electron/dist-electron/*.AppImage "$out/Coasys.AppImage"
    else
      cp apps/we-electron/dist-electron/*.dmg "$out/Coasys.dmg"
    fi
    ;;

  android)
    build_we build:web
    (
      cd apps/we-mobile
      build_we build:web
      pnpm check:floor
      pnpm test
      # WE's script patches ad4m-phone-custody to AD4M_CHECKOUT with a cargo config of its own,
      # and reads its build from the crate's own target folder.
      env -u CARGO_TARGET_DIR AD4M_CHECKOUT="$root" scripts/build-android-rust.sh
      pnpm exec cap sync android
    )
    if [ -n "${WE_RELEASE_STORE_FILE:-}" ]; then
      variant=release
      gradle_task=assembleRelease
    else
      variant=debug
      gradle_task=assembleDebug
    fi
    (cd apps/we-mobile/android && ./gradlew --no-daemon :app:testDebugUnitTest ":app:$gradle_task")
    build_config="apps/we-mobile/android/app/build/generated/source/buildConfig/$variant/org/coasys/app/BuildConfig.java"
    for field in "IDENTITY_STORE_URL = \"$AD4M_IDENTITY_STORE_URL\";" "IDENTITY_STORE_KEYS = \"$AD4M_IDENTITY_STORE_KEYS\";"; do
      grep -qF "String $field" "$build_config" || fail "$build_config does not hold $field"
    done
    cp "apps/we-mobile/android/app/build/outputs/apk/$variant/app-$variant.apk" "$out/Coasys.apk"
    ;;
esac

# The build ran on the linked packages only if they are still linked.
node "$root/scripts/link-we.cjs" "$we" --check

if [ "$target" != web ]; then
  echo "── build-we: $out"
  ls -l "$out"
fi
