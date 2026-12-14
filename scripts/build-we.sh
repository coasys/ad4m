#!/usr/bin/env bash
# Builds one WE target (the WE commit that `we.ref` pins, checked out in `we/`) against the ad4m code
# of this checkout. The release workflows, the PR check and a developer all run this script. A
# folder without a package.json is filled with a clone of the pinned commit.
#
#   scripts/build-we.sh <web|electron-linux|electron-mac|android|ios|agent-tools|verify>
#
# `agent-tools` writes the files of an `agent-tools-v<version>` release (the bundle the executor
# compiles in, its manifest and SHA256SUMS). It needs Deno. `verify` builds nothing to release: it
# runs WE's live tests (`pnpm verify:ad4m`) against the executor.
#
# Every `@coasys/*` package comes from this checkout (scripts/link-we.cjs), the phone's Rust is
# built from this checkout's ad4m-phone-custody, and the desktop app carries the executor and
# custody binaries built from it. No tracked file in `we/` is edited: the lockfiles a build
# rewrites are put back on exit.
# A build belongs to one network, staging or production, which the seed the executor of the same
# release compiles in names (`network` in rust-executor/src/mainnet_seed.json; scripts/network-seed.cjs
# writes it for a production release). This script gives it to WE as WE_NETWORK, so the app's name,
# application id and executor data folder are the network's, and the Android and iOS apps are built
# with the identity store of that seed (scripts/we-store-config.cjs). Nothing in the build reads
# the network from anywhere else. The build fails when the built app, or the executor in it, does not
# hold the network's store, name and id.
# The files to release are copied to target/we/<target>/ (the web build stays in
# we/apps/we-web/dist).
#
# Environment:
#   WE_DIR           the WE checkout (default: we/ of this checkout). A checkout at another commit
#                    than we.ref is built with a warning, and fails in CI (CI=true)
#   AD4M_EXECUTOR    electron, verify: the executor to package or test (default
#                    target/release/ad4m-executor, from `pnpm build-libs`)
#   AD4M_CUSTODY     electron: the ad4m-custody to package (default: built here)
#   WE_VERSION_NAME  the release version of the desktop, Android and iOS apps
#   WE_VERSION_CODE  Android versionCode and iOS build number (default: from WE_VERSION_NAME,
#                    scripts/we-version-code.cjs)
#   WE_DEV_FEATURES  web: "true" to build with WE's developer features
#   AD4M_IDENTITY_STORE_URL, AD4M_IDENTITY_STORE_KEYS
#                    android, ios: another identity store than the seed's, for local work (keys
#                    comma-separated). Refused for a production seed.
#   WE_DIR           a WE checkout other than the we/ checkout of we.ref (local work on WE itself)
#
# Signing. A build is unsigned unless these are set:
#   electron-mac  CSC_LINK, CSC_KEY_PASSWORD, APPLE_ID, APPLE_APP_SPECIFIC_PASSWORD, APPLE_TEAM_ID
#   android       WE_RELEASE_STORE_FILE, WE_RELEASE_STORE_PASSWORD, WE_RELEASE_KEY_ALIAS,
#                 WE_RELEASE_KEY_PASSWORD (without them: the debug APK)
#   ios           IOS_PROVISION_PROFILE, the path of an App Store profile whose certificate is in
#                 the keychain (without it: a simulator build and the XCTest suite)
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
we="${WE_DIR:-$root/we}"
target="${1:-}"

fail() {
  echo "build-we: $*" >&2
  exit 1
}

case "$target" in
  web | android | verify) ;;
  agent-tools) command -v deno >/dev/null || fail "deno is missing" ;;
  electron-linux) [ "$(uname -s)" = Linux ] || fail "electron-linux builds on Linux" ;;
  electron-mac | ios) [ "$(uname -s)" = Darwin ] || fail "$target builds on macOS" ;;
  *) fail "usage: build-we.sh <web|electron-linux|electron-mac|android|ios|agent-tools|verify>" ;;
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
we="$(cd "$we" 2>/dev/null && pwd)" || fail "WE_DIR ${WE_DIR:-} is not a directory"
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
# The network of this build is the seed's. A WE_NETWORK from outside may only agree with it.
seed_network="$(node "$root/scripts/we-store-config.cjs" --network)" || fail "the seed names no network"
if [ -n "${WE_NETWORK:-}" ] && [ "$WE_NETWORK" != "$seed_network" ]; then
  fail "WE_NETWORK is $WE_NETWORK, and the seed of this checkout is a $seed_network seed: a build has the network of its seed"
fi
export WE_NETWORK="$seed_network"
case "$target" in
  android | ios)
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
    # The executor in the app compiles in the seed of this network, and no other.
    node "$root/scripts/network-seed.cjs" check "$executor" "$WE_NETWORK" || fail "the executor $executor is not a $WE_NETWORK build"
    [ -z "${AD4M_CUSTODY:-}" ] || [ -f "$AD4M_CUSTODY" ] || fail "AD4M_CUSTODY names $AD4M_CUSTODY, and there is nothing there"
    ;;
  android)
    [ -n "${ANDROID_HOME:-}" ] || fail "set ANDROID_HOME to the Android SDK"
    command -v cargo-ndk >/dev/null || fail "cargo-ndk is missing: cargo install cargo-ndk --version 4.1.2 --locked"
    ;;
  ios)
    [ -z "${IOS_PROVISION_PROFILE:-}" ] || [ -f "$IOS_PROVISION_PROFILE" ] || fail "IOS_PROVISION_PROFILE names $IOS_PROVISION_PROFILE, and there is nothing there"
    [ -f "$we/apps/we-mobile/scripts/build-ios-rust.sh" ] ||
      fail "the pinned WE commit has no apps/we-mobile/scripts/build-ios-rust.sh, so its iOS app has no DeviceKey plugin"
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
# The seed of the Coasys app, for every target that is one (the web site and the agent tools keep
# WE's default).
case "$target" in
  electron-* | android | ios) export WE_SEED=seeds/coasys.seed.json ;;
esac
# What the phone app of this network is called and installed as (scripts/seed.cjs of WE reads
# WE_NETWORK): the application id on Android, the bundle id on iOS.
mobile_app_id="$(node -p 'const s = require(process.argv[1] + "/scripts/seed.cjs"); s.mobileOf(s.readSeed()).appId' "$we")"
mobile_app_name="$(node -p 'const s = require(process.argv[1] + "/scripts/seed.cjs"); s.mobileOf(s.readSeed()).productName' "$we")"

build_we() {
  NODE_OPTIONS='--max-old-space-size=8192' pnpm "$@"
}

# Fails unless the Info.plist of a built iOS app holds the identity store, the bundle id and the name
# of this build's network.
check_plist_store() {
  local entry key value
  for entry in "AD4MIdentityStoreURL=$AD4M_IDENTITY_STORE_URL" "AD4MIdentityStoreKeys=$AD4M_IDENTITY_STORE_KEYS" \
    "CFBundleIdentifier=$mobile_app_id" "CFBundleDisplayName=$mobile_app_name"; do
    key="${entry%%=*}"
    value="$(plutil -extract "$key" raw -o - "$1")" || fail "$1 has no $key"
    [ "$value" = "${entry#*=}" ] || fail "$1 has $key '$value', not '${entry#*=}'"
  done
}

case "$target" in
  web)
    export WE_DEV_FEATURES="${WE_DEV_FEATURES:-false}"
    build_we build
    AD4M_SHA="$(git -C "$root" rev-parse HEAD)" WE_SHA="$(git -C "$we" rev-parse HEAD)" \
      node "$root/scripts/we-build-info.cjs" "$we"
    echo "── build-we: web build in $we/apps/we-web/dist"
    ;;

  agent-tools)
    # The whole workspace, in order: a build of the package and its dependencies alone puts a
    # different catalogue in the bundle.
    build_we build
    drift="$(git status --porcelain)"
    [ -z "$drift" ] || fail "the build changed tracked files in we/, so the bundle is not what its commit says:
$drift"
    pnpm --filter @we/agent-tools test:deno
    bundle=packages/agent-tools/dist/agent-tools.bundle.js
    cp "$bundle" "$out/agent-tools.bundle.js"
    node packages/agent-tools/scripts/release-manifest.mjs "$bundle" "$(git rev-parse HEAD)" >"$out/agent-tools.json"
    (cd "$out" && sha256sum agent-tools.bundle.js agent-tools.json >SHA256SUMS)
    cat "$out/SHA256SUMS"
    ;;

  verify)
    # The live tests import these by package name, which resolves to their built output.
    pnpm --filter "@we/backend-ad4m^..." --filter "@we/backend-conformance..." build
    # A downloaded or restored executor may have lost its executable bit.
    chmod +x "$executor"
    AD4M_EXECUTOR="$executor" AD4M_COMMIT="$(git -C "$root" rev-parse HEAD)" pnpm verify:ad4m
    ;;

  electron-*)
    if [ -z "${AD4M_CUSTODY:-}" ]; then
      (cd "$root" && cargo build --release --locked -p ad4m-custody --bin ad4m-custody)
      AD4M_CUSTODY="$cargo_target/release/ad4m-custody"
    fi
    # actions/download-artifact drops the executable bit.
    chmod +x "$executor" "$AD4M_CUSTODY"
    export AD4M_EXECUTOR="$executor" AD4M_CUSTODY AD4M_CHECKOUT="$root" CARGO_TARGET_DIR="$cargo_target"
    build_we build
    # electron-builder must not publish on its own, whatever tokens the job holds.
    builder_args=(--publish never)
    [ -z "${WE_VERSION_NAME:-}" ] || builder_args+=("-c.extraMetadata.version=$WE_VERSION_NAME")
    if [ "$target" = electron-mac ] && [ -z "${CSC_LINK:-}" ]; then
      export CSC_IDENTITY_AUTO_DISCOVERY=false
    fi
    rm -rf apps/we-electron/dist-electron
    build_we --filter @we/app-electron electron:build "${builder_args[@]}"
    # What was packaged is the network's: its name and id, and the executor inside it.
    desktop_app_id="$(node -p 'const s = require(process.argv[1] + "/scripts/seed.cjs"); s.desktopOf(s.readSeed()).appId' "$we")"
    desktop_name="$(node -p 'const s = require(process.argv[1] + "/scripts/seed.cjs"); s.desktopOf(s.readSeed()).productName' "$we")"
    # The configuration electron-builder used, read as it reads it. electron-builder writes its
    # builder-effective-config.yaml only outside CI on a terminal, so that file proves nothing here.
    config="$(node --input-type=module -e 'const c = (await import(process.argv[1])).default; console.log(c.appId + "\n" + c.productName)' "$we/apps/we-electron/electron-builder.config.js")" ||
      fail "apps/we-electron/electron-builder.config.js cannot be read"
    [ "$config" = "$desktop_app_id.electron"$'\n'"$desktop_name" ] ||
      fail "electron-builder.config.js is not the app $desktop_app_id.electron named $desktop_name of the $WE_NETWORK network"
    # And the artifact carries that name: electron-builder names the AppImage and the .app after productName.
    if [ "$target" = electron-linux ]; then
      compgen -G "apps/we-electron/dist-electron/$desktop_name-*.AppImage" >/dev/null || fail "no AppImage named $desktop_name"
    else
      compgen -G "apps/we-electron/dist-electron/mac*/$desktop_name.app" >/dev/null || fail "no $desktop_name.app"
    fi
    packaged="$("$root/scripts/find-packaged-executor.sh" apps/we-electron/dist-electron)" || fail "no ad4m-executor in the packaged app"
    node "$root/scripts/network-seed.cjs" check "$packaged" "$WE_NETWORK" || fail "the packaged executor is not a $WE_NETWORK build"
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
    # The debug APK is its own app, <id>.debug; the release APK has the id of the network.
    expected_id="$mobile_app_id"
    [ "$variant" = release ] || expected_id="$mobile_app_id.debug"
    grep -qF "APPLICATION_ID = \"$expected_id\";" "$build_config" || fail "$build_config is not the application $expected_id of the $WE_NETWORK network"
    cp "apps/we-mobile/android/app/build/outputs/apk/$variant/app-$variant.apk" "$out/Coasys.apk"
    ;;

  ios)
    build_we build:web
    (
      cd apps/we-mobile
      build_we build:web
      pnpm check:floor
      pnpm test
      env -u CARGO_TARGET_DIR AD4M_CHECKOUT="$root" scripts/build-ios-rust.sh
      pnpm exec cap sync ios
    )
    cd apps/we-mobile/ios/App
    work="$(mktemp -d)"
    # Info.plist reads these build settings.
    store_settings=("AD4M_IDENTITY_STORE_URL=$AD4M_IDENTITY_STORE_URL" "AD4M_IDENTITY_STORE_KEYS=$AD4M_IDENTITY_STORE_KEYS"
      "APP_BUNDLE_ID=$mobile_app_id" "APP_DISPLAY_NAME=$mobile_app_name")
    if [ -z "${IOS_PROVISION_PROFILE:-}" ]; then
      xcodebuild -project App.xcodeproj -scheme App -configuration Debug \
        -destination 'generic/platform=iOS Simulator' -derivedDataPath "$work/derived" \
        "${store_settings[@]}" CODE_SIGNING_ALLOWED=NO build
      check_plist_store "$work/derived/Build/Products/Debug-iphonesimulator/App.app/Info.plist"
      # The XCTest suite (AppTests) on the first available iPhone simulator. Signed to run locally,
      # not CODE_SIGNING_ALLOWED=NO: the Keychain tests need a signed test host.
      sim="$(xcrun simctl list devices available iPhone -j |
        node -e 'const d=JSON.parse(require("fs").readFileSync(0,"utf8")).devices;
          const s=Object.keys(d).filter(r=>r.includes("iOS")).sort().reverse().flatMap(r=>d[r]);
          if(!s.length) process.exit(1); console.log(s[0].udid)')" ||
        fail "no iPhone simulator is available for the iOS tests"
      xcodebuild -project App.xcodeproj -scheme App -configuration Debug \
        -destination "id=$sim" -derivedDataPath "$work/derived" \
        "${store_settings[@]}" test
    else
      security cms -D -i "$IOS_PROVISION_PROFILE" >"$work/profile.plist"
      profile_value() { /usr/libexec/PlistBuddy -c "Print :$1" "$work/profile.plist"; }
      team="$(profile_value TeamIdentifier:0)"
      profile="$(profile_value Name)"
      app_id="$(profile_value Entitlements:application-identifier)"
      app_id="${app_id#*.}"
      [ "$app_id" = "$mobile_app_id" ] ||
        fail "the provisioning profile is for $app_id, and the $WE_NETWORK app is $mobile_app_id: a build is signed with its own network's profile"
      version="${WE_VERSION_NAME:-1.0}"
      # CFBundleShortVersionString is numbers only; the build number tells prereleases apart.
      version="${version%%-*}"
      # The profile is the app's alone: set for every target, xcodebuild refuses the Swift packages'.
      # The setting resolves per target, through the target's own bundle identifier.
      app_setting="PROVISIONING_PROFILE_SPECIFIER_${app_id//[^A-Za-z0-9_]/_}"
      # shellcheck disable=SC2016 # xcodebuild expands the $(...) below, not the shell
      xcodebuild -project App.xcodeproj -scheme App -configuration Release \
        -destination 'generic/platform=iOS' -archivePath "$work/App.xcarchive" \
        DEVELOPMENT_TEAM="$team" CODE_SIGN_STYLE=Manual CODE_SIGN_IDENTITY='Apple Distribution' \
        "$app_setting=$profile" \
        'PROVISIONING_PROFILE_SPECIFIER=$(PROVISIONING_PROFILE_SPECIFIER_$(PRODUCT_BUNDLE_IDENTIFIER:identifier))' \
        MARKETING_VERSION="$version" CURRENT_PROJECT_VERSION="${WE_VERSION_CODE:-1}" \
        "${store_settings[@]}" archive
      check_plist_store "$work/App.xcarchive/Products/Applications/App.app/Info.plist"
      options="$work/export.plist"
      plutil -create xml1 "$options"
      plutil -insert method -string app-store-connect "$options"
      plutil -insert signingStyle -string manual "$options"
      plutil -insert teamID -string "$team" "$options"
      plutil -insert provisioningProfiles -json "{\"$app_id\": \"$profile\"}" "$options"
      xcodebuild -exportArchive -archivePath "$work/App.xcarchive" \
        -exportOptionsPlist "$options" -exportPath "$work/export"
      cp "$work"/export/*.ipa "$out/Coasys.ipa"
    fi
    ;;
esac

# The build ran on the linked packages only if they are still linked.
node "$root/scripts/link-we.cjs" "$we" --check

if [ "$target" != web ]; then
  echo "── build-we: $out"
  ls -l "$out"
fi
