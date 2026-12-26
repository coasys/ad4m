#!/usr/bin/env bash
# Slot-local mutable tool state on a persistent GitHub runner. Checkout build products
# stay in the workspace, which checkout and the always() cleanup remove each job.
set -euo pipefail
: "${RUNNER_NAME:?}" "${RUNNER_WORKSPACE:?}" "${GITHUB_ENV:?}"
slot="$(printf '%s' "$RUNNER_NAME" | tr -c 'a-zA-Z0-9._-' '_')"
cache="$(dirname "$RUNNER_WORKSPACE")/.we-runner-cache/$slot"
mkdir -p "$cache"
# Do not change HOME: the runner's installed rustup executable must remain discoverable.
# Isolate rustup's *mutable toolchains*, Cargo registries/tools, and every app build cache.
while IFS='=' read -r name suffix; do
  value="$cache/$suffix"
  mkdir -p "$value"
  printf '%s=%s\n' "$name" "$value" >> "$GITHUB_ENV"
done <<'EOF'
CARGO_HOME=cargo
RUSTUP_HOME=rustup
XDG_CACHE_HOME=xdg-cache
XDG_CONFIG_HOME=xdg-config
npm_config_cache=npm
npm_config_prefix=npm-prefix
npm_config_store_dir=pnpm-store
COREPACK_HOME=corepack
GRADLE_USER_HOME=gradle
ELECTRON_CACHE=electron
ELECTRON_BUILDER_CACHE=electron-builder
ANDROID_HOME=android-sdk
ANDROID_SDK_ROOT=android-sdk
ANDROID_USER_HOME=android-user
ANDROID_AVD_HOME=android-avd
EOF
printf 'WE_RUNNER_CACHE=%s\n' "$cache" >> "$GITHUB_ENV"
