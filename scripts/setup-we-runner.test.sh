#!/usr/bin/env bash
set -euo pipefail
script="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/setup-we-runner.sh"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
export RUNNER_WORKSPACE="$tmp/work/ad4m"
mkdir -p "$RUNNER_WORKSPACE"
for slot in marvin-gh-1 marvin-gh-2 marvin-gh-3; do
  export RUNNER_NAME="$slot" GITHUB_ENV="$tmp/$slot.env"
  bash "$script"
  cp "$GITHUB_ENV" "$tmp/first.env"
  : > "$GITHUB_ENV"
  bash "$script"
  cmp "$tmp/first.env" "$GITHUB_ENV"
  while IFS='=' read -r name value; do
    test -d "$value"
    case "$value" in
      "$tmp/work/.we-runner-cache/$slot/"* | "$tmp/work/.we-runner-cache/$slot") ;;
      *) echo "cache escaped its slot: $name=$value" >&2; exit 1 ;;
    esac
  done < "$GITHUB_ENV"
  if grep -q '^RUNNER_TOOL_CACHE=' "$GITHUB_ENV"; then
    echo 'must not override GitHub-reserved runner variables' >&2
    exit 1
  fi
done
# All slots must use different Cargo/Rustup/npm/SDK/Gradle state, despite one host user.
for name in CARGO_HOME RUSTUP_HOME npm_config_prefix npm_config_store_dir ANDROID_HOME GRADLE_USER_HOME; do
  test "$(grep -h "^$name=" "$tmp"/marvin-gh-*.env | sort -u | wc -l)" -eq 3
done
echo 'runner setup: three isolated slots and idempotent reruns pass'
