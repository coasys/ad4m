#!/usr/bin/env bash
# Run a command with this workdir mounted at the path `build` recorded.
#
# Restored fingerprints name that path, and Cargo hashes it. Rewriting the
# path makes the hash miss the unit file, so Cargo reruns the build script
# and recompiles ad4m-executor. A private mount namespace bind-mounts this
# workdir onto the recorded path. Other jobs do not see the mount.
#
# The recorded path must be one of this host's CI workdirs. Tests may set
# RELEASE_ROOT_ALLOW to a different anchored regular expression.
#
# Usage, from the repo root: with-release-root.sh command...
set -euo pipefail

if [ "${1:-}" = "--inside" ]; then
  shift
  new=$1
  old=$2
  user=$3
  home=$4
  shift 4
  mount --bind "$new" "$old"
  exec runuser --preserve-environment -u "$user" -- \
    env HOME="$home" USER="$user" LOGNAME="$user" \
    bash -c 'cd "$1" && shift && exec "$@"' bash "$old" "$@"
fi

if [ "$#" -lt 1 ]; then
  echo "usage: with-release-root.sh command..." >&2
  exit 2
fi

rootfile=target/release/.release-units-root
if [ ! -f "$rootfile" ]; then
  exec "$@"
fi
old=$(tr -d '\n' < "$rootfile")
new=$(pwd -P)
if [ "$old" = "$new" ]; then
  exec "$@"
fi
if [ -n "${RELEASE_ROOT_ALLOW:-}" ]; then
  allow=$RELEASE_ROOT_ALLOW
else
  allow='^/home/marvin/ci-workdir-[2-6]$'
fi
if ! [[ "$old" =~ $allow ]]; then
  echo "with-release-root: refusing to mount $old" >&2
  exit 1
fi
user=$(id -un)
home=$(getent passwd "$user" | cut -d: -f6)
self=$(readlink -f "$0")
exec sudo -n -E unshare --mount bash "$self" --inside "$new" "$old" "$user" "$home" "$@"
