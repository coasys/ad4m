#!/usr/bin/env bash
# Run a command with this workdir mounted at the path `build` recorded.
#
# Restored fingerprints name that path, and Cargo hashes it. Rewriting the
# path makes the hash miss the unit file, so Cargo reruns the build script
# and recompiles ad4m-executor. A private mount namespace bind-mounts this
# workdir onto the recorded path. Other jobs do not see the mount.
#
# The recorded path must be a heavy-pool workdir: ci-workdir, or
# ci-workdir-2 through ci-workdir-6. The unsuffixed directory is the first
# runner. Tests may set RELEASE_ROOT_ALLOW to a different anchored expression.
#
# Usage, from the repo root: with-release-root.sh command...
set -euo pipefail

if [ "${1:-}" = "--inside" ]; then
  shift
  new=$1
  old=$2
  user=$3
  envfile=$4
  shift 4
  mount --bind "$new" "$old"
  # sudo's secure_path drops ~/.cargo/bin. The env file is the caller's
  # environment, written before sudo. Source it, then cd: exporting PWD
  # does not change the process directory, and Cargo must run with this
  # workdir mounted at the recorded path.
  exec runuser -u "$user" -- bash -c '
    set -euo pipefail
    envfile=$1
    dest=$2
    shift 2
    set +u
    # shellcheck disable=SC1090
    source "$envfile"
    set -u
    rm -f "$envfile"
    cd "$dest"
    exec "$@"
  ' bash "$envfile" "$old" "$@"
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
  allow='^/home/marvin/ci-workdir(-[2-6])?$'
fi
if ! [[ "$old" =~ $allow ]]; then
  echo "with-release-root: refusing to mount $old" >&2
  exit 1
fi
# mount --bind requires the target. A missing ci-workdir would otherwise
# fail inside the namespace, after sudo, with mount's own message.
if [ ! -d "$old" ]; then
  echo "with-release-root: recorded workdir $old is not a directory" >&2
  exit 1
fi
user=$(id -un)
self=$(readlink -f "$0")
envfile=$(mktemp)
trap 'rm -f "$envfile"' EXIT
export -p > "$envfile"
chmod 600 "$envfile"
# No exec: the EXIT trap has to delete the environment file when sudo,
# unshare, or the mount fails before the inner shell removes it.
sudo -n unshare --mount bash "$self" --inside "$new" "$old" "$user" "$envfile" "$@"
