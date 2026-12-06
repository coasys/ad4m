#!/usr/bin/env bash
# with-release-root.sh: no mount when the root matches or is absent, refuse
# any other path, and bind-mount only inside the command. No Rust build.
# Run: bash .circleci/scripts/with-release-root.test.sh
set -euo pipefail

ROOT=$(cd "$(dirname "$0")/../.." && pwd)
SCRIPT="$ROOT/.circleci/scripts/with-release-root.sh"
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT

mkdir -p "$TMP/plain"
got=$(cd "$TMP/plain" && bash "$SCRIPT" bash -c 'echo RAN_PLAIN')
[ "$got" = RAN_PLAIN ] || { echo "missing root did not run the command: $got" >&2; exit 1; }

mkdir -p "$TMP/same/target/release"
here=$(cd "$TMP/same" && pwd -P)
printf '%s\n' "$here" > "$TMP/same/target/release/.release-units-root"
( cd "$TMP/same" && bash "$SCRIPT" bash -c "test \"\$(pwd -P)\" = '$here'" )

mkdir -p "$TMP/bad/target/release"
printf '%s\n' /etc > "$TMP/bad/target/release/.release-units-root"
if ( cd "$TMP/bad" && bash "$SCRIPT" true ) >/dev/null 2>&1; then
  echo "a path outside the CI workdirs was mounted" >&2
  exit 1
fi

src=$TMP/src-tree
dst=$TMP/dst-tree
mkdir -p "$src/target/release" "$dst"
echo FROM_SRC > "$src/marker"
old=$(cd "$dst" && pwd -P)
printf '%s\n' "$old" > "$src/target/release/.release-units-root"
[ ! -e "$dst/marker" ]
got=$(cd "$src" && RELEASE_ROOT_ALLOW="^${old}$" bash "$SCRIPT" cat "$old/marker")
[ "$got" = FROM_SRC ] || { echo "mounted marker is '$got'" >&2; exit 1; }
[ ! -e "$dst/marker" ] || { echo "the mount leaked onto the host" >&2; exit 1; }
me=$(id -un)
idout=$(cd "$src" && RELEASE_ROOT_ALLOW="^${old}$" bash "$SCRIPT" id -un)
[ "$idout" = "$me" ] || { echo "command ran as '$idout', want $me" >&2; exit 1; }
rp=$(cd "$src" && RELEASE_ROOT_ALLOW="^${old}$" bash "$SCRIPT" python3 -c 'import os,sys; print(os.path.realpath(sys.argv[1]))' "$old/marker")
[ "$rp" = "$old/marker" ] || { echo "realpath is '$rp', want $old/marker" >&2; exit 1; }
# sudo's secure_path does not contain this directory. The command must still find it.
bindir=$TMP/only-bin
mkdir -p "$bindir"
printf '%s\n' '#!/bin/sh' 'echo ONLY_ON_PATH' > "$bindir/only-on-path"
chmod +x "$bindir/only-on-path"
got=$(cd "$src" && PATH="$bindir:$PATH" RELEASE_ROOT_ALLOW="^${old}$" bash "$SCRIPT" only-on-path)
[ "$got" = ONLY_ON_PATH ] || { echo "PATH was not kept across the mount: '$got'" >&2; exit 1; }
home_out=$(cd "$src" && RELEASE_ROOT_ALLOW="^${old}$" bash "$SCRIPT" bash -c 'printf %s "$HOME"')
[ "$home_out" = "$HOME" ] || { echo "HOME is '$home_out', want $HOME" >&2; exit 1; }

echo "with-release-root tests: passed"
