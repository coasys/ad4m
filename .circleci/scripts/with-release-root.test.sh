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

# The first heavy runner has no suffix. Light and we workdirs stay refused.
allow=$(sed -n "s/^ *allow='\\(.*\\)'\$/\\1/p" "$SCRIPT")
[ -n "$allow" ] || { echo "allow regex not found in $SCRIPT" >&2; exit 1; }
for path in /home/marvin/ci-workdir /home/marvin/ci-workdir-2 /home/marvin/ci-workdir-6; do
  [[ $path =~ $allow ]] || { echo "default allow rejected $path" >&2; exit 1; }
done
for path in /home/marvin/ci-workdir-1 /home/marvin/ci-workdir-10 /home/marvin/ci-light-1 /home/marvin/we-ci-workdir-1 /etc / /home/marvin/ci-workdir-2/extra; do
  if [[ $path =~ $allow ]]; then
    echo "default allow accepted $path" >&2
    exit 1
  fi
done
mkdir -p "$TMP/light/target/release"
printf '%s\n' /home/marvin/ci-light-1 > "$TMP/light/target/release/.release-units-root"
if ( cd "$TMP/light" && bash "$SCRIPT" true ) >/dev/null 2>&1; then
  echo "a light-pool workdir was mounted" >&2
  exit 1
fi

mkdir -p "$TMP/absent/target/release"
missing=$TMP/no-such-workdir
printf '%s\n' "$missing" > "$TMP/absent/target/release/.release-units-root"
if ( cd "$TMP/absent" && RELEASE_ROOT_ALLOW="^${missing}$" bash "$SCRIPT" true ) >/dev/null 2>"$TMP/absent-err"; then
  echo "a missing workdir was mounted" >&2
  exit 1
fi
grep -q "is not a directory" "$TMP/absent-err" || {
  echo "missing workdir error was: $(cat "$TMP/absent-err")" >&2
  exit 1
}
[ ! -e "$missing" ]

# The cases above refuse or no-op before sudo. The rest bind-mount, which
# needs passwordless sudo. A dev box that prompts skips. CI sets
# RELEASE_ROOT_SUDO_REQUIRED so a runner without sudo fails this step.
# 0 = run the mounts, 2 = skipped, 1 = CI must fail.
release_root_sudo_gate() {
  if sudo -n true >/dev/null 2>&1; then
    return 0
  fi
  if [ -n "${RELEASE_ROOT_SUDO_REQUIRED:-}" ]; then
    echo "with-release-root tests: sudo -n true failed and RELEASE_ROOT_SUDO_REQUIRED is set" >&2
    return 1
  fi
  echo "with-release-root tests: skipped bind-mount cases (sudo -n true failed; passwordless sudo is required)"
  return 2
}

# Prove both outcomes here. A re-exec would source BASH_ENV, which restores
# the real sudo onto PATH, pass the check, and run this proof again.
sudo() { return 1; }
set +e
skip_out=$(RELEASE_ROOT_SUDO_REQUIRED= release_root_sudo_gate 2>&1)
skip_rc=$?
req_out=$(RELEASE_ROOT_SUDO_REQUIRED=1 release_root_sudo_gate 2>&1)
req_rc=$?
set -e
unset -f sudo
[ "$skip_rc" -eq 2 ] || {
  echo "dev-box skip exited $skip_rc: $skip_out" >&2
  exit 1
}
printf '%s\n' "$skip_out" | grep -q "skipped bind-mount cases" || {
  echo "dev-box skip did not report the skip: $skip_out" >&2
  exit 1
}
[ "$req_rc" -eq 1 ] || {
  echo "RELEASE_ROOT_SUDO_REQUIRED exited $req_rc: $req_out" >&2
  exit 1
}

set +e
release_root_sudo_gate
gate_rc=$?
set -e
if [ "$gate_rc" -eq 2 ]; then
  exit 0
fi
if [ "$gate_rc" -ne 0 ]; then
  exit "$gate_rc"
fi

src=$TMP/src-tree
dst=$TMP/dst-tree
mkdir -p "$src/target/release" "$dst"
echo FROM_SRC > "$src/marker"
old=$(cd "$dst" && pwd -P)
printf '%s\n' "$old" > "$src/target/release/.release-units-root"
[ ! -e "$dst/marker" ]
if ( cd "$src" && RELEASE_ROOT_ALLOW="^${old}$" bash "$SCRIPT" false ); then
  echo "a failing command reported success" >&2
  exit 1
fi
got=$(cd "$src" && RELEASE_ROOT_ALLOW="^${old}$" bash "$SCRIPT" cat "$old/marker")
[ "$got" = FROM_SRC ] || { echo "mounted marker is '$got'" >&2; exit 1; }
[ ! -e "$dst/marker" ] || { echo "the mount leaked onto the host" >&2; exit 1; }
me=$(id -un)
idout=$(cd "$src" && RELEASE_ROOT_ALLOW="^${old}$" bash "$SCRIPT" id -un)
[ "$idout" = "$me" ] || { echo "command ran as '$idout', want $me" >&2; exit 1; }
rp=$(cd "$src" && RELEASE_ROOT_ALLOW="^${old}$" bash "$SCRIPT" python3 -c 'import os,sys; print(os.path.realpath(sys.argv[1]))' "$old/marker")
[ "$rp" = "$old/marker" ] || { echo "realpath is '$rp', want $old/marker" >&2; exit 1; }
# setup_env appends a fixed PATH to $BASH_ENV. Bash sources that file before
# the wrapper runs, so a prefix on this command is gone by the time the
# environment is saved. Publish the directory the way setup_env publishes
# ~/.cargo/bin. sudo's secure_path does not contain it.
bindir=$TMP/only-bin
mkdir -p "$bindir"
printf '%s\n' '#!/bin/sh' 'echo ONLY_ON_PATH' > "$bindir/only-on-path"
chmod +x "$bindir/only-on-path"
benv=$TMP/bash-env
printf 'export PATH=%q\n' "$bindir:/usr/bin:/bin" > "$benv"
got=$(cd "$src" && BASH_ENV="$benv" PATH="$bindir:/usr/bin:/bin" RELEASE_ROOT_ALLOW="^${old}$" bash "$SCRIPT" only-on-path)
[ "$got" = ONLY_ON_PATH ] || { echo "PATH was not kept across the mount: '$got'" >&2; exit 1; }
# The wasm step sets its runner on the command line. BASH_ENV does not carry
# it, and sudo drops it. The restored environment must.
runner_out=$(cd "$src" && BASH_ENV="$benv" WASM_RUNNER=/opt/from-caller RELEASE_ROOT_ALLOW="^${old}$" bash "$SCRIPT" bash -c 'printf %s "$WASM_RUNNER"')
[ "$runner_out" = /opt/from-caller ] || { echo "command env was not kept: '$runner_out'" >&2; exit 1; }
home_out=$(cd "$src" && BASH_ENV="$benv" RELEASE_ROOT_ALLOW="^${old}$" bash "$SCRIPT" bash -c 'printf %s "$HOME"')
[ "$home_out" = "$HOME" ] || { echo "HOME is '$home_out', want $HOME" >&2; exit 1; }

# The archive is mounted over target/. The runner's own target stays.
ov=$TMP/ov-src
host_old=$TMP/ov-old
mkdir -p "$ov/release-units/target/release" "$ov/target/release" "$host_old/target/release"
echo OVERLAY > "$ov/release-units/target/release/marker"
echo HOST > "$ov/target/release/marker"
echo OTHER > "$host_old/target/release/marker"
ov_old=$(cd "$host_old" && pwd -P)
printf '%s\n' "$ov_old" > "$ov/release-units/root"
if ( cd "$ov" && RELEASE_ROOT_ALLOW="^${ov_old}$" bash "$SCRIPT" false ); then
  echo "overlay: a failing command reported success" >&2
  exit 1
fi
got=$(cd "$ov" && RELEASE_ROOT_ALLOW="^${ov_old}$" bash "$SCRIPT" cat "$ov_old/target/release/marker")
[ "$got" = OVERLAY ] || { echo "overlay marker is '$got'" >&2; exit 1; }
[ "$(cat "$ov/target/release/marker")" = HOST ] || { echo "overlay replaced the host target" >&2; exit 1; }
[ "$(cat "$host_old/target/release/marker")" = OTHER ] || { echo "overlay wrote the other workdir" >&2; exit 1; }

# Same workdir as the build: only the target overlay is mounted.
same=$TMP/ov-same
mkdir -p "$same/release-units/target/release" "$same/target/release"
echo OVERLAY > "$same/release-units/target/release/marker"
echo HOST > "$same/target/release/marker"
same_here=$(cd "$same" && pwd -P)
printf '%s\n' "$same_here" > "$same/release-units/root"
got=$(cd "$same" && bash "$SCRIPT" cat target/release/marker)
[ "$got" = OVERLAY ] || { echo "same-dir overlay marker is '$got'" >&2; exit 1; }
[ "$(cat "$same/target/release/marker")" = HOST ] || { echo "same-dir overlay replaced the host target" >&2; exit 1; }
# A tool installed under target/ is hidden once the overlay is mounted.
# Cargo still executes the absolute path, so the copy has to live outside target/.
mkdir -p "$same/target/wasm-tools/bin" "$same/.ci-wasm-tools/bin"
echo HOST_RUNNER > "$same/target/wasm-tools/bin/wasm-bindgen-test-runner"
echo OUTSIDE > "$same/.ci-wasm-tools/bin/wasm-bindgen-test-runner"
if ( cd "$same" && bash "$SCRIPT" cat target/wasm-tools/bin/wasm-bindgen-test-runner ) >/dev/null 2>&1; then
  echo "a file under target/ stayed visible through the same-dir overlay" >&2
  exit 1
fi
got=$(cd "$same" && bash "$SCRIPT" cat "$same_here/.ci-wasm-tools/bin/wasm-bindgen-test-runner")
[ "$got" = OUTSIDE ] || { echo "runner outside target is '$got'" >&2; exit 1; }

echo "with-release-root tests: passed"
