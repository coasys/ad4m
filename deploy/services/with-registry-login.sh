#!/usr/bin/env bash
# Runs a command with a login to ghcr.io that lives only as long as the command: the login goes
# into a docker config dir of its own, which is removed on exit, so the host keeps no registry
# credential. The workflow passes its run's GITHUB_TOKEN (packages: read).
#
#   REGISTRY_USER=<user> REGISTRY_TOKEN=<token> with-registry-login.sh <command> [args...]
#
# With no REGISTRY_TOKEN (a host that is already logged in, or a public image) it runs the
# command as it is.
set -euo pipefail

(($# >= 1)) || { echo "usage: with-registry-login.sh <command> [args...]" >&2; exit 2; }

if [[ -n ${REGISTRY_TOKEN:-} ]]; then
  DOCKER_CONFIG=$(mktemp -d)
  export DOCKER_CONFIG
  trap 'rm -rf "$DOCKER_CONFIG"' EXIT
  printf '%s' "$REGISTRY_TOKEN" | docker login ghcr.io -u "${REGISTRY_USER:?REGISTRY_USER is not set}" --password-stdin >/dev/null
  unset REGISTRY_TOKEN
fi
# Not `exec`: the trap removes the config dir when the command is done.
"$@"
