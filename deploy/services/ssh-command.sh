#!/usr/bin/env bash
# The forced command of an environment's deploy key: the only program that key can run on the
# host. authorized_keys of the deploy user fixes the environment and the services the key may touch,
# comma-separated (deploy/services/README.md, step 6):
#
#   restrict,command="<checkout>/deploy/services/ssh-command.sh production identity-store,link-server" ssh-ed25519 AAAA… deploy-production
#   restrict,command="<checkout>/deploy/services/ssh-command.sh production hosting-index" ssh-ed25519 AAAA… index-production
#   restrict,command="<checkout>/deploy/services/ssh-command.sh production coturn" ssh-ed25519 AAAA… relay-production
#
# The client's command (SSH_ORIGINAL_COMMAND) may only be one of:
#
#   deploy <service> <image@sha256:digest>
#   rollback <service>
#   status <service>
#
# The words go to deploy.sh as arguments, never through a shell; deploy.sh checks the image.
# stdin goes to deploy.sh as it came: a coturn deploy reads the relay's secret from it.
set -euo pipefail

ENVIRONMENT=${1:-}
[[ $ENVIRONMENT =~ ^(staging|production)$ ]] || { echo "ssh-command: authorized_keys names no environment" >&2; exit 2; }
SERVICES='^(identity-store|link-server|hosting-index|coturn)$'
IFS=, read -r -a allowed <<<"${2:-}"
((${#allowed[@]})) || { echo "ssh-command: authorized_keys names no service" >&2; exit 2; }
for s in "${allowed[@]}"; do
  [[ $s =~ $SERVICES ]] || { echo "ssh-command: authorized_keys names an unknown service '$s'" >&2; exit 2; }
done
DEPLOY=${COASYS_DEPLOY_SCRIPT:-$(dirname "$(readlink -f "$0")")/deploy.sh}

read -r -a words <<<"${SSH_ORIGINAL_COMMAND:-}"
refuse() { echo "ssh-command: refused '${SSH_ORIGINAL_COMMAND:-}': $1" >&2; exit 2; }

((${#words[@]} >= 2)) || refuse "expected deploy <service> <image>, rollback <service> or status <service>"
touch=no
for s in "${allowed[@]}"; do [[ ${words[1]} == "$s" ]] && touch=yes; done
[[ $touch == yes ]] || refuse "this key may only touch ${2}"
case "${words[0]} ${#words[@]}" in
  'deploy 3') exec "$DEPLOY" "${words[1]}" "$ENVIRONMENT" "${words[2]}" ;;
  'rollback 2' | 'status 2') exec "$DEPLOY" "${words[0]}" "${words[1]}" "$ENVIRONMENT" ;;
  *) refuse "expected deploy <service> <image>, rollback <service> or status <service>" ;;
esac
