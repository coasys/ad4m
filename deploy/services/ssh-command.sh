#!/usr/bin/env bash
# The forced command of an environment's deploy key: the only program that key can run on the
# host. authorized_keys of the deploy user fixes the environment (deploy/services/README.md, step 6):
#
#   restrict,command="<checkout>/deploy/services/ssh-command.sh production" ssh-ed25519 AAAA… deploy-production
#
# The client's command (SSH_ORIGINAL_COMMAND) may only be one of:
#
#   deploy <service> <image@sha256:digest>
#   rollback <service>
#   status <service>
#
# The words go to deploy.sh as arguments, never through a shell; deploy.sh checks the image.
#
# In the staging environment only, the service `executor` is the staging executor host's own
# process (deploy/staging/README.md, "Deploy from a release"):
#
#   deploy executor <tag>    update.sh deploy-release <tag>; the tag is v<version>-staging.<n>
#   rollback executor        update.sh rollback
#   status executor          prints the updater's status.json
#
# sshd gives a forced command its default PATH, which finds the distribution's node, and the
# updater runs with the defaults at the top of update.sh.
set -euo pipefail

ENVIRONMENT=${1:-}
[[ $ENVIRONMENT =~ ^(staging|production)$ ]] || { echo "ssh-command: authorized_keys names no environment" >&2; exit 2; }
HERE=$(dirname "$(readlink -f "$0")")
DEPLOY=${COASYS_DEPLOY_SCRIPT:-$HERE/deploy.sh}
UPDATE=${COASYS_UPDATE_SCRIPT:-$HERE/../staging/update.sh}

read -r -a words <<<"${SSH_ORIGINAL_COMMAND:-}"
refuse() { echo "ssh-command: refused '${SSH_ORIGINAL_COMMAND:-}': $1" >&2; exit 2; }

((${#words[@]} >= 2)) || refuse "expected deploy <service> <image>, rollback <service> or status <service>"
if [[ ${words[1]} == executor ]]; then
  [[ $ENVIRONMENT == staging ]] || refuse "the executor is deployed in the staging environment only"
  case "${words[0]} ${#words[@]}" in
    'deploy 3')
      [[ ${words[2]} =~ ^v[0-9]+\.[0-9]+\.[0-9]+-staging\.[0-9]+$ ]] || refuse "expected a tag like v0.13.1-staging.32"
      exec "$UPDATE" deploy-release "${words[2]}" ;;
    'rollback 2') exec "$UPDATE" rollback ;;
    'status 2')
      status=${AD4M_STAGING_STATE:-$HOME/.local/share/ad4m-staging}/status.json
      [[ -s $status ]] || { echo "ssh-command: no status.json yet" >&2; exit 1; }
      exec cat "$status" ;;
    *) refuse "expected deploy executor <tag>, rollback executor or status executor" ;;
  esac
fi
[[ ${words[1]} =~ ^(identity-store|link-server)$ ]] || refuse "unknown service"
case "${words[0]} ${#words[@]}" in
  'deploy 3') exec "$DEPLOY" "${words[1]}" "$ENVIRONMENT" "${words[2]}" ;;
  'rollback 2' | 'status 2') exec "$DEPLOY" "${words[0]}" "${words[1]}" "$ENVIRONMENT" ;;
  *) refuse "expected deploy <service> <image>, rollback <service> or status <service>" ;;
esac
