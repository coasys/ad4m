#!/usr/bin/env bash
# The deploy key's forced command passes only the three allowed commands on to deploy.sh, with
# the environment that authorized_keys fixes. No Docker: deploy.sh is replaced by a stub that
# prints its arguments.
set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)
CMD=$HERE/../ssh-command.sh
STUB=$(mktemp)
trap 'rm -f "$STUB"' EXIT
printf '#!/usr/bin/env bash\necho "args: $*"\n' >"$STUB"
chmod +x "$STUB"
export COASYS_DEPLOY_SCRIPT=$STUB

fails=0
IMG=ghcr.io/coasys/identity-store@sha256:$(printf 'a%.0s' {1..64})

# passes <environment> <client command> <expected stub output>
passes() {
  local out
  if out=$(SSH_ORIGINAL_COMMAND=$2 "$CMD" "$1" 2>&1) && [[ $out == "$3" ]]; then
    echo "ok - $1: '$2'"
  else
    echo "not ok - $1: '$2' gave '$out', expected '$3'"; fails=$((fails + 1))
  fi
}
# refused <environment> <client command>
refused() {
  local out
  if out=$(SSH_ORIGINAL_COMMAND=$2 "$CMD" "$1" 2>&1); then
    echo "not ok - $1: '$2' was let through: '$out'"; fails=$((fails + 1))
  elif [[ $out == args:* ]]; then
    echo "not ok - $1: '$2' reached deploy.sh"; fails=$((fails + 1))
  else
    echo "ok - $1: '$2' refused"
  fi
}

passes production "deploy identity-store $IMG" "args: identity-store production $IMG"
passes staging "deploy link-server $IMG" "args: link-server staging $IMG"
passes production "rollback identity-store" "args: rollback identity-store production"
passes staging "status link-server" "args: status link-server staging"

refused production ""
refused production "deploy identity-store"
refused production "deploy identity-store $IMG extra"
refused production "deploy keygen $IMG"
refused production "keygen production $IMG"
refused production "deploy identity-store staging $IMG"
refused production "status other-service"
refused production "sh -c id"
refused production "status identity-store;id"
refused "" "status identity-store"
refused development "status identity-store"

# A word with shell syntax reaches deploy.sh as one plain argument (which refuses it as an
# image), never a shell.
passes production "deploy identity-store \$(id)" "args: identity-store production \$(id)"
passes production "deploy identity-store ;id" "args: identity-store production ;id"

# The staging executor: routed to the updater, staging only. The updater is a stub that prints its
# arguments.
UPDATE_STUB=$(mktemp)
STATE_DIR=$(mktemp -d)
trap 'rm -f "$STUB" "$UPDATE_STUB"; rm -rf "$STATE_DIR"' EXIT
# shellcheck disable=SC2016 # the stub holds text that must stay unexpanded
printf '#!/usr/bin/env bash\necho "update: $*"\n' >"$UPDATE_STUB"
chmod +x "$UPDATE_STUB"
export COASYS_UPDATE_SCRIPT=$UPDATE_STUB AD4M_STAGING_STATE=$STATE_DIR
TAG=v0.13.1-staging.32

passes staging "deploy executor $TAG" "update: deploy-release $TAG"
passes staging "rollback executor" "update: rollback"
refused staging "status executor"   # no status.json yet
echo '{"deployed_sha":"abc"}' >"$STATE_DIR/status.json"
passes staging "status executor" '{"deployed_sha":"abc"}'

refused production "deploy executor $TAG"
refused production "rollback executor"
refused production "status executor"
refused staging "deploy executor"
refused staging "deploy executor main"
refused staging "deploy executor v1.0.0"
refused staging "deploy executor $TAG extra"
refused staging "deploy executor ${TAG};id"
refused staging "deploy executor ../$TAG"
refused staging "rollback executor now"
refused staging "status executor now"
refused staging "keygen executor"

if ((fails)); then echo "$fails failed"; exit 1; fi
echo "all checks passed"
