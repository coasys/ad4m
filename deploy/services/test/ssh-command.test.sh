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
LINK_IMG=ghcr.io/coasys/link-server@sha256:$(printf 'b%.0s' {1..64})
TURN_IMG=docker.io/coturn/coturn@sha256:$(printf 'c%.0s' {1..64})

# passes <authorized_keys words> <client command> <expected stub output>
passes() {
  local out key
  read -r -a key <<<"$1"
  if out=$(SSH_ORIGINAL_COMMAND=$2 "$CMD" "${key[@]}" 2>&1) && [[ $out == "$3" ]]; then
    echo "ok - $1: '$2'"
  else
    echo "not ok - $1: '$2' gave '$out', expected '$3'"; fails=$((fails + 1))
  fi
}
# refused <authorized_keys words> <client command>
refused() {
  local out key
  read -r -a key <<<"$1"
  if out=$(SSH_ORIGINAL_COMMAND=$2 "$CMD" "${key[@]}" 2>&1); then
    echo "not ok - $1: '$2' was let through: '$out'"; fails=$((fails + 1))
  elif [[ $out == args:* ]]; then
    echo "not ok - $1: '$2' reached deploy.sh"; fails=$((fails + 1))
  else
    echo "ok - $1: '$2' refused"
  fi
}

# ad4m's own key (the Services workflow), and a key for one service.
AD4M=identity-store,link-server

passes "production $AD4M" "deploy identity-store $IMG" "args: identity-store production $IMG"
passes "staging $AD4M" "deploy link-server $IMG" "args: link-server staging $IMG"
passes "production $AD4M" "rollback identity-store" "args: rollback identity-store production"
passes "staging $AD4M" "status link-server" "args: status link-server staging"
passes "staging link-server" "deploy link-server $LINK_IMG" "args: link-server staging $LINK_IMG"
passes "production link-server" "rollback link-server" "args: rollback link-server production"
passes "production link-server" "status link-server" "args: status link-server production"

refused "production $AD4M" ""
refused "production $AD4M" "deploy identity-store"
refused "production $AD4M" "deploy identity-store $IMG extra"
refused "production $AD4M" "deploy keygen $IMG"
refused "production $AD4M" "keygen production $IMG"
refused "production $AD4M" "deploy identity-store staging $IMG"
refused "production $AD4M" "status other-service"
refused "production link-server" "status link-server2"
refused "production link-server" "deploy link-server"
refused "production link-server" "deploy link-server staging $LINK_IMG"
refused "production link-server" "deploy link-server $LINK_IMG extra"
refused "production $AD4M" "sh -c id"
refused "production $AD4M" "status identity-store;id"
refused "" "status identity-store"
refused "development $AD4M" "status identity-store"

# Each key reaches only the services its line names.
refused "staging link-server" "deploy identity-store $IMG"
refused "production link-server" "rollback identity-store"
refused "production $AD4M" "status identity-store,link-server"
refused production "status identity-store"
refused "production link-srv" "status link-server"
# refusal <authorized_keys words> <client command> <text the refusal must hold>
refusal() {
  local out key
  read -r -a key <<<"$1"
  out=$(SSH_ORIGINAL_COMMAND=$2 "$CMD" "${key[@]}" 2>&1) || true
  if [[ $out == *"$3"* ]]; then
    echo "ok - $1: '$2' says '$3'"
  else
    echo "not ok - $1: '$2' gave '$out', expected '$3'"; fails=$((fails + 1))
  fi
}
# The relay key (the Relay workflow) reaches coturn only, and no other key reaches coturn.
passes "staging coturn" "deploy coturn $TURN_IMG" "args: coturn staging $TURN_IMG"
passes "production coturn" "rollback coturn" "args: rollback coturn production"
passes "production coturn" "status coturn" "args: status coturn production"
refused "production coturn" "deploy identity-store $IMG"
refused "staging coturn" "status link-server"
refused "staging coturn" "deploy coturn"
refused "production $AD4M" "deploy coturn $TURN_IMG"
refused "production coturn2" "status coturn"

refusal production "status identity-store" "authorized_keys names no service"
refusal "production link-srv" "status link-server" "names an unknown service 'link-srv'"
refusal "production hosting-index" "status hosting-index" "names an unknown service 'hosting-index'"
refusal "production link-server" "status identity-store" "this key may only touch link-server"

# A word with shell syntax reaches deploy.sh as one plain argument (which refuses it as an
# image), never a shell.
passes "production $AD4M" "deploy identity-store \$(id)" "args: identity-store production \$(id)"
passes "production $AD4M" "deploy identity-store ;id" "args: identity-store production ;id"

# stdin reaches deploy.sh as sent: a coturn deploy reads the relay's secret from it.
# shellcheck disable=SC2016 # the stub's own code, expanded when it runs
printf '#!/usr/bin/env bash\necho "args: $* stdin: $(cat)"\n' >"$STUB"
if out=$(printf 'the-secret\n' | SSH_ORIGINAL_COMMAND="deploy coturn $TURN_IMG" "$CMD" staging coturn 2>&1) \
  && [[ $out == "args: coturn staging $TURN_IMG stdin: the-secret" ]]; then
  echo "ok - stdin reaches deploy.sh"
else
  echo "not ok - stdin gave '$out'"; fails=$((fails + 1))
fi

if ((fails)); then echo "$fails failed"; exit 1; fi
echo "all checks passed"
