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
INDEX_IMG=ghcr.io/coasys/hosting-index@sha256:$(printf 'b%.0s' {1..64})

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

# ad4m's own key (the Services workflow) and the index repository's key.
AD4M=identity-store,link-server

passes "production $AD4M" "deploy identity-store $IMG" "args: identity-store production $IMG"
passes "staging $AD4M" "deploy link-server $IMG" "args: link-server staging $IMG"
passes "production $AD4M" "rollback identity-store" "args: rollback identity-store production"
passes "staging $AD4M" "status link-server" "args: status link-server staging"
passes "staging hosting-index" "deploy hosting-index $INDEX_IMG" "args: hosting-index staging $INDEX_IMG"
passes "production hosting-index" "rollback hosting-index" "args: rollback hosting-index production"
passes "production hosting-index" "status hosting-index" "args: status hosting-index production"

refused "production $AD4M" ""
refused "production $AD4M" "deploy identity-store"
refused "production $AD4M" "deploy identity-store $IMG extra"
refused "production $AD4M" "deploy keygen $IMG"
refused "production $AD4M" "keygen production $IMG"
refused "production $AD4M" "deploy identity-store staging $IMG"
refused "production $AD4M" "status other-service"
refused "production hosting-index" "status hosting-index2"
refused "production hosting-index" "deploy hosting-index"
refused "production hosting-index" "deploy hosting-index staging $INDEX_IMG"
refused "production hosting-index" "deploy hosting-index $INDEX_IMG extra"
refused "production $AD4M" "sh -c id"
refused "production $AD4M" "status identity-store;id"
refused "" "status identity-store"
refused "development $AD4M" "status identity-store"

# Each key reaches only the services its line names.
refused "production $AD4M" "deploy hosting-index $INDEX_IMG"
refused "staging $AD4M" "status hosting-index"
refused "staging hosting-index" "deploy identity-store $IMG"
refused "production hosting-index" "rollback link-server"
refused "production $AD4M" "status identity-store,link-server"
refused production "status identity-store"
refused "production hosting-idx" "status hosting-index"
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
refusal production "status identity-store" "authorized_keys names no service"
refusal "production hosting-idx" "status hosting-index" "names an unknown service 'hosting-idx'"
refusal "production $AD4M" "status hosting-index" "this key may only touch $AD4M"

# A word with shell syntax reaches deploy.sh as one plain argument (which refuses it as an
# image), never a shell.
passes "production $AD4M" "deploy identity-store \$(id)" "args: identity-store production \$(id)"
passes "production $AD4M" "deploy identity-store ;id" "args: identity-store production ;id"

if ((fails)); then echo "$fails failed"; exit 1; fi
echo "all checks passed"
