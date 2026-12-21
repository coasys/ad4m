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

passes production "deploy identity-store $IMG" "args: identity-store production $IMG"
passes staging "deploy link-server $IMG" "args: link-server staging $IMG"
passes production "rollback identity-store" "args: rollback identity-store production"
passes staging "status link-server" "args: status link-server staging"
passes staging "deploy hosting-index $INDEX_IMG" "args: hosting-index staging $INDEX_IMG"
passes production "rollback hosting-index" "args: rollback hosting-index production"
passes production "status hosting-index" "args: status hosting-index production"

refused production ""
refused production "deploy identity-store"
refused production "deploy identity-store $IMG extra"
refused production "deploy keygen $IMG"
refused production "keygen production $IMG"
refused production "deploy identity-store staging $IMG"
refused production "status other-service"
refused production "status hosting-index2"
refused production "deploy hosting-index"
refused production "deploy hosting-index staging $INDEX_IMG"
refused production "deploy hosting-index $INDEX_IMG extra"
refused production "sh -c id"
refused production "status identity-store;id"
refused "" "status identity-store"
refused development "status identity-store"

# A key limited to one service reaches only that service.
passes "staging hosting-index" "deploy hosting-index $INDEX_IMG" "args: hosting-index staging $INDEX_IMG"
passes "production hosting-index" "status hosting-index" "args: status hosting-index production"
refused "staging hosting-index" "deploy identity-store $IMG"
refused "production hosting-index" "rollback link-server"
refused "production hosting-idx" "status hosting-index"
out=$(SSH_ORIGINAL_COMMAND="status hosting-index" "$CMD" production hosting-idx 2>&1) || true
if [[ $out == *"names an unknown service 'hosting-idx'"* ]]; then
  echo "ok - an unknown service in authorized_keys is named in the refusal"
else
  echo "not ok - an unknown service in authorized_keys is not named in the refusal"; fails=$((fails + 1))
fi

# A word with shell syntax reaches deploy.sh as one plain argument (which refuses it as an
# image), never a shell.
passes production "deploy identity-store \$(id)" "args: identity-store production \$(id)"
passes production "deploy identity-store ;id" "args: identity-store production ;id"

if ((fails)); then echo "$fails failed"; exit 1; fi
echo "all checks passed"
