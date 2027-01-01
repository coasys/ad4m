#!/usr/bin/env bash
# Runs a coturn deploy of deploy/services/deploy.sh against real Docker: the pinned coturn image
# (deploy/services/coturn/image), pushed to a throwaway registry on localhost and deployed by
# digest with a self-signed certificate, then checked as the Relay workflow checks it
# (coturn/check-relay.sh). Checks the refusal of a deploy without a secret or host settings, the
# health gate, a deploy that changes nothing, two clients that meet relay to relay, a new secret on
# the running image (a restart), the roll back of a config that fails the gate on the same image to
# the last good config, and of an image that exits to the last good image with the config it ran
# with, the rollback subcommand, the id of the scripts in the output, and that the secret is in no
# argument, container setting or output.
#
# Publishes 3478/udp, a TLS port and a relay range on this host (DEPLOY_TEST_TURN_PORT_BASE,
# 28580: metrics, TLS at +1, relay range +10..+19). Needs docker, curl, jq, flock, openssl,
# python3. The relay's network has the subnet of DEPLOY_TEST_TURN_RELAY_IP (172.31.253.2: its
# /24 must be free here). Every container, network, volume and the registry it makes is named
# coasys-turntest-<pid>-* and removed on exit.
# Usage: coturn.test.sh
set -euo pipefail

HERE=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
DEPLOY=$HERE/../deploy.sh
CHECK=$HERE/../coturn/check-relay.sh
PINNED=$(grep -v '^#' "$HERE/../coturn/image" | head -1)
P=coasys-turntest-$$
BASE=${DEPLOY_TEST_TURN_PORT_BASE:-28580}
METRICS=$BASE
TLS=$((BASE + 1))
RANGE=$((BASE + 10))-$((BASE + 19))
RELAY_IP=${DEPLOY_TEST_TURN_RELAY_IP:-172.31.253.2}
T=$(mktemp -d)

cleanup() {
  local c
  for c in $(docker ps -aq --filter "name=^${P}-" 2>/dev/null); do docker rm -f "$c" >/dev/null 2>&1 || true; done
  for c in $(docker network ls -q --filter "name=^${P}-" 2>/dev/null); do docker network rm "$c" >/dev/null 2>&1 || true; done
  # shellcheck disable=SC2046
  docker volume rm -f $(docker volume ls -q --filter "name=^${P}-" 2>/dev/null) >/dev/null 2>&1 || true
  rm -rf "$T"
}
trap cleanup EXIT

failures=0
check() { # check <description> <command...>
  local what=$1
  shift
  if "$@" >"$T/check.out" 2>&1; then
    echo "ok - $what"
  else
    echo "not ok - $what"
    sed 's/^/#   /' "$T/check.out"
    [[ -f $T/out ]] && sed 's/^/#   | /' "$T/out"
    failures=$((failures + 1))
  fi
}

# --- A registry of our own, so the script pulls by digest as it does from Docker Hub.
docker run -d --name "$P-registry" -p 127.0.0.1:0:5000 registry:2 >/dev/null
REG=localhost:$(docker port "$P-registry" 5000/tcp | head -1 | sed 's/.*://')
for _ in $(seq 1 50); do
  if curl -fs "http://$REG/v2/" >/dev/null; then break; fi
  sleep 0.2
done
curl -fs "http://$REG/v2/" >/dev/null || { echo "the test registry does not answer"; exit 1; }
docker pull --quiet "$PINNED" >/dev/null

derive() { # derive <name> <dockerfile lines...>: the pinned image plus lines, by digest
  local name=$1 dir
  shift
  dir=$(mktemp -d -p "$T")
  { echo "FROM $PINNED"; printf '%s\n' "$@"; } >"$dir/Dockerfile"
  docker build -q -t "$REG/coturn:$name" "$dir" >/dev/null
  docker push "$REG/coturn:$name" >/dev/null
  docker image inspect -f '{{index .RepoDigests 0}}' "$REG/coturn:$name"
}
V1=$(derive v1 'LABEL test.version=1')
V2=$(derive v2 'LABEL test.version=2')
EXITS=$(derive exits 'ENTRYPOINT ["false"]')

# --- The host: a certificate for turn.test, the env file, three secrets.
mkdir -p "$T/config" "$T/tls"
openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:prime256v1 -nodes -days 1 -subj /CN=turn.test \
  -addext subjectAltName=DNS:turn.test -keyout "$T/tls/privkey.pem" -out "$T/tls/fullchain.pem" 2>/dev/null
chmod 600 "$T/tls/privkey.pem"
ENV_FILE=$T/config/coturn-staging.env
env_file() { # env_file [lines to leave out, as a sed address]
  printf '%s\n' "DEPLOY_PORT=$METRICS" "DEPLOY_TURN_EXTERNAL_IP=203.0.113.7" "DEPLOY_TURN_TLS_DIR=$T/tls" \
    "DEPLOY_TURN_TLS_PORT=$TLS" "DEPLOY_TURN_PORTS=$RANGE" "DEPLOY_TURN_RELAY_IP=$RELAY_IP" | sed "${1:-/^\$/d}" >"$ENV_FILE"
  chmod 600 "$ENV_FILE"
}
env_file
A=$(openssl rand -hex 32)
B=$(openssl rand -hex 32)
C=$(openssl rand -hex 32)

export COASYS_DEPLOY_CONFIG=$T/config COASYS_DEPLOY_STATE=$T/state COASYS_DEPLOY_PREFIX=$P
export COASYS_DEPLOY_GATE_SECONDS=${DEPLOY_TEST_GATE_SECONDS:-30} COASYS_DEPLOY_IMAGE_REPO=$REG/coturn
NAME=$P-coturn-staging
CONF=$T/state/coturn-staging/turnserver.conf

deploy() { # deploy <image> <secret>: as ssh-command.sh runs it, the secret on stdin
  printf '%s\n' "$2" | "$DEPLOY" coturn staging "$1" >"$T/out" 2>&1
}
fails() { ! "$@"; }
relay_takes() { # relay_takes <secret>: the public check passes with it
  TURN_SECRET=$1 COASYS_COTURN_IMAGE=$PINNED COASYS_RELAY_CHECK_ADDRESS=127.0.0.1 \
    COASYS_RELAY_CHECK_CA=$T/tls/fullchain.pem "$CHECK" turn.test "$TLS"
}
relays_meet() { # relays_meet <secret>: two clients reach each other through their relay addresses only
  local user credential out
  user="$(($(date +%s) + 300)):relay-test"
  credential=$(TURN_SECRET=$1 USER_NAME=$user python3 -c '
import base64, hashlib, hmac, os
key = os.environ["TURN_SECRET"].encode()
print(base64.b64encode(hmac.new(key, os.environ["USER_NAME"].encode(), hashlib.sha1).digest()).decode())')
  # -y: client to client, each sending to the other's relay address (this host's EXTERNAL_IP).
  out=$(docker run --rm --network host -v "$T/tls/fullchain.pem:/check-ca.pem:ro" --entrypoint turnutils_uclient \
    "$PINNED" -t -S -p "$TLS" -E /check-ca.pem -u "$user" -w "$credential" -y -n 5 -m 1 -l 120 127.0.0.1 2>&1 || true)
  # Messages arrive, and no request failed (a denied peer is `error 403`). The first ones can be
  # lost while the other side's permission is not yet in place.
  local totals
  totals=$(grep -o 'tot_send_msgs=[0-9]*, tot_recv_msgs=[0-9]*' <<<"$out" | tail -1)
  if [[ $out != *"error "* && $totals =~ tot_send_msgs=([0-9]+),\ tot_recv_msgs=([0-9]+) ]] \
    && ((BASH_REMATCH[2] > 0 && 2 * BASH_REMATCH[2] >= BASH_REMATCH[1])); then
    return 0
  fi
  printf '%s\n' "$out" | grep -E 'error|tot_|lost|Cannot' | tail -8
  return 1
}
status() { jq -r ".$1 // empty" "$T/state/coturn-staging/status.json"; }
cid() { docker inspect -f '{{.Id}}' "$NAME"; }
running_image() { docker inspect -f '{{.Config.Image}}' "$NAME"; }
is_down() { ! docker inspect "$NAME" >/dev/null 2>&1; }
eq() { [[ $1 == "$2" ]] || { echo "got '$1', want '$2'"; return 1; }; }
out_says() { grep -qF -- "$1" "$T/out" || { echo "the output does not say '$1'"; return 1; }; }

# --- Refusals: nothing runs.
no_secret() { "$DEPLOY" coturn staging "$V1" </dev/null >"$T/out" 2>&1; }
check "a deploy without a secret is refused" fails no_secret
check "  and says so" out_says "no secret on stdin"
check "  and nothing runs" is_down
check "a short secret is refused" fails deploy "$V1" short
check "  and nothing runs" is_down
env_file '/DEPLOY_TURN_EXTERNAL_IP/d'
check "an env file without DEPLOY_TURN_EXTERNAL_IP is refused" fails deploy "$V1" "$A"
check "  and says so" out_says "DEPLOY_TURN_EXTERNAL_IP"
env_file '/DEPLOY_TURN_TLS_DIR/d'
check "an env file without DEPLOY_TURN_TLS_DIR is refused" fails deploy "$V1" "$A"
env_file
check "a tag is refused" fails deploy "$REG/coturn:v1" "$A"
check "the coturn image of another repository is refused" fails deploy "ghcr.io/other/coturn@${V1#*@}" "$A"
check "  and nothing runs" is_down

# --- A first deploy.
check "deploy v1 with secret A" deploy "$V1" "$A"
check "  v1 runs" eq "$(running_image)" "$V1"
check "  says the id of its scripts" out_says "deploy: scripts $("$HERE/../coturn/scripts-id.sh")"
check "  on the relay's network at the relay address" eq "$(docker inspect -f "{{(index .NetworkSettings.Networks \"$NAME\").IPAddress}}" "$NAME")" "$RELAY_IP"
check "  its metrics answer on loopback" curl -fsS -o /dev/null "http://127.0.0.1:$METRICS/metrics"
check "  the relay takes a login made from A" relay_takes "$A"
check "  and refuses one made from B" fails relay_takes "$B"
check "  two of its clients reach each other relay to relay" relays_meet "$A"
check "  status records v1" eq "$(status deployed_image)" "$V1"
check "  the config is mode 600" eq "$(stat -c %a "$CONF")" 600
check "  the container runs as this user" eq "$(docker inspect -f '{{.Config.User}}' "$NAME")" "$(id -u):$(id -g)"
check "  the secret is in no container setting" fails grep -qF "$A" <(docker inspect "$NAME")
check "  nor in the deploy output" fails grep -qF "$A" "$T/out"
check "  nor in the relay's logs" fails grep -qF "$A" <(docker logs "$NAME" 2>&1)

# --- The same image and secret: nothing changes.
before=$(cid)
check "deploy v1 with A again" deploy "$V1" "$A"
check "  says nothing to do" out_says "already running; nothing to do"
check "  the container is the same" eq "$(cid)" "$before"

# --- A new secret on the running image: a restart with the new config.
check "deploy v1 with secret B" deploy "$V1" "$B"
check "  the container is new" fails eq "$(cid)" "$before"
check "  says the config changed" out_says "with a changed config"
check "  the relay takes B" relay_takes "$B"
check "  and no longer A" fails relay_takes "$A"
check "  no previous image is recorded" eq "$(status previous_image)" ""

# --- A new image.
check "deploy v2 with B" deploy "$V2" "$B"
check "  v2 runs" eq "$(running_image)" "$V2"
check "  previous is v1" eq "$(status previous_image)" "$V1"

# --- The same image with a config that fails the gate (no metrics): back to v2 with B's config.
good_conf=$(cat "$CONF")
before=$(cid)
grep -vx prometheus "$HERE/../coturn/turnserver.conf" >"$T/no-metrics.conf"
bad_config() { COASYS_COTURN_TEMPLATE=$T/no-metrics.conf COASYS_DEPLOY_GATE_SECONDS=8 deploy "$V2" "$C"; }
check "deploy v2 with a config that fails the gate fails" fails bad_config
check "  goes back" out_says "going back to $V2"
check "  v2 runs again" eq "$(running_image)" "$V2"
check "  in a new container" fails eq "$(cid)" "$before"
check "  with the last good config" eq "$(cat "$CONF")" "$good_conf"
check "  the relay takes B" relay_takes "$B"
check "  status says failed" eq "$(status last_result)" failed
check "  deployed is still v2" eq "$(status deployed_image)" "$V2"
check "again: it fails" fails bad_config
check "  the last good config is still B's" eq "$(cat "$CONF.good")" "$good_conf"
check "  and runs" relay_takes "$B"
check "deploy v2 with B: nothing to do" deploy "$V2" "$B"
check "  says so" out_says "already running; nothing to do"

# --- An image that exits, with a new secret: back to v2 with B's config.
check "deploy an image that exits with secret C fails" fails deploy "$EXITS" "$C"
check "  v2 runs again" eq "$(running_image)" "$V2"
check "  the relay takes B, the config v2 ran with" relay_takes "$B"
check "  and not C" fails relay_takes "$C"
check "  status says failed" eq "$(status last_result)" failed
check "  deployed is still v2" eq "$(status deployed_image)" "$V2"

# --- The rollback subcommand: v1, with the config in place, no secret needed.
check "rollback" "$DEPLOY" rollback coturn staging </dev/null
check "  v1 runs" eq "$(running_image)" "$V1"
check "  the relay takes B" relay_takes "$B"
check "  status says rolled_back" eq "$(status last_result)" rolled_back

if ((failures)); then echo "$failures failed"; exit 1; fi
echo "all checks passed"
