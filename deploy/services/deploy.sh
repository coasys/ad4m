#!/usr/bin/env bash
# Deploys a service image, named by digest, to this host: the identity store, the link
# server, the hosting index or the TURN relay (coturn), in one environment (staging or
# production). The Services and Relay workflows reach it over SSH through the deploy key's
# forced command (ssh-command.sh); setup, files and rollback by hand:
# deploy/services/README.md.
#
#   deploy.sh <service> <environment> <image@sha256:digest>   deploy that image
#   deploy.sh rollback <service> <environment>                go back to the previous image
#   deploy.sh status <service> <environment>                  print status.json
#   deploy.sh keygen <environment> <image@sha256:digest>      identity store: make its head key
#
#   lock -- image already running, healthy? -- yes --> exit 0 (nothing changes)
#     | no
#   pull by digest (fails --> nothing touched, last_result failed)
#     |
#   remove the running container -- start the image -- gate: running and the health URL
#     | ok                            answers 2xx within the gate time
#   status.json: deployed_image = new, previous_image = the one before
#                                     (fails --> remove it, start the last good image, gate;
#                                      that fails too --> nothing runs, last_result failed_down;
#                                      failed_unknown when Docker cannot confirm the removal)
#
# The image is always named by digest, and its repository must be the service's own (the
# table below), so the workflow cannot be made to run any other image. The container keeps
# its data in a named volume; the script never deletes a volume. A rollback goes back to
# the image only: the stores have no migrations and no snapshot is taken (see the README).
#
# The container's environment is the environment's env file; its DEPLOY_* lines are for this
# script and are not passed on. The script reads no secret value itself, but for coturn's: a
# coturn deploy reads the relay's shared secret on stdin (the Relay workflow sends it over SSH)
# and renders the relay's config with it (coturn/render-config.sh) into the state dir, mode 600.
# The config is part of what runs: a deploy of the running image with a changed config (a new
# secret, or a new template or env file) restarts the relay, and a failed gate goes back to the
# last good image with the last config that passed a gate (the same image too, when only the
# config changed). A rollback keeps the current config. The relay runs on a Docker network of its
# own (named like the container) at the fixed address of its config's relay-ip. A coturn deploy
# or rollback first prints `deploy: scripts <id>` (coturn/scripts-id.sh), which the Relay
# workflow compares with its push.
#
# Environment of the script (defaults in brackets):
#   COASYS_DEPLOY_CONFIG        dir of the env files <service>-<environment>.env [~/.config/coasys-deploy]
#   COASYS_DEPLOY_STATE         dir of the state per service and environment [~/.local/share/coasys-deploy]
#   COASYS_DEPLOY_GATE_SECONDS  time the new container has to become healthy [90]
#   COASYS_DEPLOY_PREFIX        prefix of container and volume names [coasys]
#   COASYS_DEPLOY_IMAGE_REPO    the image repository to accept instead of the service's own (tests)
#
# Env file (host side; every other line goes to the container):
#   DEPLOY_PORT          required; the host port, bound to DEPLOY_BIND
#   DEPLOY_BIND          the host address to bind [127.0.0.1]; the tunnel or Caddy reaches it
#   DEPLOY_SECRETS_DIR   optional; a host dir mounted read-only at /secrets in the container
# and for coturn (DEPLOY_PORT is the host port of its metrics, the health check):
#   DEPLOY_TURN_EXTERNAL_IP  required; the host's public IPv4, which clients reach
#   DEPLOY_TURN_TLS_DIR      required; a host dir with fullchain.pem and privkey.pem of the relay's
#                            name, readable by this user, mounted read-only at /tls
#   DEPLOY_TURN_TLS_PORT     the public port of `turns:` [443]
#   DEPLOY_TURN_PORTS        the relay port range, published one to one [49152-49407]
#   DEPLOY_TURN_RELAY_IP     the container's address on its own network, a /24 of it with the
#                            gateway at .1 [172.31.254.2]; a free private subnet on this host
set -euo pipefail
umask 077
HERE=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)

# --- The per-service table: image repository, container port, health path, fixed container env.
declare -A IMAGE_REPO=(
  [identity-store]=ghcr.io/coasys/identity-store
  [link-server]=ghcr.io/coasys/link-server
  [hosting-index]=ghcr.io/coasys/hosting-index
  [coturn]=docker.io/coturn/coturn
)
declare -A CONTAINER_PORT=([identity-store]=8080 [link-server]=3456 [hosting-index]=3000 [coturn]=9641)
declare -A HEALTH_PATH=([identity-store]=/v1/health [link-server]=/health [hosting-index]=/hosts [coturn]=/metrics)
declare -A FIXED_ENV=(
  [identity-store]="IDENTITY_STORE_LISTEN=0.0.0.0:8080 IDENTITY_STORE_DB=/data/identity-store.sqlite IDENTITY_STORE_KEY=/data/store-key"
  [link-server]="PORT=3456 HOST=0.0.0.0 DATA_DIR=/data"
  # The index keeps ./data of its working directory, which is / in its image: that is /data.
  [hosting-index]="PORT=3000"
  # coturn takes its settings from its config file only.
  [coturn]=""
)
# Where the data volume goes in the container.
declare -A DATA_DIR=([identity-store]=/data [link-server]=/data [hosting-index]=/data [coturn]=/var/lib/coturn)

CONFIG=${COASYS_DEPLOY_CONFIG:-$HOME/.config/coasys-deploy}
STATE_ROOT=${COASYS_DEPLOY_STATE:-$HOME/.local/share/coasys-deploy}
GATE_SECONDS=${COASYS_DEPLOY_GATE_SECONDS:-90}
PREFIX=${COASYS_DEPLOY_PREFIX:-coasys}

log() { echo "deploy: $*"; }
die() { echo "deploy: $*" >&2; exit "${2:-2}"; }
usage() {
  echo "usage: deploy.sh <service> <environment> <image@sha256:digest>" >&2
  echo "       deploy.sh rollback|status <service> <environment>" >&2
  echo "       deploy.sh keygen <environment> <image@sha256:digest>" >&2
  exit 2
}

COMMAND=deploy
case ${1:-} in
  rollback | status) COMMAND=$1; shift; (($# == 2)) || usage ;;
  keygen) COMMAND=$1; shift; (($# == 2)) || usage; set -- identity-store "$1" "$2" ;;
  *) (($# == 3)) || usage ;;
esac
SERVICE=$1
ENVIRONMENT=$2
IMAGE_ARG=${3:-}

[[ -v IMAGE_REPO[$SERVICE] ]] || die "unknown service '$SERVICE' (identity-store, link-server, hosting-index or coturn)"
[[ $ENVIRONMENT =~ ^(staging|production)$ ]] || die "unknown environment '$ENVIRONMENT' (staging or production)"
REPO=${COASYS_DEPLOY_IMAGE_REPO:-${IMAGE_REPO[$SERVICE]}}

NAME=$PREFIX-$SERVICE-$ENVIRONMENT
VOLUME=$NAME-data
STATE=$STATE_ROOT/$SERVICE-$ENVIRONMENT
STATUS=$STATE/status.json
ENV_FILE=$CONFIG/$SERVICE-$ENVIRONMENT.env

# An image must be `<repo>@sha256:<64 hex>`: a tag moves, and another repository is not ours.
valid_image() {
  [[ $1 == "$REPO"@sha256:* && ${1#"$REPO"@sha256:} =~ ^[0-9a-f]{64}$ ]]
}

mkdir -p "$STATE"
field() { jq -r --arg k "$1" '.[$k] // empty' "$STATUS" 2>/dev/null || true; }

if [[ $COMMAND == status ]]; then
  [[ -s $STATUS ]] || die "no deploy recorded for $SERVICE $ENVIRONMENT yet" 1
  cat "$STATUS"
  exit 0
fi

if [[ $COMMAND == keygen ]]; then
  valid_image "$IMAGE_ARG" || die "not an image of $REPO by digest: '$IMAGE_ARG'"
  docker pull --quiet "$IMAGE_ARG" >/dev/null
  # The key goes into the data volume, where the container reads it. `keygen` refuses to
  # overwrite a key that exists.
  docker run --rm -v "$VOLUME:/data" "$IMAGE_ARG" keygen
  exit 0
fi

# The relay's scripts are this checkout's: the Relay workflow checks that they are its push's.
if [[ $SERVICE == coturn ]]; then log "scripts $("$HERE/coturn/scripts-id.sh")"; fi

exec 9>"$STATE/deploy.lock"
if ! flock -n 9; then
  log "another deploy of $SERVICE $ENVIRONMENT is running"
  exit 1
fi

[[ -s $STATUS ]] || echo '{}' >"$STATUS"

# set_status key value [key value ...]: merges into status.json; a value "null" is JSON null.
set_status() {
  local filter='.' args=() i=0
  while (($# >= 2)); do
    if [[ $2 == null ]]; then
      filter+=" | .[\"$1\"] = null"
    else
      filter+=" | .[\"$1\"] = \$v$i"
      args+=(--arg "v$i" "$2")
      i=$((i + 1))
    fi
    shift 2
  done
  jq "${args[@]}" "$filter" "$STATUS" >"$STATUS.tmp" && mv "$STATUS.tmp" "$STATUS"
}
now() { date -u +%Y-%m-%dT%H:%M:%SZ; }

read_env_file() {
  [[ -f $ENV_FILE ]] || die "no env file $ENV_FILE (deploy/services/README.md, step 3)"
  # A secrets file others can read is a mistake worth stopping for.
  (((8#$(stat -c %a "$ENV_FILE") & 4) == 0)) || die "$ENV_FILE is readable by everyone; chmod 600 it"
  PORT=$(sed -n 's/^DEPLOY_PORT=//p' "$ENV_FILE" | tail -1)
  BIND=$(sed -n 's/^DEPLOY_BIND=//p' "$ENV_FILE" | tail -1)
  SECRETS_DIR=$(sed -n 's/^DEPLOY_SECRETS_DIR=//p' "$ENV_FILE" | tail -1)
  BIND=${BIND:-127.0.0.1}
  # The address the health check calls: the bound one, or loopback for a wildcard bind.
  HEALTH_HOST=$BIND
  [[ $BIND == 0.0.0.0 ]] && HEALTH_HOST=127.0.0.1
  [[ $PORT =~ ^[0-9]+$ ]] || die "$ENV_FILE: DEPLOY_PORT must be a port number"
  # A self-hosted link server runs without a membrane by default; a Coasys one never does.
  # Blanks and commas are dropped first, as the services read the values: `MEMBRANE_AUD= ` or
  # `MEMBRANE_STORE_KEYS=,` would turn the membrane off.
  if [[ $SERVICE == link-server && -z $(sed -n 's/^MEMBRANE_STORE_KEYS=//p' "$ENV_FILE" | tail -1 | tr -d ', \t\r') ]]; then
    die "$ENV_FILE: MEMBRANE_STORE_KEYS must name the store keys of the universe (deploy/services/README.md)"
  fi
  # Likewise a Coasys identity store: a did:key agent record needs a membrane (MEMBRANE_AUD).
  if [[ $SERVICE == identity-store && -z $(sed -n 's/^MEMBRANE_AUD=//p' "$ENV_FILE" | tail -1 | tr -d ' \t\r') ]]; then
    die "$ENV_FILE: MEMBRANE_AUD is missing, empty or blank; it must name the store's own host (deploy/services/README.md)"
  fi
  # Written outside the repo's reach and removed on exit: the container's own env file.
  CONTAINER_ENV=$(mktemp)
  # sed, not grep -v: a file of only DEPLOY_ lines is fine, and any read error stops the deploy
  # before the running container is touched.
  sed '/^DEPLOY_/d' "$ENV_FILE" >"$CONTAINER_ENV"
  [[ $SERVICE == coturn ]] && read_turn_settings
  return 0
}

# --- coturn: its host settings, and its config rendered with the secret from stdin.
TURN_CONF=$STATE/turnserver.conf
CONFIG_CHANGED=false

read_turn_settings() {
  TURN_IP=$(sed -n 's/^DEPLOY_TURN_EXTERNAL_IP=//p' "$ENV_FILE" | tail -1)
  TURN_TLS_DIR=$(sed -n 's/^DEPLOY_TURN_TLS_DIR=//p' "$ENV_FILE" | tail -1)
  TURN_TLS_PORT=$(sed -n 's/^DEPLOY_TURN_TLS_PORT=//p' "$ENV_FILE" | tail -1)
  TURN_PORTS=$(sed -n 's/^DEPLOY_TURN_PORTS=//p' "$ENV_FILE" | tail -1)
  TURN_RELAY_IP=$(sed -n 's/^DEPLOY_TURN_RELAY_IP=//p' "$ENV_FILE" | tail -1)
  TURN_TLS_PORT=${TURN_TLS_PORT:-443}
  TURN_PORTS=${TURN_PORTS:-49152-49407}
  TURN_RELAY_IP=${TURN_RELAY_IP:-172.31.254.2}
  [[ -n $TURN_IP ]] || die "$ENV_FILE: DEPLOY_TURN_EXTERNAL_IP must be the host's public IPv4 (deploy/services/README.md)"
  [[ $TURN_TLS_DIR == /* ]] || die "$ENV_FILE: DEPLOY_TURN_TLS_DIR must be the absolute path of the relay's certificate dir"
  [[ -r $TURN_TLS_DIR/fullchain.pem && -r $TURN_TLS_DIR/privkey.pem ]] \
    || die "$TURN_TLS_DIR must hold fullchain.pem and privkey.pem, readable by $(id -un)"
  [[ $TURN_TLS_PORT =~ ^[0-9]{1,5}$ ]] || die "$ENV_FILE: DEPLOY_TURN_TLS_PORT must be a port number"
  # render-config.sh checks the range itself; the published ports must be the same.
  [[ $TURN_PORTS =~ ^[0-9]+-[0-9]+$ ]] || die "$ENV_FILE: DEPLOY_TURN_PORTS must be <min>-<max>"
}

# render_turn_config: the config of this deploy, from the secret on stdin, as $TURN_CONF.next;
# CONFIG_CHANGED tells whether it differs from the one in place.
render_turn_config() {
  rm -f "$TURN_CONF.next"
  [[ -t 0 ]] && die "a coturn deploy reads the relay's shared secret on stdin"
  "$HERE/coturn/render-config.sh" "$TURN_IP" "$TURN_PORTS" "$TURN_RELAY_IP" >"$TURN_CONF.next" \
    || { rm -f "$TURN_CONF.next"; die "no config rendered; the running relay is untouched"; }
  if ! cmp -s "$TURN_CONF.next" "$TURN_CONF"; then CONFIG_CHANGED=true; fi
}

# use_next_config / keep_good_config / use_good_config: the swap of the config with the image.
# .good is the config of the last container that passed its gate, written only then, so a config
# that failed never becomes the one to go back to.
use_next_config() {
  [[ -f $TURN_CONF.next ]] || return 0
  mv "$TURN_CONF.next" "$TURN_CONF"
}
keep_good_config() {
  [[ $SERVICE == coturn && -f $TURN_CONF ]] || return 0
  cp -p "$TURN_CONF" "$TURN_CONF.good"
}
use_good_config() {
  [[ -f $TURN_CONF.good ]] || return 0
  cp -p "$TURN_CONF.good" "$TURN_CONF"
}

# turn_network: the relay's own Docker network, with the subnet of the relay-ip of the config in
# place; start runs the container on it at that address, the one its config maps the public
# address to (coturn/turnserver.conf). Sets TURN_RUN_IP.
turn_network() {
  local subnet have
  TURN_RUN_IP=$(sed -n 's/^relay-ip=//p' "$TURN_CONF" | tail -1)
  [[ -n $TURN_RUN_IP ]] || { log "$TURN_CONF names no relay-ip: deploy with the secret first"; return 1; }
  subnet=${TURN_RUN_IP%.*}.0/24
  have=$(docker network inspect -f '{{range .IPAM.Config}}{{.Subnet}}{{end}}' "$NAME" 2>/dev/null || true)
  [[ $have == "$subnet" ]] && return 0
  # Only this relay's container uses the network, and start has just removed it.
  if [[ -n $have ]]; then docker network rm "$NAME" >/dev/null || return 1; fi
  docker network create --subnet "$subnet" "$NAME" >/dev/null
}

# start <image>: removes the container of this service and environment, then runs <image>.
start() {
  local image=$1 args=() kv
  docker rm -f "$NAME" >/dev/null 2>&1 || true
  args=(run -d --name "$NAME" --restart unless-stopped
    --security-opt no-new-privileges
    --log-opt max-size=10m --log-opt max-file=5
    -p "$BIND:$PORT:${CONTAINER_PORT[$SERVICE]}"
    -v "$VOLUME:${DATA_DIR[$SERVICE]}"
    --env-file "$CONTAINER_ENV")
  if [[ $SERVICE == coturn ]]; then
    [[ -f $TURN_CONF ]] || { log "no relay config $TURN_CONF: deploy with the secret first"; return 1; }
    turn_network || return 1
    # As this user, so it reads its config (mode 600) and the certificate as this user does. The
    # public ports listen on every address; Docker opens them ahead of ufw (README, host setup).
    args+=(--user "$(id -u):$(id -g)"
      --network "$NAME" --ip "$TURN_RUN_IP"
      -v "$TURN_CONF:/etc/coturn/turnserver.conf:ro"
      -v "$TURN_TLS_DIR:/tls:ro"
      -p "$TURN_TLS_PORT:5349/tcp"
      -p 3478:3478/udp
      -p "$TURN_PORTS:$TURN_PORTS/udp")
  fi
  # Fixed container settings come after the env file, so a line in it cannot move them.
  for kv in ${FIXED_ENV[$SERVICE]}; do args+=(-e "$kv"); done
  [[ -n $SECRETS_DIR ]] && args+=(-v "$SECRETS_DIR:/secrets:ro")
  if [[ $SERVICE == coturn ]]; then
    docker "${args[@]}" "$image" -c /etc/coturn/turnserver.conf >/dev/null
  else
    docker "${args[@]}" "$image" >/dev/null
  fi
}

# answers: the health URL answers 2xx in full (http-ok.sh).
answers() {
  "$HERE/http-ok.sh" "http://$HEALTH_HOST:$PORT${HEALTH_PATH[$SERVICE]}" 3 2>/dev/null
}

# gate: the container runs and the health URL answers 2xx, within the gate time.
gate() {
  local deadline=$((SECONDS + GATE_SECONDS)) state
  local url=http://$HEALTH_HOST:$PORT${HEALTH_PATH[$SERVICE]}
  while ((SECONDS < deadline)); do
    # Bounded: a hung Docker daemon counts as not running, so the gate fails and the lock frees.
    state=$(timeout 5 docker inspect -f '{{.State.Running}} {{.State.Restarting}} {{.RestartCount}}' "$NAME" 2>/dev/null || echo "false false 0")
    if [[ $state != "true false 0" ]]; then
      log "the container is not staying up ($state)"
      return 1
    fi
    if answers; then
      return 0
    fi
    sleep 1
  done
  log "no answer from $url within ${GATE_SECONDS} s"
  return 1
}

# running <image>: this image runs in the container, and answers.
running() {
  [[ $CONFIG_CHANGED == false ]] || return 1
  [[ $(timeout 5 docker inspect -f '{{.Config.Image}} {{.State.Running}}' "$NAME" 2>/dev/null || true) == "$1 true" ]] \
    && answers
}

# move_to <image> <result>: the whole swap; <result> is what last_result becomes on success.
move_to() {
  local target=$1 result=$2 good previous last_good
  good=$(field deployed_image)
  previous=$(field previous_image)
  last_good=$good

  if running "$target"; then
    # A deploy whose status write failed left the record behind the container: record it now,
    # keeping the recorded image as the one to go back to.
    if [[ $good != "$target" ]]; then
      set_status deployed_image "$target" previous_image "${good:-null}" deployed_at "$(now)" last_result "$result" message "null"
      log "$target was already running; recorded it"
    else
      log "$target is already running; nothing to do"
    fi
    return 0
  fi

  log "pulling $target"
  # A digest already on the host is that exact image, so a registry outage does not block a
  # rollback to it.
  if ! docker pull --quiet "$target" >/dev/null && ! docker image inspect "$target" >/dev/null 2>&1; then
    set_status last_result failed last_failed_image "$target" last_failed_at "$(now)" message "pull failed; the running container is untouched"
    log "pull failed; the running container is untouched"
    return 1
  fi

  log "starting $target as $NAME on $BIND:$PORT"
  [[ $CONFIG_CHANGED == true ]] && log "with a changed config"
  use_next_config
  if start "$target" && gate; then
    # Repairing the recorded image (it was not running) keeps the previous one as it was.
    [[ $good == "$target" ]] && good=$previous
    keep_good_config
    set_status deployed_image "$target" previous_image "${good:-null}" deployed_at "$(now)" last_result "$result" message "null"
    log "$result: $target"
    return 0
  fi

  log "the new image failed; last logs:"
  docker logs --tail 20 "$NAME" 2>&1 | sed 's/^/    /' || true
  # The way back: the last good image, with the config it ran with. A coturn deploy of the same
  # image with a new config goes back to the last good config.
  if [[ -n $last_good && ($last_good != "$target" || ($CONFIG_CHANGED == true && -f $TURN_CONF.good)) ]]; then
    log "going back to $last_good"
    use_good_config
    if start "$last_good" && gate; then
      if [[ $last_good == "$target" ]]; then
        set_status last_result failed last_failed_image "$target" last_failed_at "$(now)" message "the new config failed its gate; $last_good runs again with the last good config"
      else
        set_status last_result failed last_failed_image "$target" last_failed_at "$(now)" message "the new image failed its gate; $last_good runs again"
      fi
      return 1
    fi
  fi
  docker rm -f "$NAME" >/dev/null 2>&1 || true
  # Gone only when a container list that succeeded does not name it.
  local left
  if ! left=$(docker ps -aq --filter "name=^${NAME}\$" 2>/dev/null) || [[ -n $left ]]; then
    set_status last_result failed_unknown last_failed_image "$target" last_failed_at "$(now)" message "the new image failed its gate, and Docker could not confirm the container was removed"
    log "the container's state is unknown; check docker ps"
    return 1
  fi
  set_status last_result failed_down last_failed_image "$target" last_failed_at "$(now)" message "the new image failed its gate and nothing runs"
  log "nothing runs now"
  return 1
}

CONTAINER_ENV=
trap '[[ -z $CONTAINER_ENV ]] || rm -f "$CONTAINER_ENV"' EXIT
read_env_file

if [[ $COMMAND == rollback ]]; then
  target=$(field previous_image)
  [[ -n $target ]] || die "no previous image recorded for $SERVICE $ENVIRONMENT" 1
  valid_image "$target" || die "the recorded previous image is not valid: $target" 1
  # A rollback runs with the config in place, never one a broken deploy left behind.
  rm -f "$TURN_CONF.next"
  move_to "$target" rolled_back
else
  valid_image "$IMAGE_ARG" || die "not an image of $REPO by digest: '$IMAGE_ARG'"
  [[ $SERVICE == coturn ]] && render_turn_config
  move_to "$IMAGE_ARG" deployed
fi
