#!/usr/bin/env bash
# Deploys a service image, named by digest, to this host: the identity store, the link
# server or the hosting index, in one environment (staging or production). The Services workflow reaches it
# over SSH through the deploy key's forced command (ssh-command.sh); setup, files and rollback
# by hand:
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
# script and are not passed on. The script reads no secret value itself.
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
set -euo pipefail
umask 077
HERE=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)

# --- The per-service table: image repository, container port, health path, fixed container env.
declare -A IMAGE_REPO=(
  [identity-store]=ghcr.io/coasys/identity-store
  [link-server]=ghcr.io/coasys/link-server
  [hosting-index]=ghcr.io/coasys/hosting-index
)
declare -A CONTAINER_PORT=([identity-store]=8080 [link-server]=3456 [hosting-index]=3000)
declare -A HEALTH_PATH=([identity-store]=/v1/health [link-server]=/health [hosting-index]=/hosts)
declare -A FIXED_ENV=(
  [identity-store]="IDENTITY_STORE_LISTEN=0.0.0.0:8080 IDENTITY_STORE_DB=/data/identity-store.sqlite IDENTITY_STORE_KEY=/data/store-key"
  [link-server]="PORT=3456 HOST=0.0.0.0 DATA_DIR=/data"
  # The index keeps ./data of its working directory, which is / in its image: that is /data.
  [hosting-index]="PORT=3000"
)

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

[[ -v IMAGE_REPO[$SERVICE] ]] || die "unknown service '$SERVICE' (identity-store, link-server or hosting-index)"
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
}

# start <image>: removes the container of this service and environment, then runs <image>.
start() {
  local image=$1 args=() kv
  docker rm -f "$NAME" >/dev/null 2>&1 || true
  args=(run -d --name "$NAME" --restart unless-stopped
    --security-opt no-new-privileges
    --log-opt max-size=10m --log-opt max-file=5
    -p "$BIND:$PORT:${CONTAINER_PORT[$SERVICE]}"
    -v "$VOLUME:/data"
    --env-file "$CONTAINER_ENV")
  # Fixed container settings come after the env file, so a line in it cannot move them.
  for kv in ${FIXED_ENV[$SERVICE]}; do args+=(-e "$kv"); done
  [[ -n $SECRETS_DIR ]] && args+=(-v "$SECRETS_DIR:/secrets:ro")
  docker "${args[@]}" "$image" >/dev/null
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
  if start "$target" && gate; then
    # Repairing the recorded image (it was not running) keeps the previous one as it was.
    [[ $good == "$target" ]] && good=$previous
    set_status deployed_image "$target" previous_image "${good:-null}" deployed_at "$(now)" last_result "$result" message "null"
    log "$result: $target"
    return 0
  fi

  log "the new image failed; last logs:"
  docker logs --tail 20 "$NAME" 2>&1 | sed 's/^/    /' || true
  if [[ -n $last_good && $last_good != "$target" ]]; then
    log "going back to $last_good"
    if start "$last_good" && gate; then
      set_status last_result failed last_failed_image "$target" last_failed_at "$(now)" message "the new image failed its gate; $last_good runs again"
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
  move_to "$target" rolled_back
else
  valid_image "$IMAGE_ARG" || die "not an image of $REPO by digest: '$IMAGE_ARG'"
  move_to "$IMAGE_ARG" deployed
fi
