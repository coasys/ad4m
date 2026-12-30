#!/usr/bin/env bash
# Runs deploy/services/deploy.sh against real Docker: the identity store's and the link
# server's own images, pushed to a throwaway registry on localhost and deployed by digest
# into a throwaway state and config dir. Checks the health gate, a deploy of the running
# digest (nothing changes), the data volume across deploys, the roll back of an image that
# exits, of one that never answers and of one that cannot be pulled, a first deploy that
# fails (nothing runs), the rollback subcommand, and the refusals (a tag, a foreign
# repository, an env file everyone can read).
#
# The hosting index's image is built from another repository (coasys/adam-executor-index). Its
# cases use that image when DEPLOY_TEST_INDEX_IMAGE names a built one, and otherwise a stand-in
# with the same contract (port 3000, /hosts, data in /data, uid 1000).
#
# Needs docker, curl, jq, flock. Builds the two images from this checkout unless
# DEPLOY_TEST_STORE_IMAGE / DEPLOY_TEST_LINK_IMAGE name built ones. Every container, volume
# and the registry it makes is named coasys-deploytest-<pid>-* and removed on exit.
# Usage: deploy.test.sh
set -euo pipefail

HERE=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
ROOT=$(cd "$HERE/../../.." && pwd)
DEPLOY=$HERE/../deploy.sh
# Per run, so a second run never removes the first one's containers and volumes.
P=coasys-deploytest-$$
PORT_BASE=${DEPLOY_TEST_PORT_BASE:-28480}
T=$(mktemp -d)

cleanup() {
  local c
  for c in $(docker ps -aq --filter "name=^${P}-" 2>/dev/null); do docker rm -f "$c" >/dev/null 2>&1 || true; done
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

# --- A registry of our own, so the script pulls by digest as it does from ghcr.io.
docker run -d --name "$P-registry" -p 127.0.0.1:0:5000 registry:2 >/dev/null
REG=localhost:$(docker port "$P-registry" 5000/tcp | head -1 | sed 's/.*://')
for _ in $(seq 1 50); do
  if curl -fs "http://$REG/v2/" >/dev/null; then break; fi
  sleep 0.2
done
curl -fs "http://$REG/v2/" >/dev/null || { echo "the test registry does not answer"; exit 1; }

if [[ -n ${DEPLOY_TEST_STORE_IMAGE:-} ]]; then
  STORE_BASE=$DEPLOY_TEST_STORE_IMAGE
else
  STORE_BASE=$P-store-base
  docker build -q -f "$ROOT/identity-store/Dockerfile" -t "$STORE_BASE" "$ROOT" >/dev/null
fi
if [[ -n ${DEPLOY_TEST_LINK_IMAGE:-} ]]; then
  LINK_BASE=$DEPLOY_TEST_LINK_IMAGE
else
  LINK_BASE=$P-link-base
  docker build -q -t "$LINK_BASE" "$ROOT/link-server" >/dev/null
fi

# derive <base> <name> <dockerfile lines...>: an image on top of <base>, pushed to the
# registry; prints its ref by digest.
derive() {
  local base=$1 name=$2 dir
  shift 2
  dir=$(mktemp -d -p "$T")
  { echo "FROM $base"; printf '%s\n' "$@"; } >"$dir/Dockerfile"
  docker build -q -t "$REG/$name:t" "$dir" >/dev/null
  docker push "$REG/$name:t" >/dev/null
  docker image inspect -f '{{index .RepoDigests 0}}' "$REG/$name:t"
}
STORE_V1=$(derive "$STORE_BASE" identity-store 'LABEL test.version=1')
STORE_V2=$(derive "$STORE_BASE" identity-store 'LABEL test.version=2')
# Exits at once, and never answers (but stays up).
STORE_EXITS=$(derive "$STORE_BASE" identity-store 'ENTRYPOINT ["false"]' 'CMD []')
STORE_SILENT=$(derive "$STORE_BASE" identity-store 'ENTRYPOINT ["sleep"]' 'CMD ["600"]')
LINK_V1=$(derive "$LINK_BASE" link-server 'LABEL test.version=1')
MISSING=$REG/identity-store@sha256:$(printf '0%.0s' $(seq 1 64))

export COASYS_DEPLOY_CONFIG=$T/config COASYS_DEPLOY_STATE=$T/state COASYS_DEPLOY_PREFIX=$P
export COASYS_DEPLOY_GATE_SECONDS=${DEPLOY_TEST_GATE_SECONDS:-60}
mkdir -p "$T/config" "$T/secrets"
env_file() { # env_file <service> <environment> <port> [extra line]
  printf 'DEPLOY_PORT=%s\nDEPLOY_SECRETS_DIR=%s\n%s\n' "$3" "$T/secrets" "${4:-}" >"$T/config/$1-$2.env"
  chmod 600 "$T/config/$1-$2.env"
}
STORE_ENV=$'POW_BITS=4\nMEMBRANE_AUD=ids.example'
env_file identity-store production "$PORT_BASE" "$STORE_ENV"
env_file identity-store staging $((PORT_BASE + 1)) 'MEMBRANE_AUD=ids.example'
LINK_ENV=$'AUTO_ADMIT=false\nMEMBRANE_STORE_KEYS=z6Mkgy6ktQoSb5o5gmCs2Z9Pbd5nADKiAb2iQnjg1SV1e166'
env_file link-server staging $((PORT_BASE + 2)) "$LINK_ENV"
echo secret >"$T/secrets/token"
chmod 644 "$T/secrets/token"

deploy() { # deploy <service> <environment> <image>; the repo of the image is the test registry's
  COASYS_DEPLOY_IMAGE_REPO=${3%@*} "$DEPLOY" "$@" >"$T/out" 2>&1
}
roll() {
  COASYS_DEPLOY_IMAGE_REPO=${3%@*} "$DEPLOY" rollback "$1" "$2" >"$T/out" 2>&1
}
status() { jq -r ".$3 // empty" "$T/state/$1-$2/status.json"; }
container() { echo "$P-$1-$2"; }
cid() { docker inspect -f '{{.Id}}' "$(container "$1" "$2")"; }
running_image() { docker inspect -f '{{.Config.Image}}' "$(container "$1" "$2")"; }
is_down() { ! docker inspect "$(container "$1" "$2")" >/dev/null 2>&1; }
healthy() { curl -fsS "http://127.0.0.1:$1$2" >/dev/null; }
store_key() { docker logs "$(container "$1" "$2")" 2>&1 | sed -n 's/.*store-key \(z6Mk[A-Za-z0-9]*\).*/\1/p' | tail -1; }
eq() { [[ $1 == "$2" ]] || { echo "got '$1', want '$2'"; return 1; }; }

S=identity-store
# --- First deploy: the image runs, answers, and is recorded.
check "deploy of a new image succeeds" deploy $S production "$STORE_V1"
check "the store answers /v1/health" healthy "$PORT_BASE" /v1/health
check "the container runs the digest asked for" eq "$(running_image $S production)" "$STORE_V1"
check "status records the deploy" eq "$(status $S production last_result)/$(status $S production deployed_image)" "deployed/$STORE_V1"
check "no previous image yet" eq "$(status $S production previous_image)" ""
KEY1=$(store_key $S production)
check "the store made its head key" test -n "$KEY1"
check "DEPLOY_* settings stay out of the container" bash -c "! docker exec $(container $S production) env | grep -q '^DEPLOY_'"
check "the env file's own settings reach the container" bash -c "docker exec $(container $S production) env | grep -q '^POW_BITS=4'"
check "the secrets dir is readable" bash -c "docker exec $(container $S production) cat /secrets/token | grep -q secret"
check "the secrets dir is mounted read-only" eq "$(docker inspect -f '{{range .Mounts}}{{if eq .Destination "/secrets"}}{{.RW}}{{end}}{{end}}' "$(container $S production)")" false
check "the port is bound to localhost only" bash -c "docker port $(container $S production) 8080/tcp | grep -q '^127.0.0.1:'"

# --- The same digest again changes nothing.
ID1=$(cid $S production)
AT1=$(status $S production deployed_at)
check "deploying the running digest succeeds" deploy $S production "$STORE_V1"
check "it says there is nothing to do" grep -q "nothing to do" "$T/out"
check "the container is the same one" eq "$(cid $S production)" "$ID1"
check "status is unchanged" eq "$(status $S production deployed_at)" "$AT1"

# --- A new image replaces it; the data volume stays.
check "deploy of a second image succeeds" deploy $S production "$STORE_V2"
check "the second image runs" eq "$(running_image $S production)" "$STORE_V2"
check "the first image is now the previous one" eq "$(status $S production previous_image)" "$STORE_V1"
check "the head key survived the deploy" eq "$(store_key $S production)" "$KEY1"

# --- An image that exits: the previous one runs again.
ID2=$(cid $S production)
! deploy $S production "$STORE_EXITS" && rc=0 || rc=$?
check "a deploy of an image that exits fails" test "$rc" = 0
check "last_result is failed" eq "$(status $S production last_result)" failed
check "the failed image is recorded" eq "$(status $S production last_failed_image)" "$STORE_EXITS"
check "the deployed image is still the second" eq "$(status $S production deployed_image)" "$STORE_V2"
check "the second image runs again" eq "$(running_image $S production)" "$STORE_V2"
check "and answers" healthy "$PORT_BASE" /v1/health
check "with its data" eq "$(store_key $S production)" "$KEY1"
check "(a new container, started from the old image)" test "$(cid $S production)" != "$ID2"

# --- An image that stays up and never answers fails the gate in time.
! COASYS_DEPLOY_GATE_SECONDS=5 deploy $S production "$STORE_SILENT" && rc=0 || rc=$?
check "an image that never answers fails" test "$rc" = 0
check "the gate's timeout is reported" grep -q "no answer from" "$T/out"
check "the second image runs again after the timeout" eq "$(running_image $S production)" "$STORE_V2"
check "and answers after the timeout" healthy "$PORT_BASE" /v1/health

# --- An image that cannot be pulled leaves the container alone.
ID3=$(cid $S production)
! deploy $S production "$MISSING" && rc=0 || rc=$?
check "a deploy of an image that cannot be pulled fails" test "$rc" = 0
check "the container is untouched" eq "$(cid $S production)" "$ID3"
check "last_result is failed after a pull failure" eq "$(status $S production last_result)" failed

# --- Rollback by hand.
check "rollback succeeds" roll $S production "$STORE_V1"
check "the first image runs" eq "$(running_image $S production)" "$STORE_V1"
check "status says rolled_back" eq "$(status $S production last_result)" rolled_back
check "the second image is now the previous one" eq "$(status $S production previous_image)" "$STORE_V2"
check "the head key survived the rollback" eq "$(store_key $S production)" "$KEY1"

# --- Refusals.
! deploy $S production "${STORE_V1%@*}:latest" && rc=0 || rc=$?
check "a tag is refused" test "$rc" = 0
# The allowed repository is the store's own, so only the repository check can refuse it.
! COASYS_DEPLOY_IMAGE_REPO=${STORE_V1%@*} "$DEPLOY" $S production "ghcr.io/other/thing@sha256:$(printf 'a%.0s' $(seq 1 64))" >"$T/out" 2>&1 && rc=0 || rc=$?
check "another repository is refused" test "$rc" = 0
check "by the repository check" grep -q 'not an image of' "$T/out"
check "the refusals changed nothing" eq "$(running_image $S production)" "$STORE_V1"
chmod 644 "$T/config/$S-production.env"
! deploy $S production "$STORE_V2" && rc=0 || rc=$?
check "an env file everyone can read is refused" test "$rc" = 0
chmod 600 "$T/config/$S-production.env"
check "an unknown service is refused" bash -c "! '$DEPLOY' nothing production x"
check "an unknown environment is refused" bash -c "! '$DEPLOY' $S dev x"

# --- A first deploy that fails leaves nothing running, and rollback has nothing to go to.
! deploy $S staging "$STORE_EXITS" && rc=0 || rc=$?
check "a failing first deploy fails" test "$rc" = 0
check "last_result is failed_down" eq "$(status $S staging last_result)" failed_down
check "nothing runs" is_down $S staging
# The same failure, with a container list that fails: the removal is not confirmed.
mkdir -p "$T/shim"
# shellcheck disable=SC2016 # $1 and "$@" belong to the shim
printf '#!/usr/bin/env bash\n[[ $1 == ps ]] && exit 1\nexec %q "$@"\n' "$(command -v docker)" >"$T/shim/docker"
chmod +x "$T/shim/docker"
! PATH=$T/shim:$PATH deploy $S staging "$STORE_EXITS" && rc=0 || rc=$?
check "a failing deploy whose removal Docker cannot confirm fails" test "$rc" = 0
check "last_result is failed_unknown" eq "$(status $S staging last_result)" failed_unknown
! roll $S staging "$STORE_V1" && rc=0 || rc=$?
check "rollback with no previous image fails" test "$rc" = 0
check "staging and production do not share a volume" bash -c "docker volume inspect $P-$S-staging-data $P-$S-production-data >/dev/null"

# --- The staging store is its own: another key.
check "the staging store deploys" deploy $S staging "$STORE_V1"
check "its head key is its own" test "$(store_key $S staging)" != "$KEY1"
env_file $S staging $((PORT_BASE + 1)) 'POW_BITS=4'
! deploy $S staging "$STORE_V2" && rc=0 || rc=$?
check "an identity store without MEMBRANE_AUD is refused" test "$rc" = 0
for blank in '' ' ' $'\t' $' \t '; do
  env_file $S staging $((PORT_BASE + 1)) "POW_BITS=4"$'\n'"MEMBRANE_AUD=$blank"
  ! deploy $S staging "$STORE_V2" >"$T/out" 2>&1 && rc=0 || rc=$?
  check "an identity store whose MEMBRANE_AUD is '$blank' is refused" test "$rc" = 0
  check "and the error names MEMBRANE_AUD" grep -q "MEMBRANE_AUD is missing, empty or blank" "$T/out"
done
env_file $S staging $((PORT_BASE + 1)) 'MEMBRANE_AUD=ids.example'

# --- keygen makes the key before the first start, and the store then uses it.
env_file $S production "$PORT_BASE" "$STORE_ENV"
docker rm -f "$(container $S production)" >/dev/null
docker volume rm "$P-$S-production-data" >/dev/null
keygen() { COASYS_DEPLOY_IMAGE_REPO=${2%@*} "$DEPLOY" keygen "$1" "$2"; }
KG=$(keygen production "$STORE_V1" 2>"$T/out" || true)
check "keygen prints a multikey" bash -c "[[ '$KG' == z6Mk* ]]"
rm -f "$T/state/$S-production/status.json"
check "the store deploys on the generated key" deploy $S production "$STORE_V1"
check "and serves it" eq "$(store_key $S production)" "$KG"
! keygen production "$STORE_V1" >"$T/out" 2>&1 && rc=0 || rc=$?
check "keygen does not overwrite a key" test "$rc" = 0
check "and the key is still the one served" eq "$(store_key $S production)" "$KG"

# --- The link server: the same script, its own table.
L=link-server
env_file $L staging $((PORT_BASE + 2)) 'AUTO_ADMIT=false'
! deploy $L staging "$LINK_V1" && rc=0 || rc=$?
check "a link server without MEMBRANE_STORE_KEYS is refused" test "$rc" = 0
env_file $L staging $((PORT_BASE + 2)) $'AUTO_ADMIT=false\nMEMBRANE_STORE_KEYS= , '
! deploy $L staging "$LINK_V1" && rc=0 || rc=$?
check "a link server whose MEMBRANE_STORE_KEYS names no key is refused" test "$rc" = 0
env_file $L staging $((PORT_BASE + 2)) "$LINK_ENV"
check "the link server deploys" deploy $L staging "$LINK_V1"
check "its /health answers" healthy $((PORT_BASE + 2)) /health
check "it runs its digest" eq "$(running_image $L staging)" "$LINK_V1"
check "the link server's data is in its own volume" bash -c "docker volume inspect $P-$L-staging-data >/dev/null"

# --- A status of a service nobody deployed.
check "status prints status.json" bash -c "'$DEPLOY' status $L staging | jq -e '.deployed_image' >/dev/null"
! "$DEPLOY" status $L production >"$T/out" 2>&1 && rc=0 || rc=$?
check "status of an undeployed service fails" test "$rc" = 0

# --- A deploy whose status write was lost: the image runs, the record names another one.
jq --arg i "$STORE_V2" '.deployed_image = $i' "$T/state/$S-production/status.json" >"$T/st" && mv "$T/st" "$T/state/$S-production/status.json"
check "deploying the running image again succeeds" deploy $S production "$STORE_V1"
check "and records it" eq "$(status $S production deployed_image)" "$STORE_V1"
check "keeping the recorded one to go back to" eq "$(status $S production previous_image)" "$STORE_V2"

# --- The hosting index: the same script, its own table (port 3000, /hosts, /data).
X=hosting-index
if [[ -n ${DEPLOY_TEST_INDEX_IMAGE:-} ]]; then
  INDEX_BASE=$DEPLOY_TEST_INDEX_IMAGE
else
  # A stand-in with the index's contract: it listens on $PORT, answers only /hosts, and writes
  # index.db in /data, as uid 1000.
  INDEX_BASE=$(derive "$LINK_BASE" index-standin 'HEALTHCHECK NONE' 'WORKDIR /' \
    "CMD [\"node\", \"-e\", \"require('fs').writeFileSync('/data/index.db', ''), require('http').createServer((q, s) => { s.statusCode = q.url === '/hosts' ? 200 : 404, s.end() }).listen(process.env.PORT)\"]")
fi
INDEX_V1=$(derive "$INDEX_BASE" hosting-index 'LABEL test.version=1')
# A throwaway secret for the test only.
env_file $X staging $((PORT_BASE + 3)) "JWT_SECRET=$(openssl rand -hex 32)"
check "the hosting index deploys" deploy $X staging "$INDEX_V1"
check "its /hosts answers" healthy $((PORT_BASE + 3)) /hosts
check "it runs its digest" eq "$(running_image $X staging)" "$INDEX_V1"
check "the port is bound to localhost only" bash -c "docker port $(container $X staging) 3000/tcp | grep -q '^127.0.0.1:'"
check "its database is in the data volume" bash -c "docker run --rm -v $P-$X-staging-data:/data --entrypoint ls $INDEX_V1 /data | grep -q '^index.db'"
check "it runs as uid 1000" eq "$(docker exec "$(container $X staging)" id -u)" 1000
check "DEPLOY_* settings stay out of the container" bash -c "out=\$(docker exec $(container $X staging) env) && ! grep -q '^DEPLOY_' <<<\"\$out\""
check "status records it" eq "$(status $X staging last_result)" deployed

# --- The registry is down: a digest already on the host still deploys.
docker stop "$P-registry" >/dev/null
check "a rollback with the registry down succeeds" roll $S production "$STORE_V2"
check "from the image on the host" eq "$(running_image $S production)" "$STORE_V2"

if ((failures > 0)); then
  echo "$failures check(s) failed"
  exit 1
fi
echo "all checks passed"
