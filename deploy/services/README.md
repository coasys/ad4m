# deploy/services

How the identity store and the link server are deployed. Both deploy from a GitHub Actions run, by image
digest, on every push to the `staging` branch (staging) and the `main` branch (production). A GitHub-hosted job connects to the host over SSH with
the environment's deploy key. On the host, that key can run only [`ssh-command.sh`](ssh-command.sh),
which allows `deploy`, `rollback` and `status` in that one environment, of only the services the
key's `authorized_keys` line names, and calls the host's own copy of [`deploy.sh`](deploy.sh). It reads the host's own env file.

| | Staging | Production |
|---|---|---|
| Identity store | `https://store-staging.coasys.app` | `https://store.coasys.id` |
| Link server | `https://link-staging.coasys.app` | repository variable `PRODUCTION_LINK_SERVER_URL` |
| GitHub environment | `staging`, branch `staging` only | `production`, branch `main` only, required reviewers |
| Deploy key | secret `DEPLOY_SSH_KEY` of `staging` | secret `DEPLOY_SSH_KEY` of `production` |
| Started by | a push to the `staging` branch, at once | a push to the `main` branch, once a reviewer approves |

Who can deploy: GitHub gives an environment's secrets only to a job that names the environment,
runs on a branch the environment allows (`staging` or `main`) and, for production, has a reviewer's approval. A
pull request from a fork gets no secrets. With the key, the most a job can do is deploy, roll back
or read the status of a `ghcr.io/coasys/<service>` image by digest in that environment. No GitHub
code runs on the host: a change to `deploy.sh` or `ssh-command.sh` reaches a host only when its
operator updates the host's checkout (step 2).

The two universes share no database, head key, secret or host. A staging deploy never touches a
production file: each environment has its own env file, state dir, container and data volume,
named `coasys-<service>-<environment>`.

Only this workflow deploys the staging and production link servers. The staging executor's updater
(`deploy/staging/update.sh`) deploys no link server: its unit leaves `AD4M_LINK_SERVER_INSTANCE`
unset. The dev host's updater (`deploy/dev/update.sh`) sets it to `dev` and deploys only the dev
link server, from source. The identity store has no other deploy.

Moving a link-server endpoint to this deploy does not move its data: the container keeps
`data.sqlite` (room history, admission state) in the new volume
`coasys-link-server-<environment>-data` (`DATA_DIR=/data`), which starts empty. The old server's
`data.sqlite` stays with the old deploy. The staging link server deliberately starts fresh; to
keep the old data instead, stop the old server and copy its `data.sqlite` (with `-wal` and `-shm`
if present) into that volume before the first deploy.

## How a deploy runs

```
push to the branch staging (or main) that touches a service's sources
  -> Services (.github/workflows/services.yml), one run per branch at a time
       plan        the environment of the branch
       <service>   both services: tests, then pushes ghcr.io/coasys/<service>:<commit sha>
       deploy      environment staging (branch staging) or production (branch main; waits for
                   its reviewers): ssh <host> deploy <service> <image>@<digest>, then the
                   public health URL (a service whose build failed is not deployed)
```

Each run deploys both services from its commit, so a host comes back to the branch head at the
next run even after a failed deploy. One run per branch runs at a time, and a newer push replaces
a run that still waits. GitHub does not start runs in push order, so each push deploy first reads
the last 200 commits of the branch. If any commit after its own changes a service source, the
deploy does nothing: that commit's own run deploys both services. If its own commit is not among
those 200, the deploy fails; deploy by hand if it must run. So an older image never
replaces a newer one. A deploy by hand skips this check, so a rollback still works.

`deploy.sh` pulls the image by digest, replaces the container (same name, the environment's
volume and port), waits for it to run and answer its health URL (`/v1/health` for the store,
`/health` for the link server; `COASYS_DEPLOY_GATE_SECONDS`, 90 by default) and records the result in
`status.json`. When the new image fails, it starts the last good image again. Deploying the digest
that already runs and answers does nothing. It refuses an image that is not `ghcr.io/coasys/<service>@sha256:…`.

A deploy never takes a snapshot of the data: the stores have no migrations, and a rollback goes back
to the previous image on the same volume. Back the volumes up yourself (step 8).

By hand: Actions → Services → Run workflow. Choose the branch `staging` or `main`, the service and
an image digest (`sha256:…`). The step summary of every deploy shows its digest; for any pushed
commit, `docker buildx imagetools inspect ghcr.io/coasys/<service>:<commit sha>` shows it too. The run
deploys that digest to the environment of the branch, and the production reviewer sees it in the
run's inputs before approving. An older digest is a rollback by workflow. Another branch is refused. One deploy per service and environment runs at a time; a running one is never cancelled.
GitHub keeps one waiting run per group, so a newer request replaces an older one still waiting.

## First-time setup of a host

Run these on the host (staging: the staging host; production: the production host), as a user that
may run Docker, for the services that host serves. `<env>` is `staging` or `production`. Below,
`deploy/services/deploy.sh` is `~coasys-deploy/ad4m-scripts/deploy/services/deploy.sh` (step 2).

### 1. Docker and tools

```bash
docker --version && curl --version | head -1 && jq --version
```

Expect `Docker version 2x…`, a curl version, `jq-1.x`. `flock` (util-linux) must exist too.

### 2. A deploy user and its copy of the scripts

```bash
sudo useradd --create-home --shell /bin/bash coasys-deploy && sudo usermod -aG docker coasys-deploy
sudo -u coasys-deploy docker ps
sudo -u coasys-deploy git clone --depth 1 --branch dev https://github.com/coasys/ad4m ~coasys-deploy/ad4m-scripts
```

Expect an empty container list header (`CONTAINER ID   IMAGE …`), then the clone. This user owns
the env files, the state and the deploy key's `authorized_keys`; nothing else on the host runs as
it. The deploy runs the scripts of this checkout, never a copy from GitHub Actions. To take a new
version of the scripts, read the change, then
`sudo -u coasys-deploy git -C ~coasys-deploy/ad4m-scripts pull --ff-only`. A host whose
`authorized_keys` lines end with `ssh-command.sh <env>` and no service list (the older form) must add the list in the same step, as in step 6, or `ssh-command.sh` refuses those
keys: `ssh-command.sh <env> identity-store,link-server`.

### 3. The env file of each service on this host

`~coasys-deploy/.config/coasys-deploy/<service>-<env>.env`, mode 600 (the script refuses a file
others can read). `DEPLOY_*` lines are for the script and are not passed on; every other line is the
container's environment.

```bash
sudo -u coasys-deploy install -d -m 700 ~coasys-deploy/.config/coasys-deploy
sudo -u coasys-deploy install -m 600 /dev/null ~coasys-deploy/.config/coasys-deploy/identity-store-<env>.env
sudo -u coasys-deploy tee -a ~coasys-deploy/.config/coasys-deploy/identity-store-<env>.env >/dev/null <<'EOF'
DEPLOY_PORT=18080
POW_BITS=22
CORS_ORIGINS=*
EOF
```

Identity store variables (the rest of the table: `identity-store/AGENTS.md`, "Configuration"):

| Variable | Needed | What |
|---|---|---|
| `DEPLOY_PORT` | yes | host port, bound to `127.0.0.1` (staging 18080, production 18081 when both share a host) |
| `DEPLOY_BIND` | no | host address to bind, `127.0.0.1` by default |
| `POW_BITS`, `CORS_ORIGINS`, `IDENTITY_BURST`, `IDENTITY_REFILL_S`, `HELD_LOG_BYTES`, `LOG_FOLD_BYTES` | no | the store's own settings; the defaults are right for a launch |
| `MEMBRANE_AUD` | yes | the store's own authority as the seed's identity store URL gives it (`host`, or `host:port`): a `did:key` agent record then needs a membrane, so a fresh key cannot write records on its own; the script refuses an env file without it or with an empty or blank value, and the store does not start with a blank one |
| `FEED_TOKEN` | no | **secret**; the mirror token. Without it the feed answers `401` |

The script fixes `IDENTITY_STORE_LISTEN`, `IDENTITY_STORE_DB` and `IDENTITY_STORE_KEY` (the head key
`/data/store-key` is in the data volume `coasys-identity-store-<env>-data`); a line for them in the env
file does not take effect. The store reads no `TRUSTED_PROXIES`: it does not use the client address.

Link server variables (`link-server/src/index.ts`): `DEPLOY_PORT` (staging 13456, production 13457
when they share a host), `MEMBRANE_STORE_KEYS` (required: the store keys of the universe, so that
room creation and auto-admit need a pass; the script refuses an env file without it or with no key in it), `AUTO_ADMIT`
(`true` or `false`), `OPERATOR_TOKEN_FILE`, `OPERATOR_ORIGINS`, `OPERATOR_LABEL`. The script fixes `PORT`, `HOST` and `DATA_DIR`. The operator console's port is not
published by this deploy. A secret file goes into the dir named by `DEPLOY_SECRETS_DIR`, mounted
read-only at `/secrets` for the container's user (uid 1000): `OPERATOR_TOKEN_FILE=/secrets/operator-token`.

### 4. The identity store's head key (once per universe)

The key signs every head the store serves; clients pin its public multikey. Make it before the
first start, so the multikey is known before anything is deployed. Take any image digest of a
pushed image (`docker buildx imagetools inspect ghcr.io/coasys/identity-store:<commit sha>`).

```bash
sudo -u coasys-deploy ~coasys-deploy/ad4m-scripts/deploy/services/deploy.sh keygen <env> ghcr.io/coasys/identity-store@sha256:<digest>
```

Expect one line, the public multikey: `z6Mk…`. The key itself stays in the data volume
(`docker run --rm -v coasys-identity-store-<env>-data:/data debian:bookworm-slim ls -l /data` shows
`store-key`); never print it. Run it again and it refuses to overwrite the key.

Publish the multikey. **Production**: set the repository variables that a production release
writes into the executor's seed (`scripts/universe-seed.cjs production`, from
[#2206](https://github.com/coasys/ad4m/pull/2206); until both are set, a production release fails
at its first step and names them):

```bash
gh variable set PRODUCTION_IDENTITY_STORE_URL --repo coasys/ad4m --body https://store.coasys.id
gh variable set PRODUCTION_IDENTITY_STORE_KEYS --repo coasys/ad4m --body 'z6Mk…'
```

The staging universe's key is the one in the committed seed (`seeds/staging.json`,
`identityStore.keys`): a new staging key is a change to `universes.json`'s staging
`identityStore` entry, then `node scripts/build-universe-seeds.mjs staging` regenerates the
seed with it.
Later, the running store prints its key on its `listening` line: `docker logs coasys-identity-store-<env> | grep 'store-key'`.

Clients get the store's public head key from the executor's seed, `identityStore.keys`
(`seeds/<universe>.json`), so the seed must name the store's key before clients use it.

**Moving a store that already runs** (for example a store outside these containers): do not run
`keygen`. The new container keeps the old key, so the seed and every signed head stay valid.
A store file is not upgraded in place (`identity-store/AGENTS.md`, "No migrations; export and
import instead"): export it with the new image and import it into the empty volume. `<old-dir>` is
the folder of the old store's `identity-store.sqlite` and `store-key`. Do this before the first
deploy of that environment: `serve` makes a new key and an empty database when the volume has
none, and a deploy does not wait for an import. Stop the old store first, so no write comes after
the export.

```bash
IMAGE=ghcr.io/coasys/identity-store@sha256:<digest>
VOLUME=coasys-identity-store-<env>-data
# The export holds every sealed private record: it goes into a new folder only you can read.
unset EXPORT; DIR=$(mktemp -d) && EXPORT=$DIR/store.ndjson   # the commands below stop when EXPORT is unset
# The old key, owned by the container's user.
docker run --rm --user 0 --entrypoint install -v <old-dir>:/old:ro -v "$VOLUME:/data" "$IMAGE" \
  -o identity-store -g identity-store -m 600 /old/store-key /data/store-key
# Export opens the file read-only, but SQLite writes the `-shm` file of a WAL database beside it:
# run it as the old folder's owner, so the old store can still open its files after a rollback.
docker run --rm --user "$(stat -c %u:%g <old-dir>)" -v <old-dir>:/old "$IMAGE" export --db /old/identity-store.sqlite > "${EXPORT:?}" &&
  docker run --rm -i -v "$VOLUME:/data" "$IMAGE" import < "${EXPORT:?}"
```

Expect `exported <n> identities and <m> did:key agent records` from the export and `imported <n>
identities and <m> did:key agent records, 0 lines failed` from the import, with the same `<n>` and
`<m>`. If they differ, nothing serves the new volume yet: remove it (`docker volume rm "$VOLUME"`)
and run the block again. Keep the old folder
until the new store serves the same heads (`GET /v1/heads/<scid>` gives the same bytes), then
delete `$DIR` (also after a failed run).

The nonces and the feed do not move. A signed request expires within 300 seconds by the clock of
the store that checks it (`MAX_AHEAD_S`, `PRE_AUTH_MAX_AHEAD_S`). The commands above run the old
and the new store on one host, so both stores read one clock. Route traffic to the new store no
sooner than 300 seconds after the old store stopped: no request the old store took can then be used
again. The replay rebuilds the feed with new cursors, so a mirror (`FEED_TOKEN`) reads it again from
the start, not from its old `after`.

### 5. The route to the host port

Cloudflare Tunnel (the plan for Marvin), one ingress rule per service, with the port of step 3:

```bash
cloudflared tunnel route dns <tunnel> store.coasys.id
```

```yaml
# /etc/cloudflared/config.yml
ingress:
  - hostname: store.coasys.id
    service: http://127.0.0.1:18081
  - service: http_status:404
```

Or Caddy (the hand-made setup of the old host):

```
store.ad4m.dev {
    reverse_proxy 127.0.0.1:18080
}
```

Check it after the first deploy (step 8): `curl -fsS https://store.coasys.id/v1/health` prints `{"ok":true}`.

### 6. The environment's deploy key

Make one key per environment, on an operator's machine, not on the host:

```bash
ssh-keygen -t ed25519 -N '' -C deploy-<env> -f deploy-<env>
```

Copy only the public half to the host; the private half never goes there:

```bash
scp deploy-<env>.pub <you>@<host>:/tmp/deploy-<env>.pub
```

On the host, add it with a forced command, so the key can run nothing else (no shell, no port
forwarding, no agent). The command names the environment and, comma-separated, the services the
key may touch: this key deploys the identity store and the link server. This creates `.ssh` (700) and `authorized_keys` (600) when they are missing
and appends to an existing file:

```bash
sudo -u coasys-deploy install -d -m 700 ~coasys-deploy/.ssh
sudo -u coasys-deploy touch ~coasys-deploy/.ssh/authorized_keys
sudo -u coasys-deploy chmod 600 ~coasys-deploy/.ssh/authorized_keys
echo "restrict,command=\"/home/coasys-deploy/ad4m-scripts/deploy/services/ssh-command.sh <env> identity-store,link-server\" $(cat /tmp/deploy-<env>.pub)" \
  | sudo -u coasys-deploy tee -a ~coasys-deploy/.ssh/authorized_keys >/dev/null
rm /tmp/deploy-<env>.pub
```

Back on the operator's machine:

```bash
ssh -i deploy-<env> coasys-deploy@<host> status identity-store
```

Expect `deploy: no deploy recorded for identity-store <env> yet` before the first deploy. Then
`ssh -i deploy-<env> coasys-deploy@<host> id` prints `ssh-command: refused 'id': …`, and
`ssh -i deploy-<env> coasys-deploy@<host> status other-service` prints
`ssh-command: refused 'status other-service': this key may only touch identity-store,link-server`. The host's SSH
port must accept connections from GitHub-hosted runners. A host that serves both environments has
two lines, one per key, each with its own `<env>`.

### 7. GitHub: the environments

```bash
custom_branches=(-F 'deployment_branch_policy[protected_branches]=false' -F 'deployment_branch_policy[custom_branch_policies]=true')
gh api -X PUT repos/coasys/ad4m/environments/staging "${custom_branches[@]}"
gh api -X PUT repos/coasys/ad4m/environments/production "${custom_branches[@]}" \
  -F 'reviewers[][type]=User' -F 'reviewers[][id]=<a reviewer'"'"'s user id>' -F prevent_self_review=false
gh api -X POST repos/coasys/ad4m/environments/staging/deployment-branch-policies -f name=staging -f type=branch
gh api -X POST repos/coasys/ad4m/environments/production/deployment-branch-policies -f name=main -f type=branch
```

Expect each environment's JSON; production's has `"type": "required_reviewers"`, and
`gh api repos/coasys/ad4m/environments/<env>/deployment-branch-policies --jq '.branch_policies[].name'`
prints `staging` for staging and `main` for production. A push run executes on the branch it
was pushed to, and a manual run starts on the branch you choose, so staging allows only the branch
`staging` and production only the branch `main`. Add the reviewers of the launch (`gh api users/<login> --jq .id`
gives the id).

Then the environment's own secret and variables, from the files of step 6:

```bash
gh secret set DEPLOY_SSH_KEY --repo coasys/ad4m --env <env> < deploy-<env>
gh variable set DEPLOY_SSH_TARGET --repo coasys/ad4m --env <env> --body coasys-deploy@<host>
gh variable set DEPLOY_SSH_KNOWN_HOSTS --repo coasys/ad4m --env <env> --body "$(ssh-keyscan -t ed25519 <host> 2>/dev/null)"
shred -u deploy-<env>
```

Check the `DEPLOY_SSH_KNOWN_HOSTS` line against the host's own `/etc/ssh/ssh_host_ed25519_key.pub`
before you set it. Repository variables (Settings → Variables), all optional but the last:
`STAGING_IDENTITY_STORE_URL` (default `https://store-staging.coasys.app`), `PRODUCTION_IDENTITY_STORE_URL`
(default `https://store.coasys.id`), `STAGING_LINK_SERVER_URL` (default `https://link-staging.coasys.app`),
`PRODUCTION_LINK_SERVER_URL` (no default; the production link-server deploy fails until it is set).

The host pulls the images with no login, so the packages `ghcr.io/coasys/identity-store` and
`ghcr.io/coasys/link-server` must be public (Package settings → Change visibility); they hold only
open-source code. A host that must pull private images needs its own `docker login ghcr.io` as
`coasys-deploy`, with a token that can only read packages.

### 8. The first deploy, and a backup

Push to the branch `staging`, or Actions → Services → Run workflow on the branch `staging` with
`identity-store` and the digest of a pushed image. Then on the host:

```bash
sudo -u coasys-deploy ~coasys-deploy/ad4m-scripts/deploy/services/deploy.sh status identity-store staging
```

Expect JSON with `"last_result": "deployed"`, `"deployed_image": "ghcr.io/coasys/identity-store@sha256:…"`.
`docker ps --filter name=coasys-identity-store-staging` shows `Up … (healthy)` or `Up …` on
`127.0.0.1:18080->8080/tcp`, and `curl -fsS http://127.0.0.1:18080/v1/health` prints `{"ok":true}`.

The data volume holds the whole state. Copy it to a place only the operator reads:

```bash
docker run --rm -v coasys-identity-store-<env>-data:/data:ro -v "$PWD":/backup debian:bookworm-slim \
  tar czf /backup/identity-store-<env>.tgz -C /data .
tar tzf identity-store-<env>.tgz
```

Expect `./identity-store.sqlite` and `./store-key` in the listing (plus SQLite's `-wal`/`-shm` files
while the store runs; a copy taken while it runs can miss the newest writes, so stop the container
for a copy you rely on). The archive holds the head key: keep it as secret as the key. A lost key
is a new network identity for every client.

## Rolling back by hand

The deploy rolls back by itself when the new image fails its gate. To go back after a deploy that
passed its gate:

```bash
sudo -u coasys-deploy ~coasys-deploy/ad4m-scripts/deploy/services/deploy.sh rollback identity-store production
```

Expect `deploy: pulling …`, `deploy: starting … as coasys-identity-store-production on 127.0.0.1:18081`,
`deploy: rolled_back: ghcr.io/coasys/identity-store@sha256:…`. A second `rollback` goes forward
again (the image it left is now the previous one). Or run Services (Run workflow) on the branch of the environment with the digest of an older image.

When a deploy says `failed_down`, nothing runs: `status` shows `"last_result": "failed_down"` and
`last_failed_image`. The script removes the failed container first, so read its last 20 log lines in
the deploy's own output (the `deploy` job log of the Services run); start a known image with
`deploy.sh <service> <env> <image@digest>` (the digest is in the step summary of the run that pushed it). `failed_unknown`
means Docker could not confirm that the failed container was removed: check `docker ps -a` first.

A rollback, or a deploy of a digest already on the host, works while ghcr.io is down: the script
starts the local copy of that exact digest when the pull fails.

## Files and tests

| File | What |
|---|---|
| `deploy.sh` | the deploy, `rollback`, `status` and `keygen`; the per-service table is at its top |
| `ssh-command.sh` | the deploy key's forced command: lets only `deploy`, `rollback` and `status` of the two services through, for the environment and of the services (comma-separated) that `authorized_keys` names |
| `http-ok.sh` | the health check of `deploy.sh`'s gate and of the workflow's public check: a full 2xx answer, no redirect followed, no cut-off body |
| `test/deploy.test.sh` | the script against real Docker: the two service images of this repository, a local registry, health, no-op, rollback of an image that exits, never answers or cannot be pulled, the first failed deploy |
| `test/ssh-command.test.sh` | the forced command against a stub `deploy.sh`: the allowed commands, the environment, refusals; no Docker |
| `test/http-ok.test.sh` | `http-ok.sh` against a local server: a full 200 passes; a redirect, a 500, a cut-off 200 and a stalled 200 fail; no Docker |
| `../../.github/workflows/services.yml` | the workflow |
| `../../.github/actions/deploy-service/` | the SSH deploy step and the public health check of one environment |

```bash
deploy/services/test/ssh-command.test.sh   # seconds
deploy/services/test/http-ok.test.sh       # seconds
deploy/services/test/deploy.test.sh        # builds identity-store and link-server images (several minutes cold)
```

Expect `all checks passed`; containers and volumes it makes are named `coasys-deploytest-*` and removed
on exit. `DEPLOY_TEST_STORE_IMAGE` and `DEPLOY_TEST_LINK_IMAGE` name images already built.
CI's
`deploy-scripts` job runs shellcheck on these scripts, `ssh-command.test.sh` and `http-ok.test.sh`, not the Docker test.
