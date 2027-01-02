# deploy/services

How the identity store, the link server, the hosting index and the TURN relay (coturn) are deployed. The first two deploy from a GitHub Actions run, by image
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

The hosting index is the third service. Its image comes from the private repository
`coasys/adam-executor-index`, not from this one, so the Services workflow does not build or deploy
it. See "The hosting index" below.

The TURN relay is the fourth. The Relay workflow (`.github/workflows/relay.yml`) deploys it with the
universe's relay login, from the GitHub environment `relay-<env>`, with a key of its own. See "The
TURN relay" below.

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
`authorized_keys` lines end with `ssh-command.sh <env>` and no service list (the form before the
hosting index) must add the list in the same step, as in step 6, or `ssh-command.sh` refuses those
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
key may touch: this key deploys the identity store and the link server, not the hosting index. This creates `.ssh` (700) and `authorized_keys` (600) when they are missing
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
`ssh -i deploy-<env> coasys-deploy@<host> status hosting-index` prints
`ssh-command: refused 'status hosting-index': this key may only touch identity-store,link-server`. The host's SSH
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
`coasys-deploy`, with a token that can only read packages. The hosting index is such an image.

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

## The hosting index

The hosting index ("ADAM executor index") is a Node service. Its source and its image build are in
the private repository `coasys/adam-executor-index`. It runs under the same `deploy.sh`, with the
same forced command. These steps set up a new, empty index. They do not move the data of an index
that runs elsewhere.

| | |
|---|---|
| Image | `ghcr.io/coasys/hosting-index`, private |
| Container port | 3000 (`PORT=3000`, fixed by the script) |
| Health path | `/hosts` (answers 200 with a JSON array) |
| Data | the volume `coasys-hosting-index-<env>-data`, at `/data`: `index.db` and `uploads/` |
| User | uid 1000, the owner of `/data` in the image |
| Host port | `DEPLOY_PORT`: staging 13300, production 13301 when both share a host |

The env file is `~coasys-deploy/.config/coasys-deploy/hosting-index-<env>.env`, mode 600, made like
the files of step 3. Variables (the full list: `.env.example` of the index repository):

| Variable | Needed | What |
|---|---|---|
| `DEPLOY_PORT` | yes | host port, bound to `127.0.0.1` |
| `DEPLOY_BIND` | no | host address to bind, `127.0.0.1` by default |
| `JWT_SECRET` | yes | **secret**; signs the host tokens. At least 32 bytes. The service refuses to start without it |
| `SMTP_HOST`, `SMTP_PORT`, `SMTP_USER`, `SMTP_FROM` | for email | the mail server and sender |
| `MAILGUN_SMTP_LOGIN`, `MAILGUN_SMTP_PASSWORD` | for email | **`MAILGUN_SMTP_PASSWORD` is a secret**; used when `SMTP_USER` or `SMTP_PASS` is not set |
| `SMTP_PASS` | for email | **secret**; the mail server's password |
| `JOINING_SERVICE_URL`, `JOINING_SERVICE_PARTNER_ID` | for joining | the joining service and this partner's id |
| `JOINING_SERVICE_API_KEY` | for joining | **secret**; the partner's API key |
| `DISABLE_SEED_DATA`, `MAX_AGENTS_PER_HOST` | no | the index's own settings |

Generate `JWT_SECRET` on the host with `openssl rand -hex 32`. Do not print it.

The image is private. Log the host in once, as `coasys-deploy`, with a token that can only read
packages: `sudo -u coasys-deploy docker login ghcr.io -u <user>` (paste the token at the prompt).

Deploy by hand, on the host, with the digest of a pushed image
(`docker buildx imagetools inspect ghcr.io/coasys/hosting-index:<commit sha>`):

```bash
sudo -u coasys-deploy ~coasys-deploy/ad4m-scripts/deploy/services/deploy.sh hosting-index <env> ghcr.io/coasys/hosting-index@sha256:<digest>
```

Expect `deploy: deployed: ghcr.io/coasys/hosting-index@sha256:…`. Then
`curl -fsS http://127.0.0.1:<DEPLOY_PORT>/hosts` prints a JSON array. Rollback and status work as for
the other services: `deploy.sh rollback hosting-index <env>` and `deploy.sh status hosting-index <env>`.
Back up the volume as in step 8.

The index repository's own workflow (`.github/workflows/image.yml`) builds the image on each push
to `main` and deploys it through the same forced command: staging at once, production after a
reviewer approves. It has its own key per environment, made as in step 6 but named
`index-<env>`, whose `authorized_keys` line names only `hosting-index`, so the key can touch only
the index:

```bash
echo "restrict,command=\"/home/coasys-deploy/ad4m-scripts/deploy/services/ssh-command.sh <env> hosting-index\" $(cat /tmp/index-<env>.pub)" \
  | sudo -u coasys-deploy tee -a ~coasys-deploy/.ssh/authorized_keys >/dev/null
```

The environments `staging` and `production` of that repository hold it with the same names
(`DEPLOY_SSH_KEY`, `DEPLOY_SSH_TARGET`, `DEPLOY_SSH_KNOWN_HOSTS`) and the variable
`HOSTING_INDEX_URL`. Environments in a private repository need the GitHub Team plan. Until then,
deploy by hand as above.

## The TURN relay

The relay of a universe is the official coturn image, pinned by digest in
[`coturn/image`](coturn/image), with the config of this repository:
[`coturn/turnserver.conf`](coturn/turnserver.conf), filled by
[`coturn/render-config.sh`](coturn/render-config.sh) on the host. It takes the logins of the
universe's relay login (`relay-login/`, coturn's `use-auth-secret`): both hold one shared secret, the
secret `TURN_SECRET` of the GitHub environment `relay-<env>`. The Relay workflow sends it to
`deploy.sh` on the stdin of the SSH deploy, never as an argument; `deploy.sh` writes the config into
the state dir, mode 600, and the secret is in no argument, container setting or log line
(`test/coturn.test.sh` checks this).

| | |
|---|---|
| Image | `docker.io/coturn/coturn@sha256:…` (`coturn/image`), public |
| Ports | `3478/udp` (`turn:`), the TLS port `DEPLOY_TURN_TLS_PORT` (443 by default) to the container's 5349 (`turns:`), the relay range `DEPLOY_TURN_PORTS` one to one (UDP), all on every address; the metrics on `127.0.0.1:DEPLOY_PORT` |
| Health path | `/metrics` (coturn's Prometheus endpoint) |
| Config | `~coasys-deploy/.local/share/coasys-deploy/coturn-<env>/turnserver.conf`, mode 600, from the template of the host's checkout and the secret of the last deploy; `turnserver.conf.good` beside it, the last config that passed a gate |
| Network | the Docker network `coasys-coturn-<env>` (made by `deploy.sh`), a `/24` with the container at `DEPLOY_TURN_RELAY_IP` |
| Data | the volume `coasys-coturn-<env>-data`, at `/var/lib/coturn` (coturn's own files; no state of ours) |
| User | the deploy user (`--user <uid>:<gid>`), so it reads its config and certificate |

The config takes logins only from the shared secret, refuses peers on every private, loopback,
link-local, shared, documentation and reserved range (IPv4 and IPv6), runs no TCP relay, no CLI and
no web admin, and caps 12 allocations per login, one per relay port in all, and 1 MB/s per session.
It allows one peer address: its own. Two clients that both need the relay meet relay to relay, each
sending to the other's relay address on this host's public address; coturn maps that address to the
container's (`external-ip=<public>/<DEPLOY_TURN_RELAY_IP>`) before it checks the peer, and
`allowed-peer-ip=<DEPLOY_TURN_RELAY_IP>` wins over the denied ranges. That traffic stays in the
container; the host's other addresses (its Docker gateway, loopback) stay denied.

A deploy of the running image with a changed config (a new secret, a new template after a
`git pull` of the checkout, a new env file) restarts the relay; the same image and config do
nothing. A failed gate goes back to the last good image with the last config that passed a gate,
also when the image is the same and only the config changed; a config that failed never becomes the
one to go back to. `deploy.sh rollback coturn <env>` changes the image only and keeps the config,
so it needs no secret.
To deploy with the secret by hand, run the Relay workflow (Actions → Relay → Run workflow on the
branch of the universe).

`deploy.sh` runs the template and scripts of the host's checkout, not those of the push. It prints
`deploy: scripts <id>` ([`coturn/scripts-id.sh`](coturn/scripts-id.sh): one SHA-256 over
`ssh-command.sh`, `deploy.sh`, `http-ok.sh` and `coturn/`'s template, renderer and itself), and the
workflow fails the job when it is not the id at its commit: `the relay host's checkout is at <x>,
this push needs <y>: run git pull there`. The deploy has run by then with the host's older scripts,
and the relay login is not deployed; pull the checkout (step 2), then Run workflow.

After `deploy.sh` passes its gate and the scripts match, the workflow checks the relay from outside
([`coturn/check-relay.sh`](coturn/check-relay.sh)): TLS on the `turns:` port of `TURN_URLS`
(`relay-login/wrangler.toml`) with a certificate valid for the relay's name, then a TURN allocation
with a login made from `TURN_SECRET`, as the relay login makes one, and a channel to a denied peer,
which the relay must refuse. Only then does it deploy the relay login.

### One-time setup of the relay's host

The relay needs ports no other service of this README uses, and the public ones on every address:

- **A host where `3478/udp`, the TLS port and the relay range are free.** The TLS port is 443 in
  the URLs of `relay-login/wrangler.toml`, because networks that block all but HTTPS let 443
  through. A host whose 443 serves Caddy cannot use it: give the relay a host (or address) of its
  own, or set `DEPLOY_TURN_TLS_PORT` and the port of the `turns:` URL to another port together. One
  environment per host: two relays cannot share 3478.
- **A public IPv4 address** that clients reach, `DEPLOY_TURN_EXTERNAL_IP`. The container is behind
  Docker's NAT; coturn tells clients this address. The relay serves IPv4 only.
- **The provider's firewall** lets in `3478/udp`, `<TLS port>/tcp` and the relay range (UDP),
  and the SSH port from GitHub-hosted runners. Docker opens published ports in its own iptables
  chain, ahead of `ufw`, so `ufw` does not gate them; a `ufw allow` for them only documents it.
- **A DNS record** `turn-<env>` (staging `turn-staging.coasys.app`, production `turn.coasys.app`;
  the names of `TURN_URLS`): an `A` record to that address, **DNS only** (not proxied: Cloudflare's
  proxy carries no TURN).
- **A certificate** for that name from a public CA, in a directory the deploy user reads:
  `fullchain.pem` and `privkey.pem`. With certbot:

  ```bash
  sudo certbot certonly --standalone -d turn-<env>.coasys.app     # or a DNS-01 plugin when port 80 is taken
  sudo install -d -o coasys-deploy -m 700 ~coasys-deploy/turn-tls
  sudo tee /etc/letsencrypt/renewal-hooks/deploy/coasys-turn-<env>.sh >/dev/null <<'EOF'
  #!/bin/sh
  # Copies the renewed certificate for the relay and restarts it, which then reads it.
  set -e
  d=/etc/letsencrypt/live/turn-<env>.coasys.app
  install -o coasys-deploy -m 600 "$d/fullchain.pem" "$d/privkey.pem" ~coasys-deploy/turn-tls/
  docker restart coasys-coturn-<env> >/dev/null 2>&1 || true
  EOF
  sudo chmod 755 /etc/letsencrypt/renewal-hooks/deploy/coasys-turn-<env>.sh
  sudo /etc/letsencrypt/renewal-hooks/deploy/coasys-turn-<env>.sh
  ```

  Expect `ls ~coasys-deploy/turn-tls` to list both files. A restart drops the calls that run over
  the relay; they reconnect.

Then steps 1 and 2 above (Docker, the deploy user, its checkout), with the checkout on the branch of
the universe (`--branch staging` or `--branch main`, not `dev`), so that its relay scripts are the
ones the Relay workflow deploys from; then the env file
`~coasys-deploy/.config/coasys-deploy/coturn-<env>.env`, mode 600, made like the files of step 3:

```
DEPLOY_PORT=19641
DEPLOY_TURN_EXTERNAL_IP=<the host's public IPv4>
DEPLOY_TURN_TLS_DIR=/home/coasys-deploy/turn-tls
DEPLOY_TURN_TLS_PORT=443
DEPLOY_TURN_PORTS=49152-49407
DEPLOY_TURN_RELAY_IP=172.31.254.2
```

| Variable | Needed | What |
|---|---|---|
| `DEPLOY_PORT` | yes | host port of the metrics (the health gate), bound to `127.0.0.1` |
| `DEPLOY_TURN_EXTERNAL_IP` | yes | the host's public IPv4. A private, loopback, link-local or shared address is refused |
| `DEPLOY_TURN_TLS_DIR` | yes | the absolute path of the certificate dir, mounted read-only at `/tls` |
| `DEPLOY_TURN_TLS_PORT` | no | the public port of `turns:`, 443 by default; must match `TURN_URLS` |
| `DEPLOY_TURN_PORTS` | no | the relay range, `49152-49407` (256 ports, 256 allocations in all) by default; at most 10000 ports in 1024-65535 |
| `DEPLOY_TURN_RELAY_IP` | no | the container's address on its own network, `172.31.254.2` by default; a host of 10/8, 172.16/12 or 192.168/16, `.2` to `.254`, whose `/24` no other network on this host uses (`docker network inspect -f '{{.Name}} {{range .IPAM.Config}}{{.Subnet}}{{end}}' $(docker network ls -q)`). A change takes a deploy with the secret: `deploy.sh` makes the network anew |

The container gets no other line of the file; coturn reads only its config. Docker starts one
`docker-proxy` process per published port while its userland proxy is on (the default), so keep the
range to what the universe needs. The relay's logs (`docker logs coasys-coturn-<env>`, 50 MB at
most) hold the login names, which hold members' DIDs.

The relay's deploy key, made as in step 6 but named `relay-<env>`, whose `authorized_keys` line
names only `coturn`:

```bash
echo "restrict,command=\"/home/coasys-deploy/ad4m-scripts/deploy/services/ssh-command.sh <env> coturn\" $(cat /tmp/relay-<env>.pub)" \
  | sudo -u coasys-deploy tee -a ~coasys-deploy/.ssh/authorized_keys >/dev/null
```

Expect `ssh -i relay-<env> coasys-deploy@<host> status coturn` to print
`deploy: no deploy recorded for coturn <env> yet`.

The GitHub environment `relay-<env>`, made as in step 7 (staging: branch `staging`; production:
branch `main`, required reviewers), holds the relay's key and the relay login's Cloudflare login.
The secret is made once and goes straight into GitHub, never onto a screen:

```bash
openssl rand -hex 32 | gh secret set TURN_SECRET --repo coasys/ad4m --env relay-<env>
gh secret set DEPLOY_SSH_KEY --repo coasys/ad4m --env relay-<env> < relay-<env>
gh secret set CLOUDFLARE_API_TOKEN --repo coasys/ad4m --env relay-<env>      # Workers Scripts: Edit, and the zone's Workers Routes
gh secret set CLOUDFLARE_ACCOUNT_ID --repo coasys/ad4m --env relay-<env>
gh variable set DEPLOY_SSH_TARGET --repo coasys/ad4m --env relay-<env> --body coasys-deploy@<host>
gh variable set DEPLOY_SSH_KNOWN_HOSTS --repo coasys/ad4m --env relay-<env> --body "$(ssh-keyscan -t ed25519 <host> 2>/dev/null)"
shred -u relay-<env>
```

A new `TURN_SECRET` (`openssl rand -hex 32 | gh secret set …` again, then Run workflow) reaches
coturn and the relay login in one run; the logins handed out before it stop working and clients
log in again.

The first deploy: Actions → Relay → Run workflow on the branch of the universe. Expect the job
`coturn` to end with `TURN over TLS: the login is accepted and a denied peer is refused`, and on
the host `deploy.sh status coturn <env>` to show `"last_result": "deployed"`.

To move coturn to a new release: `docker buildx imagetools inspect coturn/coturn:<version>`, put
its `Digest:` line into `coturn/image`, run `test/coturn.test.sh`, and push; the push deploys it.

## Files and tests

| File | What |
|---|---|
| `deploy.sh` | the deploy, `rollback`, `status` and `keygen`; the per-service table is at its top |
| `ssh-command.sh` | the deploy key's forced command: lets only `deploy`, `rollback` and `status` of the four services through, for the environment and of the services (comma-separated) that `authorized_keys` names; stdin passes through |
| `coturn/image` | the pinned coturn image |
| `coturn/turnserver.conf` | the relay's config, with `@…@` values |
| `coturn/render-config.sh` | fills them from the env file and the secret on stdin; refuses a value that could add a config line |
| `coturn/scripts-id.sh` | the id of the relay's scripts in a checkout, which `deploy.sh` prints and the Relay workflow compares with its push |
| `coturn/check-relay.sh` | the workflow's public check of the relay: TLS and a login made from the secret |
| `http-ok.sh` | the health check of `deploy.sh`'s gate and of the workflow's public check: a full 2xx answer, no redirect followed, no cut-off body |
| `test/deploy.test.sh` | the script against real Docker: the two service images of this repository (and the hosting index's, when `DEPLOY_TEST_INDEX_IMAGE` names a built one; else a stand-in with its contract), a local registry, health, no-op, rollback of an image that exits, never answers or cannot be pulled, the first failed deploy |
| `test/ssh-command.test.sh` | the forced command against a stub `deploy.sh`: the allowed commands, the environment, refusals; no Docker |
| `test/http-ok.test.sh` | `http-ok.sh` against a local server: a full 200 passes; a redirect, a 500, a cut-off 200 and a stalled 200 fail; no Docker |
| `test/coturn-config.test.sh` | `render-config.sh`: the filled config, and the refusal of every unsafe secret, address and range; `scripts-id.sh`; no Docker |
| `test/coturn.test.sh` | a coturn deploy against real Docker with the pinned image and a self-signed certificate: refusals, gate, no-op, two clients relay to relay, a new secret, a config that fails the gate on the same image and an image that exits (back to the last good image and config), the scripts id, `check-relay.sh` with the right and a wrong secret, no secret in arguments, settings, output or logs |
| `../../.github/workflows/services.yml` | the workflow of the identity store and the link server |
| `../../.github/workflows/relay.yml` | the workflow of the relay and its relay login |
| `../../.github/actions/deploy-service/` | the SSH deploy step (with an optional secret on stdin) and the public health check of one environment |

```bash
deploy/services/test/ssh-command.test.sh   # seconds
deploy/services/test/http-ok.test.sh       # seconds
deploy/services/test/coturn-config.test.sh # seconds
deploy/services/test/deploy.test.sh        # builds identity-store and link-server images (several minutes cold)
deploy/services/test/coturn.test.sh        # pulls the pinned coturn image; uses 3478/udp, 28580-28599 and 172.31.253.0/24 on this host
```

Expect `all checks passed`; containers and volumes it makes are named `coasys-deploytest-*` and removed
on exit. `DEPLOY_TEST_STORE_IMAGE` and `DEPLOY_TEST_LINK_IMAGE` name images already built.
`DEPLOY_TEST_INDEX_IMAGE` names a built hosting-index image (`docker build` in `coasys/adam-executor-index`);
without it the index cases use a stand-in image with the same port, health path, data folder and user. CI's
`deploy-scripts` job runs shellcheck on these scripts, `ssh-command.test.sh`, `http-ok.test.sh` and
`coturn-config.test.sh`, not the Docker tests.
