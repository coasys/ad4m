# deploy/services

How the identity store and the link server are deployed: from a GitHub Actions run, by image
digest, to staging and then production. No SSH key is in GitHub. The jobs that touch a host run
on a self-hosted runner on that host and call [`deploy.sh`](deploy.sh), which reads the host's own
env file.

| | Staging | Production |
|---|---|---|
| Identity store | `https://store.ad4m.dev` | `https://store.coasys.id` |
| Link server | `https://link.ad4m.dev` | repository variable `PRODUCTION_LINK_SERVER_URL` |
| Runner labels | `self-hosted, coasys-deploy, staging` | `self-hosted, coasys-deploy, production` |
| GitHub environment | `staging` (no reviewers) | `production` (required reviewers) |
| Started by | the tag's Publish images run, at once | the same run, once a reviewer approves |

The two networks share no database, head key, secret or host. A staging deploy never touches a
production file: each environment has its own env file, state dir, container and data volume,
named `coasys-<service>-<environment>`.

The staging executor's updater (`deploy/staging/update.sh`, `sync_link_servers`) also deploys the
link server, from source, on every staging executor update. On a host where that updater runs, the
two deploys replace each other's link server. Turn off one of them before the first link-server
deploy through this workflow on that host. The identity store has no other deploy.

## How a deploy runs

```
tag identity-store-v1.2.3 / link-server-v1.2.3
  -> Publish images: tests, pushes ghcr.io/coasys/<service>:<version>, writes the digest into the release
  -> Deploy services (.github/workflows/deploy-services.yml)
       plan        the digest from the tag's release; never a moving tag
       staging     on the staging runner: deploy.sh <service> staging <image>@<digest>
       smoke       from a GitHub-hosted runner: the public health URL
       production  waits for the `production` environment's reviewers, then the same on the production runner
       smoke       the production URL
```

`deploy.sh` pulls the image by digest, replaces the container (same name, the environment's
volume and port), waits for it to run and answer its health URL (`/v1/health` for the store,
`/health` for the link server; `COASYS_DEPLOY_GATE_SECONDS`, 90 by default) and records the result in
`status.json`. When the new image fails, it starts the last good image again. Deploying the digest
that already runs and answers does nothing. It refuses an image that is not `ghcr.io/coasys/<service>@sha256:…`.

A deploy never takes a snapshot of the data: the stores have no migrations, and a rollback goes back
to the previous image on the same volume. Back the volumes up yourself (step 8).

By hand: Actions → Deploy services → Run workflow: the service, a version (its release must hold a
digest) and `staging`, `production` or `staging-then-production`. An older version is a rollback by
workflow. One deploy per service and environment runs at a time; a running one is never cancelled.
GitHub keeps one waiting run per group, so a newer request replaces an older one still waiting.

## First-time setup of a host

Run these on the host (staging: the staging host; production: the production host), as a user that
may run Docker, for the services that host serves. `<env>` is `staging` or `production`. Below,
`deploy/services/deploy.sh` is `~coasys-deploy/ad4m-scripts/deploy/services/deploy.sh` (step 4).

### 1. Docker and tools

```bash
docker --version && curl --version | head -1 && jq --version
```

Expect `Docker version 2x…`, a curl version, `jq-1.x`. `flock` (util-linux) must exist too.

### 2. A user for the runner

```bash
sudo useradd --create-home --shell /bin/bash coasys-deploy && sudo usermod -aG docker coasys-deploy
sudo -u coasys-deploy docker ps
```

Expect an empty container list header: `CONTAINER ID   IMAGE …`. This user owns the env files,
state and runner. Nothing else on the host runs as it.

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
| `FEED_TOKEN` | no | **secret**; the mirror token. Without it the feed answers `401` |

The script fixes `IDENTITY_STORE_LISTEN`, `IDENTITY_STORE_DB` and `IDENTITY_STORE_KEY` (the head key
`/data/store-key` is in the data volume `coasys-identity-store-<env>-data`); a line for them in the env
file does not take effect. The store reads no `TRUSTED_PROXIES`: it does not use the client address.

Link server variables (`link-server/src/index.ts`): `DEPLOY_PORT` (staging 13456, production 13457
when they share a host), `AUTO_ADMIT` (`true` or `false`), `OPERATOR_TOKEN_FILE`, `OPERATOR_ORIGINS`,
`OPERATOR_LABEL`. The script fixes `PORT`, `HOST` and `DATA_DIR`. The operator console's port is not
published by this deploy. A secret file goes into the dir named by `DEPLOY_SECRETS_DIR`, mounted
read-only at `/secrets` for the container's user (uid 1000): `OPERATOR_TOKEN_FILE=/secrets/operator-token`.

### 4. The identity store's head key (once per network)

The key signs every head the store serves; clients pin its public multikey. Make it before the
first start, so the multikey is known before anything is deployed. Take any image digest of a
published release (`gh release view identity-store-v<version>`). The script comes from a checkout
of this repository (`git clone --depth 1 https://github.com/coasys/ad4m ~coasys-deploy/ad4m-scripts`,
as `coasys-deploy`); the runner uses the one its workflow checks out, not this copy.

```bash
sudo -u coasys-deploy ~coasys-deploy/ad4m-scripts/deploy/services/deploy.sh keygen <env> ghcr.io/coasys/identity-store@sha256:<digest>
```

Expect one line, the public multikey: `z6Mk…`. The key itself stays in the data volume
(`docker run --rm -v coasys-identity-store-<env>-data:/data debian:bookworm-slim ls -l /data` shows
`store-key`); never print it. Run it again and it refuses to overwrite the key.

Publish the multikey. **Production**: set the repository variables the seed reads:

```bash
gh variable set PRODUCTION_IDENTITY_STORE_URL --repo coasys/ad4m --body https://store.coasys.id
gh variable set PRODUCTION_IDENTITY_STORE_KEYS --repo coasys/ad4m --body 'z6Mk…'
```

The staging network's key goes into the staging seed or executor config the same way. Later, the
running store prints its key on its `listening` line: `docker logs coasys-identity-store-<env> | grep 'store-key'`.

A store file from before the current schema is not upgraded (`identity-store/AGENTS.md`, "A fresh
database"): the first store on a host starts on an empty volume, and the hand-made store behind
`store.ad4m.dev` does not move into it.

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

Check it after the first deploy (step 7): `curl -fsS https://store.coasys.id/v1/health` prints `{"ok":true}`.

### 6. The runner, with the environment's labels

In the repository: Settings → Actions → Runners → New self-hosted runner (Linux, x64) shows the
download and the registration token. As `coasys-deploy`:

```bash
mkdir -p ~/actions-runner && cd ~/actions-runner
# the download and tar lines the page shows, then:
./config.sh --url https://github.com/coasys/ad4m --token <registration token> \
  --labels coasys-deploy,<env> --name "$(hostname)-<env>" --unattended
sudo ./svc.sh install coasys-deploy && sudo ./svc.sh start
```

Expect `√ Runner successfully added`, `√ Settings Saved.`, then `Active: active (running)`. In
Settings → Actions → Runners the runner shows `Idle` with the labels `self-hosted, Linux, X64,
coasys-deploy, <env>`. One runner per environment host; a host that serves both services needs only
one. Put it in a runner group that only `coasys/ad4m` may use. The runner takes jobs only of this
repository's workflows; the deploy workflow starts from a tag run or a manual run, never from a pull
request.

### 7. GitHub: the environments

```bash
gh api -X PUT repos/coasys/ad4m/environments/staging
gh api -X PUT repos/coasys/ad4m/environments/production \
  -F 'reviewers[][type]=User' -F 'reviewers[][id]=<a reviewer'"'"'s user id>' \
  -F prevent_self_review=false
```

Expect the environment's JSON, with `"protection_rules": [ { "type": "required_reviewers" …` for
production. Add the reviewers of the launch (`gh api users/<login> --jq .id` gives the id); restrict
deployments to `main` and tags in the environment's settings. Repository variables
(Settings → Variables), all optional but the last: `STAGING_IDENTITY_STORE_URL` (default
`https://store.ad4m.dev`), `PRODUCTION_IDENTITY_STORE_URL` (default `https://store.coasys.id`),
`STAGING_LINK_SERVER_URL` (default `https://link.ad4m.dev`), `PRODUCTION_LINK_SERVER_URL` (no default;
the production link-server deploy fails until it is set). No secret is needed: the deploy job pulls the
image with the run's `GITHUB_TOKEN`, so the packages `ghcr.io/coasys/identity-store` and
`ghcr.io/coasys/link-server` must grant this repository read access (Package settings → Manage Actions
access) if they are private.

### 8. The first deploy, and a backup

Actions → Deploy services → Run workflow (`identity-store`, the version of a published tag,
`staging`). Then on the host:

```bash
sudo -u coasys-deploy deploy/services/deploy.sh status identity-store staging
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
sudo -u coasys-deploy deploy/services/deploy.sh rollback identity-store production
```

Expect `deploy: pulling …`, `deploy: starting … as coasys-identity-store-production on 127.0.0.1:18081`,
`deploy: rolled_back: ghcr.io/coasys/identity-store@sha256:…`. A second `rollback` goes forward
again (the image it left is now the previous one). Or run Deploy services for an older version.

When a deploy says `failed_down`, nothing runs: `status` shows `"last_result": "failed_down"` and
`last_failed_image`. Read `docker logs coasys-<service>-<env>`; start a known image with
`deploy.sh <service> <env> <image@digest>` (the digest is in the release of its tag).

## Files and tests

| File | What |
|---|---|
| `deploy.sh` | the deploy, `rollback`, `status` and `keygen`; the per-service table is at its top |
| `with-registry-login.sh` | runs a command with a `ghcr.io` login that is removed when it ends |
| `test/deploy.test.sh` | the script against real Docker: both service images, a local registry, health, no-op, rollback of an image that exits, never answers or cannot be pulled, the first failed deploy |
| `../../.github/workflows/deploy-services.yml` | the workflow |

```bash
deploy/services/test/deploy.test.sh   # builds identity-store and link-server images (several minutes cold)
```

Expect `all checks passed`; containers and volumes it makes are named `hex-deploytest-*` and removed
on exit. `DEPLOY_TEST_STORE_IMAGE` and `DEPLOY_TEST_LINK_IMAGE` name images already built. CI's
`deploy-scripts` job runs shellcheck on these scripts, not this test.
