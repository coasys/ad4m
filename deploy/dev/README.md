# deploy/dev

The on-machine deployer for the `dev` branch. It is the staging updater
([`deploy/staging/update.sh`](../staging/update.sh)) with a small
[dev entry point](update.sh). The timer and manual commands use this entry
point. Never run `update-common.sh` directly: its defaults target staging.

A push to `dev` is a fetch and a build on this machine. It is not an SSH
session from `ubuntu-latest`.

Staging and production container deployers stay in
[`deploy/services`](../services/README.md) and run on other hosts. A push to
`dev` does not SSH-deploy them.

The identity store is not this updater. On this box it stays
`store-dev.service` (`127.0.0.1:13220`). Do not switch it onto the container
path.

Link instance `dev` is the one `deploy-link-server.sh` already deploys
(`link-dev.coasys.app`, unit `ad4m-link-server-dev.service`). This updater
sets `AD4M_LINK_SERVER_INSTANCE=dev`, so it deploys that instance and no other.
No workflow deploys dev services yet.

Routing to a link server is per universe, not per updater. The server-link-language
source holds the placeholder `@ad4m-universe:linkServer@`
([`server-link-language/index.ts`](../../bootstrap-languages/server-link-language/index.ts)).
The build replaces it with the `linkServer` of the universe it builds for
([`universe-build.ts`](../../bootstrap-languages/universe-build.ts)). The
`development` universe uses `https://link-dev.coasys.app`
([`universes.json`](../../universes.json)). Staging uses `https://link-staging.coasys.app`
and production uses `https://link.coasys.app`. The executor health check does not
prove which endpoint a neighbourhood uses, or that two agents pair end to end.

`hosting-dev-executor.service` is a different unit (the Unyt test
progenitor). Do not retarget it, and do not retarget
`ad4m-staging-update.timer`.

There is no public executor URL. The config sets no `public_origins` (a
loopback-only executor accepts its own loopback origins). nginx is not
added. The SFU binds an ephemeral UDP port on loopback only. This
change does not enable or start the units.

Status values, the health gate and rollback are the staging updater's:
[`deploy/staging/README.md`](../staging/README.md). For manual recovery use the
[dev procedure](https://github.com/coasys/ops/blob/2fd0d9b9ddde014c1b521de156e5a14f01e42170/deploy/dev-executor.md).
Do not run the staging commands unchanged.

## At a glance

| What | Where |
|---|---|
| Listeners, all on 127.0.0.1 | RPC 12600, Holochain admin 12601, Holochain app 12602, MCP 12603 |
| Not these ports | 12400–12403 (live staging), 12500/12502 (live `hosting-dev-executor.service`) |
| Units | `ad4m-dev.service`, `ad4m-dev-update.service`, `ad4m-dev-update.timer` |
| Config | `~/.config/ad4m-dev/executor-config.json` |
| Secrets | `~/.config/ad4m-dev/secrets/admin-credential`, `…/unlock-passphrase` |
| Builds | `~/.local/share/ad4m-dev/releases/<sha>/` |
| Data | `~/.ad4m-dev` |
| Source | `~/ad4m-dev-src`, a detached worktree of `~/nico/ad4m` |
| Public status file | `/var/www/ad4m-dev/status.json` when that directory exists; this change does not create it |

`deploy/dev/update.sh` sets these values before it starts the shared updater:

| Variable | Value |
|---|---|
| `AD4M_STAGING_BRANCH` | `dev` |
| `AD4M_STAGING_SRC` | `$HOME/ad4m-dev-src` |
| `AD4M_STAGING_STATE` | `$HOME/.local/share/ad4m-dev` |
| `AD4M_STAGING_CONFIG` | `$HOME/.config/ad4m-dev` |
| `AD4M_STAGING_DATA` | `$HOME/.ad4m-dev` |
| `AD4M_STAGING_PUBLIC_STATUS` | `/var/www/ad4m-dev/status.json` |
| `AD4M_STAGING_UNIT` | `ad4m-dev.service` |
| `AD4M_STAGING_URL` | `http://127.0.0.1:12600` |
| `AD4M_STAGING_UNIVERSE` | `development` |
| `AD4M_LINK_SERVER_INSTANCE` | `dev` |

`$HOME` is the service user's home. The update unit is `Nice=19`, batch, idle,
the same as `ad4m-staging-update.service`. The timer is 10 minutes.

## Setup and activation

The host setup and the activation steps are not part of this change. They live in
the ops repository: [Dev executor setup](https://github.com/coasys/ops/blob/main/deploy/dev-executor-setup.md).
This change does not enable or start the units. Activation is a later operator
decision. Before it, a human checks two things: the dev service account has no
access to staging or production data or credentials, and the build scripts of
`origin/dev` run with that account's permissions before the health gate.
