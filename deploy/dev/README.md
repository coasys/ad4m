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
sets `AD4M_LINK_SERVER_ALSO_PROD=0`, so it does not also deploy prod.
This does not retarget clients: the stock server-link-language still
defaults to `link.ad4m.dev`. The executor health check does not test
whether a neighbourhood uses link-dev.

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
| `AD4M_LINK_SERVER_ALSO_PROD` | `0` |

`$HOME` is the service user's home. The update unit is `Nice=19`, batch, idle,
the same as `ad4m-staging-update.service`. The timer is 10 minutes.

## Setup

Documented for an operator. This change does not enable or start the units.
Use a separate dev service account and its own checkout. Build scripts
from `origin/dev` run with that account’s permissions before the health gate.
Do not give it access to staging or production data or credentials.
**Never print a secret.**

1. **Config directory:**

   ```bash
   install -d -m 0700 ~/.config/ad4m-dev ~/.config/ad4m-dev/secrets
   ```

   Expected: no output.

2. **Scripts.** Install the shared updater and the dev entry point. `agent.mjs` sits next to it: the gate runs
   `$HERE/agent.mjs`.

   ```bash
   install -D -m 0755 deploy/staging/update.sh ~/.local/share/ad4m-dev/bin/update-common.sh
   install -D -m 0755 -t ~/.local/share/ad4m-dev/bin deploy/dev/update.sh deploy/staging/agent.mjs
   ```

   Expected: no output. Run this again whenever either updater or `agent.mjs`
   changes.

3. **Executor config.** `app_data_path` in the file is
   `/home/marvin/.ad4m-dev`; the `sed` makes it the current user's. The four
   ports are already 12600–12603.

   ```bash
   sed -e "s|/home/marvin|$HOME|" deploy/dev/executor-config.json > ~/.config/ad4m-dev/executor-config.json
   ```

   Expected: no output.

4. **Secrets.** The admin credential and the unlock passphrase are written
   straight into mode-0600 files, the same way as staging, and never
   printed. Use staging's setup steps 7 and 8 with the paths
   `~/.config/ad4m-dev/secrets/admin-credential` and
   `~/.config/ad4m-dev/secrets/unlock-passphrase`. Check:

   ```bash
   stat -c '%a %n' ~/.config/ad4m-dev/secrets/*
   ```

   Expected: `600` for both files.

5. **PATH for the build.** One `PATH=` line, nothing else. `EnvironmentFile=`
   overrides `Environment=`, so this file must not set `AD4M_STAGING_*` or
   `AD4M_LINK_SERVER_*`.

   ```bash
   printf 'PATH=%s\n' "$(dirname "$(command -v node)"):$(dirname "$(command -v pnpm)"):$HOME/.cargo/bin:$HOME/.deno/bin:/usr/local/bin:/usr/bin:/bin" > ~/.config/ad4m-dev/update.env
   ```

   Expected: no output. `cat ~/.config/ad4m-dev/update.env` shows one
   `PATH=` line without an empty entry (`::`).

6. **Lingering**, so `ad4m-dev.service` and `ad4m-dev-update.timer` run
   without a login session and start again after a reboot. As root, with the
   dev service account's name:

   ```bash
   loginctl enable-linger <dev-user>
   ```

   Then, as the dev account:

   ```bash
   loginctl show-user "$USER" -p Linger
   ```

   Expected: `Linger=yes`.

7. **Link-server helper.** Each deploy of a new build syncs link instance `dev`
   with that build, and a failed sync makes the run exit 1. The next run
   retries only that unfinished sync; a run with no new build does not sync.
   The updater has no setting that skips the sync. It calls `$HOME/bin/deploy-link-server.sh
   dev <sha>` (`AD4M_LINK_SERVER_DEPLOY` names another script, but
   `deploy/dev/update.sh` does not set it), and then reads
   `$HOME/link-server/dev/status.json` (`deployed_sha`) and the link
   `$HOME/link-server/dev/current` (`releases/<sha>`) to see that it worked.
   The helper is not in this repository. Install it for the dev account so that
   it deploys the instance `dev` only (`link-dev.coasys.app`,
   `ad4m-link-server-dev.service`), and never the staging or the production
   link server. Check:

   ```bash
   test -x ~/bin/deploy-link-server.sh && install -d ~/link-server/dev && echo ready
   ```

   Expected: `ready`. Without the helper, the updater logs
   `link-server deploy script missing` and exits 1 after each deploy.

8. **Units**, installed and not enabled:

   ```bash
   install -d ~/.config/systemd/user && install -m 0644 -t ~/.config/systemd/user deploy/dev/ad4m-dev.service deploy/dev/ad4m-dev-update.service deploy/dev/ad4m-dev-update.timer && systemctl --user daemon-reload
   ```

   Expected: no output. `systemctl --user is-enabled ad4m-dev.service ad4m-dev-update.timer`
   prints `disabled` (or `not-found` before this step).

Turning the instance on is a later decision. It is not part of landing this
change. When an operator does it:

```bash
systemctl --user enable ad4m-dev.service && systemctl --user enable --now ad4m-dev-update.timer
```

Expected: two `Created symlink …` lines. The first deploy and the agent are
staging's setup steps 12 to 14 with `ad4m-dev` in the unit names and the
paths, and **explicitly set `AD4M_URL=http://127.0.0.1:12600` for every manual
`agent.mjs` command**. Its default port is staging (12400). Do not enable
`ad4m-staging-update.timer` for this, and do not point
`hosting-dev-executor.service` here.
