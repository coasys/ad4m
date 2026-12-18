# deploy/dev

The on-machine deployer for the `dev` branch. It is the staging updater
([`deploy/staging/update.sh`](../staging/update.sh)) with the environment
below. It is not a second copy of the script. The installed copy is
`~/.local/share/ad4m-dev/bin/update.sh`, the same pattern as staging: setup
copies `deploy/staging/update.sh` there, and `ad4m-dev-update.service` runs
that path.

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

`hosting-dev-executor.service` is a different unit (the Unyt test
progenitor). Do not retarget it, and do not retarget
`ad4m-staging-update.timer`.

There is no public executor URL. The config sets no `public_origins` (a
loopback-only executor accepts its own loopback origins). nginx is not
added. The config sets no `sfu_udp_port`, and nothing forwards one. This
change does not enable or start the units.

Status values, the health gate and rollback are the staging updater's:
[`deploy/staging/README.md`](../staging/README.md). The dev paths and the
unit names below are the only difference.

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

`ad4m-dev-update.service` sets every staging default, so an unset variable
cannot deploy staging:

| Variable | Value |
|---|---|
| `AD4M_STAGING_BRANCH` | `dev` |
| `AD4M_STAGING_SRC` | `%h/ad4m-dev-src` |
| `AD4M_STAGING_STATE` | `%h/.local/share/ad4m-dev` |
| `AD4M_STAGING_CONFIG` | `%h/.config/ad4m-dev` |
| `AD4M_STAGING_DATA` | `%h/.ad4m-dev` |
| `AD4M_STAGING_PUBLIC_STATUS` | `/var/www/ad4m-dev/status.json` |
| `AD4M_STAGING_UNIT` | `ad4m-dev.service` |
| `AD4M_STAGING_URL` | `http://127.0.0.1:12600` |
| `AD4M_STAGING_NETWORK` | `development` |
| `AD4M_LINK_SERVER_INSTANCE` | `dev` |
| `AD4M_LINK_SERVER_ALSO_PROD` | `0` |

`%h` is the service user's home. The update unit is `Nice=19`, batch, idle,
the same as `ad4m-staging-update.service`. The timer is 10 minutes.

## Setup

Documented for an operator. This change does not enable or start the units.
Run the steps as the service user, from a checkout of this repository.
**Never print a secret.**

1. **Config directory:**

   ```bash
   install -d -m 0700 ~/.config/ad4m-dev ~/.config/ad4m-dev/secrets
   ```

   Expected: no output.

2. **Scripts.** The source is the staging updater, not a file under
   `deploy/dev/`. `agent.mjs` sits next to it: the gate runs
   `$HERE/agent.mjs`.

   ```bash
   install -D -m 0755 -t ~/.local/share/ad4m-dev/bin deploy/staging/update.sh deploy/staging/agent.mjs
   ```

   Expected: no output. Run this again whenever `update.sh` or `agent.mjs`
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

6. **Units**, installed and not enabled:

   ```bash
   install -m 0644 -t ~/.config/systemd/user deploy/dev/ad4m-dev.service deploy/dev/ad4m-dev-update.service deploy/dev/ad4m-dev-update.timer && systemctl --user daemon-reload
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
paths, and `http://127.0.0.1:12600`. Do not enable
`ad4m-staging-update.timer` for this, and do not point
`hosting-dev-executor.service` here.
