# deploy/staging

The staging executor behind `https://staging.ad4m.dev`: a headless
`ad4m-executor` that tracks the `staging` branch and redeploys itself when it
moves. It runs as `systemd --user` units of the `marvin` user on the marvin
box, next to the production node, and does not replace it. The general
guide for running a headless executor (unit, secrets, health check, update,
rollback) is [`docs-src/headless-executor.md`](../../docs-src/headless-executor.md);
this file is what is specific to staging: its hosts, paths, the update
script, its status values and the ways to recover from a failed deploy.

Every step is one command with the output to expect. Run them as `marvin`,
from a checkout of this repository. **Never print a secret.** Secrets are
generated straight into their files; the executor and `agent.mjs` read them
from there.

## At a glance

| What | Where |
|---|---|
| Public URL | `https://staging.ad4m.dev` (nginx, `*.ad4m.dev` certificate) → `127.0.0.1:12400` |
| Deployed commit | `https://staging.ad4m.dev/status.json` |
| Ports, all on 127.0.0.1 | RPC 12400, Holochain admin 12401, Holochain app 12402, MCP 12403 (not proxied) |
| SFU media | UDP 40000 on the LAN address, forwarded by the router (see "SFU") |
| Units | `ad4m-staging.service`, `ad4m-staging-update.service`, `ad4m-staging-update.timer` |
| Config | `~/.config/ad4m-staging/executor-config.json` |
| Secrets | `~/.config/ad4m-staging/secrets/admin-credential`, `…/storage-secret` (made by `update.sh`; keep a copy off the box), `…/unlock-passphrase` (only until an agent made before the keyring has started once with the storage secret) |
| Builds | `~/.local/share/ad4m-staging/releases/<sha>/`, links `current` and `previous` |
| Data | `~/.ad4m-staging`; snapshots in `~/.local/share/ad4m-staging/snapshots/` |
| Source | `~/ad4m-staging-src`, a detached worktree of `~/nico/ad4m` (never of a CI workdir), own `target/` |
| Email | none: SMTP is off, accounts sign up with a password (guide, "Accounts in multi-user mode without SMTP") |

| File | Installed to | What it does |
|---|---|---|
| `ad4m-staging.service` | `~/.config/systemd/user/` | Runs `current/ad4m-executor run --config …`; admin credential through `LoadCredential=`, storage secret by path (`AD4M_STORAGE_SECRET_FILE`, allowed on the data disk); `LimitNOFILE=65536` |
| `capture-passphrase.conf` | `~/.config/systemd/user/ad4m-staging.service.d/`, for one start only | Hands an agent made before the keyring its passphrase once (see "Upgrading to the encrypted data folder") |
| `ad4m-staging-update.service` | `~/.config/systemd/user/` | Runs `update.sh` once, at the lowest CPU and IO priority |
| `ad4m-staging-update.timer` | `~/.config/systemd/user/` | Starts the update 10 minutes after the last one finished |
| `update.sh` | `~/.local/share/ad4m-staging/bin/` | Fetch, build, snapshot, swap, gate, roll back; writes `status.json`. `update.sh rollback` goes back one build by hand |
| `agent.mjs` | `~/.local/share/ad4m-staging/bin/` | `status` / `generate` over the WebSocket RPC, secrets read from files |
| `executor-config.json` | `~/.config/ad4m-staging/` | Ports 12400/12401/12402, MCP 12403, all on 127.0.0.1; multi-user on; no SMTP; no dapp server; SFU on `MARVIN_LAN_IP`, UDP 40000 |
| `nginx.conf.example` | `/etc/nginx/sites-available/staging-ad4m-dev` (root) | TLS vhost proxying to 127.0.0.1:12400, `/status.json` from `/var/www/ad4m-staging` |
| `test/update.test.sh` | — | Runs `update.sh` against a throwaway remote with stubbed build and systemd |

`update.sh` and `agent.mjs` are installed copies: after changing them here,
install them again (setup step 5). The timer runs the installed copies, not
the files in the repository.

Checks run in CI (`deploy-scripts` job):

```bash
shellcheck -x deploy/staging/update.sh deploy/staging/test/update.test.sh
deploy/staging/test/update.test.sh
```

## How the update works

Every 10 minutes `update.sh` fetches the head of the `staging` branch (by
its full ref name; a tag called `origin/staging` does not count). When it has
moved, the script builds it, makes the storage secret if there is none yet
(see "The storage secret and the encrypted data folder"), stops the
executor, snapshots the data directory, points `current` at the new build, runs `ad4m-executor init`,
starts the executor and waits up to 180 s for `/health` and an unlocked
agent. A node that never had an agent passes on `/health` alone; once an
agent has been unlocked, a build that finds none fails. If the new build
does not get there, the script stops it, restores the snapshot, points
`current` back at the build that ran before and starts that again. If a step
between the stop and the start fails (a full disk during the snapshot, say),
the build that ran before is started again. A commit that failed to build or
failed that check is not tried again until `staging` moves on.

The build is the CircleCI build job: `cargo build --release` in `cli`, no
features. The executor runs no models in-process. Its AI goes to model servers
that run as their own services on the host (Ollama for chat and embeddings, an
OpenAI-shaped transcription server such as speaches); the `ai_endpoints`,
`ai_models` and `ai_defaults` keys of `executor-config.json` point at them.

Anyone who can merge to `staging` can run code on this box as `marvin`.
`staging` is protected (one approving review) for that reason. As of this
writing the protection still allows force pushes and does not apply to
admins; both are Nico's to change.

## First-time setup

The DNS record and the nginx vhost need Cloudflare and root, and were set up
once; steps 1 and 2 record what was done. Everything after runs as the
service user without root.

1. **DNS.** `staging.ad4m.dev` is a Cloudflare A record, DNS only (not
   proxied), to the box. Check:

   ```bash
   dig +short staging.ad4m.dev
   ```

   Expected: the box's public IP address.

2. **nginx (root).** The vhost in `nginx.conf.example` is installed as
   `/etc/nginx/sites-available/staging-ad4m-dev` and linked from
   `sites-enabled/`; `/var/www/ad4m-staging/` exists and belongs to the
   service user, who writes `status.json` there. The vhost proxies `/` with
   WebSocket upgrade to `127.0.0.1:12400`, sets `X-Forwarded-*` (once
   coasys/ad4m#1179 lands, they make the executor see every proxied request
   as a network caller; until then it ignores them, which does not matter
   here because the admin credential is set), returns 404 for `/internal/`,
   sends `X-Robots-Tag: noindex`, and does not expose MCP. It sets
   `client_max_body_size 50m`, so the executor enforces its own body limits
   (guide, "Behind a reverse proxy"). Check:

   ```bash
   curl -fsS https://staging.ad4m.dev/status.json
   ```

   Expected: a JSON object. Before `update.sh` first ran, it is whatever was
   put there by hand; afterwards it has `deployed_sha` (`null` until the
   first deploy) and `last_result`.

3. **Lingering**, so the user's units run without a login session:

   ```bash
   loginctl show-user "$USER" -p Linger
   ```

   Expected: `Linger=yes` (otherwise, as root: `loginctl enable-linger marvin`).

4. **Config and secrets directories:**

   ```bash
   install -d -m 0700 ~/.config/ad4m-staging ~/.config/ad4m-staging/secrets
   ```

   Expected: no output.

5. **Scripts:**

   ```bash
   install -D -m 0755 -t ~/.local/share/ad4m-staging/bin deploy/staging/update.sh deploy/staging/agent.mjs
   ```

   Expected: no output. Run this again whenever `update.sh` or `agent.mjs`
   changes.

6. **Executor config.** The file sets the data directory, the ports,
   multi-user on, no SMTP, no TLS, no dapp server and the SFU (see "SFU").
   Its `app_data_path` is `/home/marvin/.ad4m-staging` and its
   `sfu_bind_addr` the placeholder `MARVIN_LAN_IP`; the `sed` makes them the
   current user's and the box's LAN address:

   ```bash
   sed -e "s|/home/marvin|$HOME|" -e "s|MARVIN_LAN_IP|<LAN IP>|" deploy/staging/executor-config.json > ~/.config/ad4m-staging/executor-config.json
   ```

   Expected: no output.

7. **The admin credential**, generated into its file (mode 0600, never
   printed):

   ```bash
   python3 -c 'import os,secrets,sys; fd=os.open(sys.argv[1], os.O_WRONLY|os.O_CREAT|os.O_EXCL, 0o600); os.write(fd, secrets.token_urlsafe(32).encode()); os.close(fd)' ~/.config/ad4m-staging/secrets/admin-credential
   ```

   Expected: no output. `FileExistsError` means there already is one; keep it.

8. **The storage secret** is not made by hand: the first deploy (step 12)
   makes it with the new build's `ad4m-executor storage new-secret`,
   straight into `secrets/storage-secret` (mode 0600, never printed), and
   no later deploy replaces it. Nothing to do now; step 12 says what to do
   with it. There is no unlock passphrase: a new agent's passphrase comes
   from the keyring. Check the file so far:

   ```bash
   stat -c '%a %n' ~/.config/ad4m-staging/secrets/*
   ```

   Expected: `600 …/admin-credential`.

9. **PATH for the build.** The update service does not read a login shell,
   so it gets the directories of `node`, `pnpm`, `cargo` and `deno` from a
   file:

   ```bash
   printf 'PATH=%s\n' "$(dirname "$(command -v node)"):$(dirname "$(command -v pnpm)"):$HOME/.cargo/bin:$HOME/.deno/bin:/usr/local/bin:/usr/bin:/bin" > ~/.config/ad4m-staging/update.env
   ```

   Expected: no output. `cat ~/.config/ad4m-staging/update.env` shows one
   `PATH=` line without an empty entry (`::`); an empty entry means `node`
   or `pnpm` was not found.

10. **Units:**

    ```bash
    install -m 0644 -t ~/.config/systemd/user deploy/staging/ad4m-staging.service deploy/staging/ad4m-staging-update.service deploy/staging/ad4m-staging-update.timer && systemctl --user daemon-reload
    ```

    Expected: no output.

11. **Enable** the executor (starts at boot once a build is deployed) and
    the timer:

    ```bash
    systemctl --user enable ad4m-staging.service && systemctl --user enable --now ad4m-staging-update.timer
    ```

    Expected: two `Created symlink …` lines.

12. **First deploy.** The timer starts it 10 minutes after boot or after the
    last run; to start it now:

    ```bash
    systemctl --user start --no-block ad4m-staging-update.service
    ```

    Expected: no output. The first build takes 30 to 90 minutes (a later
    one reuses `~/ad4m-staging-src/target`). Follow it with
    `journalctl --user -u ad4m-staging-update -f` and
    `tail -f ~/.local/share/ad4m-staging/logs/build-*.log`. When it is done:

    ```bash
    jq -r '.last_result, .deployed_sha' ~/.local/share/ad4m-staging/status.json
    ```

    Expected: `deployed (no agent yet)` and the SHA of `origin/staging`.
    `waiting: origin/staging lacks #1215 PR1 (--config)` means `staging`
    does not have the config-file support the unit needs yet; the timer
    deploys by itself once it does.

    The deploy made the storage secret. **Copy it off the box now**, into
    the team's secret store: without it the data folder cannot be opened
    again, and a disk that dies takes both. Copy the file without printing
    it (for example `scp` from your own machine into the store); then
    check that it is there and private:

    ```bash
    stat -c '%a %s %n' ~/.config/ad4m-staging/secrets/storage-secret
    ```

    Expected: `600 65 …/storage-secret` (64 hex characters and a newline).

13. **Create the agent** (first deploy only). `agent.mjs` reads the admin
    credential from its file; the executor derives the agent's passphrase
    from its keyring:

    ```bash
    AD4M_ADMIN_CREDENTIAL_FILE=~/.config/ad4m-staging/secrets/admin-credential node ~/.local/share/ad4m-staging/bin/agent.mjs generate
    ```

    Expected, after about two minutes (Holochain starts and the system
    languages install): `generated did:key:z6Mk…`. From now on every start
    opens the keyring with the storage secret and unlocks the agent from it
    (`Agent unlocked at startup from the keyring` in the log).

14. **Check** with the health commands below.

## Health check

1. The service:

   ```bash
   systemctl --user is-active ad4m-staging.service ad4m-staging-update.timer
   ```

   Expected: `active` twice.

2. The HTTP server:

   ```bash
   curl -fsS http://127.0.0.1:12400/health
   ```

   Expected: `{"status":"ok"}`.

3. The agent:

   ```bash
   AD4M_ADMIN_CREDENTIAL_FILE=~/.config/ad4m-staging/secrets/admin-credential node ~/.local/share/ad4m-staging/bin/agent.mjs status
   ```

   Expected: `unlocked`. `sealed` means the executor did not get its
   storage secret and waits for it (`journalctl --user -u ad4m-staging | grep -i 'storage'`:
   no `AD4M_STORAGE_SECRET_FILE` in the unit, a missing file, or a secret
   that does not open the keyring). `locked` means the keyring does not hold
   the passphrase of an agent made before it (see "Upgrading to the
   encrypted data folder"); `no-agent` means step 13 of the setup has not run.

4. The deployed commit, as the team sees it:

   ```bash
   curl -fsS https://staging.ad4m.dev/status.json | jq -r '.deployed_sha, .last_result, .checked_at'
   ```

   Expected: the SHA of `origin/staging`, `deployed`, and a time less than
   about 15 minutes ago (the timer's last check).

5. Nothing listens beyond loopback:

   ```bash
   ss -ltnH '( sport = :12400 or sport = :12401 or sport = :12402 or sport = :12403 )' | awk '{print $4}' | sort -u
   ```

   Expected: only `127.0.0.1:…` and `[::1]:…` addresses.

6. A caller without the credential gets no operator access through nginx
   (an empty token only reaches sign-up and login). `agent.mjs` refuses to
   send a real credential anywhere but 127.0.0.1, because the token travels
   in the URL and nginx logs URLs; this check sends an empty one:

   ```bash
   AD4M_URL=https://staging.ad4m.dev AD4M_ADMIN_CREDENTIAL_FILE=/dev/null node ~/.local/share/ad4m-staging/bin/agent.mjs status
   ```

   Expected: `agent.status: 403 Capability is not matched, …` and exit
   status 1.

7. Recent log lines:

   ```bash
   journalctl --user -u ad4m-staging -n 50 --no-pager
   ```

   Expected: no repeated `ERROR` lines from `rust_executor`.

## Update

Staging updates itself: merge to `staging` and wait for the timer, at most
10 minutes plus the build. To check now instead of waiting:

```bash
systemctl --user start ad4m-staging-update.service
```

Expected: returns when the check (and any build) is done;
`jq -r .last_result ~/.local/share/ad4m-staging/status.json` shows the
outcome.

| `last_result` | Meaning |
|---|---|
| `deployed` / `deployed (no agent yet)` | The new build passed the check and runs |
| `building <sha>` | A build is running |
| `build failed for <sha> (logs/build-<sha>.log in the state directory)` | The old build keeps running; read `~/.local/share/ad4m-staging/logs/build-<sha>.log` |
| `rolled_back: <sha> failed the gate; <previous> runs again` | The new build did not get healthy and unlocked in 180 s; the previous build runs on the data from before the deploy |
| `waiting: origin/staging lacks #1215 PR1 (--config)` | `staging` cannot run this unit yet; nothing deployed |
| `error: deploying <sha> failed before its check; <old sha> runs again` | A step after the stop failed (the snapshot, for example); the old build was started again; `journalctl --user -u ad4m-staging-update` has the error |
| `rolled_back: the deploy of <sha> was interrupted; <previous> runs again` | An update was killed during the check of `<sha>` (a reboot, the OOM killer, a stopped update service); the next run rolled it back as if it had failed the check |
| `error: the deploy of <sha> was interrupted while <deployed> was stopped; <deployed> runs again` | An update was killed while the deployed build was stopped: during the snapshot, or after a failed check's rollback had restored the data but before it started the build. The next run started the deployed build again; a `<sha>` that had failed its check stays skipped, one killed during the snapshot is built again |
| `error: current is <sha>, but status.json names no deployed build (an interrupted first deploy, or a lost status.json); left to the operator` | `status.json` has no `deployed_sha`, but `current` names a build. Nothing was stopped, moved or built, and every run stops here until this is resolved by hand; see "Roll back" |
| `rolling back by hand from <new sha> to <previous sha>` | A rollback by hand is running |
| `rolled_back by hand: <new sha>; <previous sha> failed the gate too (agent: …)` / `error: the rollback by hand from <new sha> to <previous sha> was interrupted; left to the operator` | A rollback by hand failed its check or was killed. After a failed check or a kill during it, `<previous sha>` is current, on its restored data; after a kill before that, `current` is still `<new sha>`, staging may be stopped, and the data directory may be half a snapshot. The timer deploys nothing until this is resolved by hand; see "Roll back" |
| `error: could not restore the data of <sha>; staging is stopped` | A rollback could not move the data directory aside or copy the snapshot back (a full disk, most likely). Nothing runs, `current` is removed, and the timer deploys nothing until the data is restored by hand; see "Roll back" |
| `error: secret file storage-secret is missing, and the data folder has a keyring only it opens; …` | The storage secret is gone but the data is encrypted under it. Nothing was built or stopped, and no new secret is made, since it could not open the data: put the copy from the secret store back (mode 0600) |
| `error: …` (other) | A precondition failed (missing config or secret, wrong file mode, `git fetch` failed); nothing changed |

`update.sh` does not build a commit again that failed. After fixing what
made it fail (for example freeing disk space), build it again with:

```bash
systemd-run --user --wait --collect --pipe -p EnvironmentFile="$HOME/.config/ad4m-staging/update.env" -p Nice=19 -p IOSchedulingClass=idle -E AD4M_STAGING_RETRY=1 "$HOME/.local/share/ad4m-staging/bin/update.sh"
```

Expected, at the end: `update: deployed <sha>` and
`Finished with result: success`.

## SFU

Calls in a space set to SFU send audio and video to this executor's SFU over
UDP, not through nginx. The SFU offers callers the address it binds; a caller
outside the box's LAN can only reach a public one. The box sits behind a
router, so the SFU binds the LAN address on a fixed port, the router forwards
that port, and the SFU also offers the router's public address on it, learnt
from a STUN server at startup.

1. **Check for NAT.** Compare the box's own addresses with the public one:

   ```bash
   ip -4 -o addr show scope global | awk '{print $2, $4}'
   dig +short staging.ad4m.dev
   ```

   If an interface has the address `dig` prints, there is no NAT: use that
   address as `sfu_bind_addr` below and skip the router step. Otherwise note
   the LAN address of the interface the router reaches (`<LAN IP>`).

2. **Deploy a build with the SFU settings first.** A build from before
   coasys/ad4m#1448 refuses the `sfu_*` keys ("unknown key") and does not
   start, so add them only once the deployed build knows them (see
   "Update"):

   ```bash
   ~/.local/share/ad4m-staging/current/ad4m-executor run --help | grep -q -- --sfu-udp-port && echo ready
   ```

   Expected: `ready`. Before a rollback to an older build, take the
   `sfu_*` keys out of the config again.

3. **Config.** Add to `~/.config/ad4m-staging/executor-config.json`:

   ```json
   "sfu_bind_addr": "<LAN IP>",
   "sfu_udp_port": 40000,
   "sfu_stun_server": "stun.l.google.com:19302"
   ```

   Add `"sfu_public_addr": "<public IP>"` only if step 6 shows the wrong
   public address.

   Optional, next to `sfu_stun_server`: `"sfu_ice_servers": [{"urls":
   ["turns:<host>:443?transport=tcp"], "secret": "<coturn
   static-auth-secret>"}]` is the relay callers use when UDP to the SFU fails
   (it replaces their public STUN; the build's `run --help` must list
   `--sfu-ice-servers`). The relay's own setup is under `sfu_ice_servers` in
   `docs-src/pages/developer-guides/executor-config.mdx`. Staging configures
   none today. Each credential's username holds the member's DID, so the
   relay's operator sees which members use it: use a third-party TURN service
   only if that is acceptable.

   Check the file:

   ```bash
   jq '{sfu_bind_addr, sfu_udp_port, sfu_stun_server, sfu_public_addr}' ~/.config/ad4m-staging/executor-config.json
   ```

   Expected: the values above (`sfu_public_addr: null` unless set).

4. **Router.** Forward UDP port 40000 on the public side to `<LAN IP>`, port
   40000. UDP only, the same port on both sides.

5. **Host firewall (root).** Allow inbound UDP 40000:

   ```bash
   sudo ufw allow 40000/udp comment 'ad4m staging SFU'
   ```

   Expected: `Rule added` (and `Rule added (v6)`).

6. **Restart and check:**

   ```bash
   systemctl --user restart ad4m-staging.service
   journalctl --user -u ad4m-staging --since -5min | grep 'SFU media:'
   ```

   Expected, one line: `SFU media: bind <LAN IP>:40000 (fixed port);
   advertised <public IP>:40000 (from STUN); reachability public (reflexive
   <public IP>:40000)`. `<public IP>` is what `dig +short staging.ad4m.dev`
   prints. If startup stops with `SFU UDP port 40000 on <LAN IP> is not
   available`, another process holds the port, or `<LAN IP>` is not an
   address of this box.

The public address is read at startup only. The box's public IP is dynamic:
when it changes, restart `ad4m-staging.service` so the SFU offers the new
one. Until then callers outside the LAN cannot reach the SFU.

Callers join the SFU of the executor they are signed in to. Everyone in a
call must sign in to staging itself: someone on another executor (a local
one, or the team node) is in a separate call with the same name.

## The storage secret and the encrypted data folder

An executor with a keyring keeps its data folder encrypted at rest, under
keys that the storage secret opens. On staging:

- **The file.** `~/.config/ad4m-staging/secrets/storage-secret`, mode 0600,
  64 hex characters. `update.sh` makes it once, before it stops anything,
  with the build it is about to deploy, and only when it is missing; it
  never replaces it and never prints it. A build from before the keyring
  cannot make one; it is deployed without (it does not read the file), and
  the first deploy of a build with the keyring makes it.
- **Named by path.** The unit sets `AD4M_STORAGE_SECRET_FILE` to the file
  itself, not to a `LoadCredential=` copy: the executor checks which disk
  the file is on, and a copy in the unit's credentials directory would hide
  that.
- **Same disk as the data, allowed.** The secret lives in the service
  user's home, where `update.sh` (run as that user, without root) can write
  it; the data folder is in the same home, so both are on one disk unless
  the home spans several (`df --output=source ~/.config/ad4m-staging ~/.ad4m-staging`
  shows one device twice when they share it). The executor refuses a secret on the
  data folder's disk unless `AD4M_ALLOW_SECRET_ON_DATA_DISK=true`, which the
  unit sets, and then reports the data as not encrypted at rest
  (`encrypted_at_rest: false`, `secret_on_data_disk: true` in
  `runtime.storageStatus`): whoever takes the disk has both. On a host with
  a second disk, move the file there (mode 0600, owned by the service user,
  in a 0700 directory), point the unit's `AD4M_STORAGE_SECRET_FILE` at it,
  add `AD4M_STAGING_STORAGE_SECRET=<that path>` to
  `~/.config/ad4m-staging/update.env` so `update.sh` checks that file, and
  drop the allow line from the unit.
- **Lost secret, lost data.** Keep the copy from setup step 12. If the file
  goes missing while the data folder has a keyring, `update.sh` stops with
  an error instead of making a new one; put the copy back.
- **Other installs** that run `update.sh` against their own unit need the
  same two `Environment=` lines. Without them a build with the keyring
  starts sealed, fails the check (`agent: sealed`) and is rolled back; the
  agent and its data stay as they were.

### Upgrading to the encrypted data folder

For a staging executor whose agent was made before the keyring (it unlocks
from `secrets/unlock-passphrase`). The first start of a build with the
keyring opens the keyring with the storage secret, reads the passphrase
file once and keeps the passphrase in the keyring; after that the file is
not needed. Do steps 1 to 3 before the timer deploys such a build, or after
a deploy of one failed with `agent: sealed`.

1. Install the scripts (setup step 5), the units (setup step 10) and the
   passphrase drop-in. The new unit has no passphrase lines; the drop-in
   adds them back for the upgrade. Both still run the build that runs now:

   ```bash
   install -D -m 0644 deploy/staging/capture-passphrase.conf ~/.config/systemd/user/ad4m-staging.service.d/capture-passphrase.conf && systemctl --user daemon-reload
   ```

   Expected: no output.

2. Deploy. The timer does it when `staging` moves; after a deploy that
   failed with `agent: sealed`, build it again with
   `AD4M_STAGING_RETRY=1` (see "Update"). `update.sh` makes the storage
   secret before it stops the executor. Expected: `last_result` is
   `deployed`.

3. Check that the keyring holds the passphrase:

   ```bash
   journalctl --user -u ad4m-staging --since today | grep -E 'keyring now holds the agent passphrase|AD4M_UNLOCK_PASSPHRASE_FILE is no longer needed'
   ```

   Expected: at least one line. Copy the storage secret off the box (setup
   step 12).

4. Keep the drop-in and the passphrase file while `previous` is a build
   from before the keyring: a rollback to it runs on its old data and
   unlocks from the file. Once the next deploy has passed its check
   (`previous_sha` is then a build with the keyring), remove the drop-in,
   then the file, and restart:

   ```bash
   rm ~/.config/systemd/user/ad4m-staging.service.d/capture-passphrase.conf && systemctl --user daemon-reload && rm ~/.config/ad4m-staging/secrets/unlock-passphrase && systemctl --user restart ad4m-staging.service
   ```

   Expected: no output; health check 3 prints `unlocked`. Remove the drop-in
   first: while it is installed, the unit does not start without the file.

## Rotate secrets

**Admin credential.** As in the guide, with the staging paths:

```bash
python3 -c 'import os,secrets,sys; fd=os.open(sys.argv[1], os.O_WRONLY|os.O_CREAT|os.O_EXCL, 0o600); os.write(fd, secrets.token_urlsafe(32).encode()); os.close(fd)' ~/.config/ad4m-staging/secrets/admin-credential.new && mv ~/.config/ad4m-staging/secrets/admin-credential.new ~/.config/ad4m-staging/secrets/admin-credential && systemctl --user restart ad4m-staging.service
```

Expected: no output. Then health check 3 prints `unlocked`.

**Storage secret and agent.** The storage secret cannot be rotated by this
script: a new one does not open the keyring. On staging, starting over means
a new, empty agent and data folder, and no deploy may run in between: until
step 13 has run again, `status.json` still says an agent was unlocked, so a
deploy would fail its check, and so would its rollback.

1. Stop the timer and wait for a running update to end (or stop it):
   `systemctl --user stop ad4m-staging-update.timer ad4m-staging-update.service`
2. Stop the executor: `systemctl --user stop ad4m-staging`.
3. Move `~/.ad4m-staging` aside, move `secrets/storage-secret` aside with
   it (it opens only that folder), make a new one with the running build
   (`(umask 077 && ~/.local/share/ad4m-staging/current/ad4m-executor storage new-secret | head -n 1 > ~/.config/ad4m-staging/secrets/storage-secret)`;
   expected: no output), and run `~/.local/share/ad4m-staging/current/ad4m-executor init --data-path ~/.ad4m-staging`.
4. Start the executor and repeat setup step 13.
5. Start the timer again: `systemctl --user start ad4m-staging-update.timer`.

All staging data and accounts are gone after that.

## Roll back

A failed deploy rolls back by itself. To go back to the previous build when
the new one passed the check but misbehaves, stop the timer and any update
that is running (stopping the timer alone leaves a running build alone, and
`rollback` then fails with `another update is running`), then roll back:

```bash
systemctl --user stop ad4m-staging-update.timer ad4m-staging-update.service && systemd-run --user --wait --collect --pipe -p EnvironmentFile="$HOME/.config/ad4m-staging/update.env" "$HOME/.local/share/ad4m-staging/bin/update.sh" rollback
```

Expected, at the end: `update: <previous sha> runs again` and
`Finished with result: success`; `status.json` then has `deployed_sha` =
the previous SHA and `last_result` =
`rolled_back by hand: <new sha>; <previous sha> runs again`.
`error: no previous build to roll back to` means there is only one build
(the first deploy, or a second rollback in a row).
`error: current is <…>, not the deployed <sha>; …` means a deploy or
rollback did not finish, or a restore failed; `rollback` changes nothing
then. After a deploy killed in its check, start the timer again: its next
run rolls that deploy back. Otherwise see the cases below.
`error: the unfinished rollback by hand keeps the data of <sha> in …`
means an earlier rollback moved the newer build's data aside and did not
finish; `rollback` changes nothing until it is resolved as below.
`error: no snapshot of the data of <previous sha>; …` means the snapshot is
missing; the previous build would start on data a newer build may have
migrated. Only if that is acceptable, run the same command with
`-E AD4M_STAGING_KEEP_DATA=1` after `--pipe`.
`error: could not restore the data of <sha>; staging is stopped` (also
written by an automatic rollback) means the data directory could not be
moved aside or the snapshot could not be copied back, most likely because
the disk is full. Nothing runs and `current` is gone, so neither a reboot
nor the timer starts a build on a half-copied data directory. The failed
build's data is in `~/.ad4m-staging.failed` (unless the move failed, then
it is still in `~/.ad4m-staging`), and the snapshot of `<sha>` is kept.
Free space, then restore by hand. Each step runs only if the one before it
succeeded: if the move aside fails, nothing is copied over the data
directory and nothing starts.

```bash
S=~/.local/share/ad4m-staging; sha=<sha>; snap=$(ls -d "$S"/snapshots/*-"$sha" | tail -n 1); { [ ! -e ~/.ad4m-staging ] || mv ~/.ad4m-staging ~/.ad4m-staging.failed.2; } && cp -a --reflink=auto "$snap" ~/.ad4m-staging && ln -sfn "releases/$sha" "$S/current" && systemctl --user start ad4m-staging
```

Then run health check 3. If `<sha>` is not the `deployed_sha` in
`status.json` (a rollback by hand), also set it:
`jq --arg s "$sha" '.deployed_sha = $s | .previous_sha = null | .in_flight = null' "$S/status.json" > "$S/status.json.new" && mv "$S/status.json.new" "$S/status.json"`.

**A rollback by hand that did not finish** (`… failed the gate too` or
`error: the rollback by hand from <new sha> to <previous sha> was interrupted`).
Every run of the timer stops at it until `in_flight` is cleared. Find out
how far it got:

```bash
S=~/.local/share/ad4m-staging; readlink "$S/current"; jq -r .failed_data "$S/status.json"; ls -d ~/.ad4m-staging ~/.ad4m-staging.failed
```

- `current` is `releases/<previous sha>`: the rollback failed its check or
  was killed during it. The previous build is on the restored snapshot, and
  the newer build's data is in `~/.ad4m-staging.failed`. Run health check
  3. If the previous build is up and unlocked now, record it with the `jq`
  command above (`sha=<previous sha>`). Otherwise go forward again: stop
  `ad4m-staging`, move `~/.ad4m-staging` aside, move
  `~/.ad4m-staging.failed` back to `~/.ad4m-staging`, run
  `ln -sfn "releases/<new sha>" "$S/current"`, start `ad4m-staging`, and
  run
  `jq '.in_flight = null' "$S/status.json" > "$S/status.json.new" && mv "$S/status.json.new" "$S/status.json"`.
  `rollback` refuses in this state, because `current` is not `deployed_sha`.
- `current` is `releases/<new sha>` and `failed_data` is `<new sha>`: the
  rollback was killed after it moved the data aside, most likely while it
  copied the snapshot back. Staging is stopped, `~/.ad4m-staging` is half a
  snapshot or missing, and the newer build's data is in
  `~/.ad4m-staging.failed`. Go forward again as above, without the `ln`
  step (move `~/.ad4m-staging` aside only if it exists). `rollback` refuses
  until `in_flight` is cleared, because it would replace
  `~/.ad4m-staging.failed`; after going forward it can run again.
- `current` is `releases/<new sha>` and `failed_data` is `null`: the
  rollback was killed before it moved the data aside. Staging may be
  stopped (a kill before the stop leaves it running); `~/.ad4m-staging` is
  the newer build's data, whole (if it is missing, the kill came right
  after the move: move `~/.ad4m-staging.failed` back first). A
  `~/.ad4m-staging.failed` next to it is from an earlier rollback. Start
  `ad4m-staging` if it is not running and clear `in_flight` as in the first
  case, or run the rollback command again.

After going forward, the timer deploys the next commit on `staging` again.

**`error: current is <sha>, but status.json names no deployed build`**:
either `status.json` was lost or reset, or the very first deploy was killed
before its check. `update.sh` cannot tell the two apart, so it touches
nothing. Run health check 3.
- If `<sha>` runs and prints `unlocked`, `status.json` was lost. Write it
  again (drop `agent` if the check printed `no-agent`):
  `S=~/.local/share/ad4m-staging; p=$(readlink "$S/previous" || true); jq -n --arg s "<sha>" --arg p "${p#releases/}" '{deployed_sha: $s, previous_sha: (if $p == "" then null else $p end), agent: "unlocked"}' > "$S/status.json.new" && mv "$S/status.json.new" "$S/status.json"`.
  The next run then treats `<sha>` as deployed, and `rollback` can still
  go back to `previous`.
- If this was the first deploy, stop `ad4m-staging`, move `~/.ad4m-staging`
  aside (it holds only what the unchecked build wrote) and
  `rm ~/.local/share/ad4m-staging/current`. The next run deploys the head
  of `staging` again as the first deploy.

What `rollback` does: stops the executor, moves the data directory to
`~/.ad4m-staging.failed` (replacing an older one; `failed_data` in
`status.json` then names the build it holds), restores the snapshot
taken when the new build replaced the previous one, points `current` at the
previous build, starts it and checks it. **Everything written to staging
since that deploy is lost** (it stays readable in `~/.ad4m-staging.failed`).
The head of `staging` counts as failed, so the timer does not deploy it
again; the next commit on `staging` deploys normally. There is one step
back: after a rollback, `previous` is gone. Snapshots of failed deploys do
not push out the one a rollback needs: the newest snapshot of the running
build and of the one before it are kept. Restart the timer when you are done:

```bash
systemctl --user start ad4m-staging-update.timer
```

Expected: no output.

## Migrating the team node off the launcher

> **Not done. Needs a window approved by Nico.** The team node serves the
> team; this is the plan for that window, not something to run ahead of it.
> Nothing here touches the node until step 5 of the guide's "Moving an executor
> off the launcher".

The team node runs today inside the ADAM Launcher on the same box: TLS on
`0.0.0.0:12100`, MCP on `0.0.0.0:3001`, RPC on `127.0.0.1:12000`, the dapp
server on `127.0.0.1:8080`, multi-user on, SMTP set. Follow the guide's
"Moving an executor off the launcher" with these values:

- Config: `~/.config/ad4m-team/executor-config.json` with `port: 12000`,
  `tls_config` (certificate and key paths, `tls_port: 12100`),
  `smtp_config` with `password_file`, `mcp_enabled: true`, `mcp_port: 3001`,
  `run_dapp_server: true`.
- Secrets: `~/.config/ad4m-team/secrets/` with `admin-credential` (new),
  `unlock-passphrase` (the existing one, for its first start with the
  keyring only; see "Upgrading to the encrypted data folder"),
  `storage-secret` (made with `ad4m-executor storage new-secret`; on a
  disk other than the data where the box has one) and `smtp-password`.
- Unit: `~/.config/systemd/user/ad4m-team.service`, a copy of
  `ad4m-staging.service` with the `ad4m-team` paths, `ExecStart=` on an
  `ad4m-executor` built from the commit the launcher runs, a third
  `LoadCredential=` line for `smtp-password` with
  `AD4M_SMTP_PASSWORD_FILE=%d/smtp-password`, and without
  `Environment=MCP_HOST=127.0.0.1` (MCP stays on `0.0.0.0:3001`, now behind
  the admin credential).
- Ports to check free after quitting the launcher: 12000, 12100, 3001, 8080.
- Check after the start: the guide's health check against port 12000 with
  the `ad4m-team` secret paths; `ss` shows `0.0.0.0:12100` and
  `0.0.0.0:3001`; a team member logs in from a client over `https://…:12100`.
