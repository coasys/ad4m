# Running an AD4M Executor — Operator Guide

> **Audience.** This file is for the person who stands up and maintains the executor process — downloading, initializing, running, unlocking, and verifying. If you were handed a running executor's address and just need to authenticate against it, see `references/setup.md` instead.

## Getting the Executor

### Option 1: Download from GitHub Releases (Recommended)

Download pre-built binaries from [GitHub Releases](https://github.com/coasys/ad4m/releases):

```bash
# First, check the latest release version:
LATEST=$(curl -s https://api.github.com/repos/coasys/ad4m/releases/latest | grep '"tag_name"' | sed 's/.*"tag_name": "//;s/".*//')
VERSION=${LATEST#v}  # strip leading 'v'

# Linux x64
curl -L -o ad4m-executor "https://github.com/coasys/ad4m/releases/download/${LATEST}/ad4m-cli-executor-linux-${VERSION}-x64"
curl -L -o ad4m "https://github.com/coasys/ad4m/releases/download/${LATEST}/ad4m-cli-client-linux-${VERSION}-x64"
chmod +x ad4m-executor ad4m
sudo mv ad4m-executor ad4m /usr/local/bin/
```

> **Always use the latest release.** Check the [releases page](https://github.com/coasys/ad4m/releases) for the most recent version. Pre-release versions (e.g., `-rc1`) may also be available.

Available assets per release, each with a `.sha256` file beside it:
- `ad4m-cli-executor-linux-*-x64`, `ad4m-cli-executor-macos-*-aarch64` — Executor binary
- `ad4m-cli-client-linux-*-x64`, `ad4m-cli-client-macos-*-aarch64` — CLI client
- `Coasys-*-linux-x64.AppImage`, `Coasys-*-macos-aarch64.dmg`, `Coasys-*-android.apk` — the Coasys app

Check the [releases page](https://github.com/coasys/ad4m/releases) for the latest version.

### Option 2: Build from Source

Requires: Rust 1.92+, Deno, Go, `holochain_cli`

```bash
git clone https://github.com/coasys/ad4m.git
cd ad4m
git checkout dev  # or feature branch
cargo build --release
```

Produces two binaries in `target/release/`:
- `ad4m-executor` — the executor (server) and CLI combined
- `ad4m` — the CLI client

## Setup Sequence

**Critical**: Run `init` before first `run`. The executor panics without the bootstrap seed file.

### Step 1: Initialize

```bash
ad4m-executor init --data-path /path/to/.ad4m
```

Creates:
- `mainnet_seed.seed` — bootstrap configuration (languages, network settings)
- `last-seen-version` — version tracking

`init` refuses a seed whose `languageLanguageBundle` is empty or only whitespace. The error names that field, and `mainnet_seed.seed` is not written (an existing seed file is left as it is). Loading the language language refuses the same field, so a data folder that already has an empty bundle does not get a 0-byte `bundle.js`.

### Step 2: Run Executor

```bash
# Keep the secret in a mode-600 file and export it. Never pass it as a flag:
# `--admin-credential <value>` is visible to every user on the host via `ps`
# and stays in the shell history.
export AD4M_ADMIN_CREDENTIAL="$(cat /path/to/.ad4m/admin-credential)"
ad4m-executor run \
  --app-data-path /path/to/.ad4m \
  --port 12000 \
  --enable-mcp true
```

**Key flags:**
| Flag | Default | Description |
|------|---------|-------------|
| `--app-data-path` | (required) | Data directory |
| `--port` | 12000 | API port (WebSocket RPC + HTTP) |
| `AD4M_ADMIN_CREDENTIAL` (env) / `--admin-credential` | (none, **required**) | Admin auth token. Set it through the environment variable; the flag form leaks the secret into `ps` output and shell history. Without it (or with an empty value) `run` exits with an error, unless insecure mode is enabled through `--insecure-no-admin-credential` or `AD4M_INSECURE_NO_ADMIN_CREDENTIAL=true` (next row) |
| `--insecure-no-admin-credential` / `AD4M_INSECURE_NO_ADMIN_CREDENTIAL=true` | off | Tests and local development only: start without a credential. An empty token then has admin access on a loopback-bound API only, and a proxy or tunnel in front of that API needs a credential (see "A proxy or tunnel in front of a loopback listener" under Step 4); with `--localhost false` or TLS, a caller with no token can request a capability, check whether multi-user mode is on, and sign up and log in when it is. Never set it on an executor anyone else can reach. Only `true` enables it; `false`, `0`, `no` or `off` leave it off. An empty value is an error that names the variable, as for every `AD4M_<FLAG>`, and other values are an error |
| `--enable-mcp` | false | Enable MCP server |
| `--mcp-port` | 3001 | MCP server port |
| `--hc-admin-port` | 2000 | Holochain admin port |
| `--hc-app-port` | 1337 | Holochain app interface port |

For a long-running executor, put these settings in a config file instead
(`ad4m-executor run --config <file>`), with the admin credential in a file
named by `AD4M_ADMIN_CREDENTIAL_FILE`. The keys, the `AD4M_<FLAG>` variables
and their precedence are in `pages/developer-guides/executor-config.mdx`
("Executor config file"); `ad4m-executor config print` shows what `run`
would start with.

To run the executor as a `systemd` service without the launcher (a unit
with the secrets loaded through `LoadCredential=`, updates with a copy of
the data directory, health checks, rollback, moving an executor off the
launcher), follow `headless-executor.md`.

**For AI agents**: Always run in a screen session with logging:

```bash
export AD4M_ADMIN_CREDENTIAL="$(cat ~/.ad4m/admin-credential)"   # screen inherits the exported variable
screen -dmS ad4m-executor bash -c 'ad4m-executor run --app-data-path ~/.ad4m --port 12000 --enable-mcp true 2>&1 | tee /tmp/ad4m-executor.log'
```

After startup, **write down** where the admin credential lives (the file path — never the value itself), the screen session name (`ad4m-executor`), log path (`/tmp/ad4m-executor.log`), MCP endpoint, and data path so you and your human can debug later. The executor is now running in the background — don't start another one.

### Step 3: Generate Agent

First run only. Creates cryptographic keys and DID identity. It refuses (409)
an agent that is already initialised — a second `generate` does not replace the
existing keys and DID; unlock the existing agent instead (Step 4).

```bash
ad4m --executor-url http://localhost:12000 -a "$(cat <admin-credential-file>)" agent generate --passphrase <passphrase>
```

**There is no REST endpoint for this.** The executor's only HTTP routes are
`/`, `/health`, `/metrics` (operator only, see "Resource metrics" below),
`/internal/shutdown` and the binary audio feed — everything
else, `agent.generate` included, is a WebSocket-RPC method (`api/mod.rs`).
The CLI above is the WS client; see `references/setup.md` → "WebSocket RPC API (Fallback)" to call it
directly.

This triggers Holochain conductor startup and language installation. Takes 30-60 seconds.

### Step 4: Unlock Agent (subsequent starts)

After restarting the executor, unlock the agent:

```bash
ad4m --executor-url http://localhost:12000 -a "$(cat <admin-credential-file>)" agent unlock --passphrase <passphrase>
```

A service can skip this step: with `AD4M_UNLOCK_PASSPHRASE_FILE` pointing at
a mode-600 file holding the passphrase, the executor unlocks the agent
itself at every start (see "Unlocking at startup" in
`pages/developer-guides/executor-config.mdx`).

`agent generate`, `agent unlock` and `agent lock` send no stored capability
token, so `-a` passes the admin credential. Same caveat as Step 3: this is
WS-RPC (`agent.unlock`), not a REST endpoint.

**Skipping this step is expected to break every other auth path — by design, not by bug.** An executor is only usable once its main operator has unlocked it. The wallet keeps signing keys in memory only; immediately after a restart, before `unlock` runs, the executor holds just the encrypted cipher — it can check that a password/credential is *structurally* valid but cannot actually sign anything, so it fails at key lookup instead. **What's actually wrong here is the error message, not the lockout itself:** a third party trying to authenticate against a not-yet-unlocked executor should fail immediately with a clear "this executor hasn't been unlocked yet" message, not a confusing one that reads like a bad credential:

- `login_email` (multi-user) → `User key not found on executor` — reads like a wrong password. It's actually "nobody has unlocked this executor yet."
- `request_capability` → `generate_jwt` (capability flow) → `main key not found` — the capability bootstrap is equally blocked until unlock.

If you're the executor's operator and don't have CLI access handy, the same unlock is available over the WebSocket RPC API (`references/setup.md` → "WebSocket RPC API (Fallback)"): `agent.unlock` with the agent's passphrase. If you're a third party hitting either error, this isn't something to retry your way around — someone with operator access needs to unlock the executor first.

**Test-only mode, not a security bug: the empty token is the operator on loopback only.** `run` refuses to start without an admin credential unless it is passed `--insecure-no-admin-credential` (or `AD4M_INSECURE_NO_ADMIN_CREDENTIAL=true`). On an executor started that way, with no admin credential configured (neither `AD4M_ADMIN_CREDENTIAL` nor `--admin-credential`), an empty token resolves to full (`ALL_CAPABILITY`) access, including `agent.unlock`, on an API listener bound to a loopback address (the default, `--localhost true`). This is the single-user local mode for tests and development: multi-user mode is refused in it (at startup and by `user.setMultiUserEnabled`), since the empty token would be the operator of every user. On a listener bound to any other address (`--localhost false`, or the HTTPS listener when TLS is configured) a caller with no token is anonymous: it can request a capability (`agent.requestCapability`), check whether multi-user mode is on, and sign up and log in when it is. It cannot read, unlock or administer anything. To administer an executor over the network, set an admin credential.

**A proxy or tunnel in front of a loopback listener needs an admin credential.** A reverse proxy or tunnel on the same host (nginx, Caddy, Traefik, cloudflared, `tailscale serve`, `ssh -R`) connects to the executor from `127.0.0.1`, so its remote clients arrive on the loopback listener. A request that carries a `Forwarded`, `X-Forwarded-For` or `X-Real-IP` header is treated as a network caller, which covers most HTTP proxy configurations. A proxy that sets none of these headers (a raw TCP or stream forward, `ssh -R`, an nginx `proxy_pass` without `proxy_set_header`) is still treated as the operator, and so is every client behind it. Set an admin credential on any executor you put a proxy or tunnel in front of.

**No admin credential is a testing/development mode, not a deployment target.** The launcher always sets an admin credential; an executor with none configured only happens when `ad4m-executor` is started by hand with `--insecure-no-admin-credential` and without `AD4M_ADMIN_CREDENTIAL` or `--admin-credential`. Production deployments must set one. **Never pass the flag except on loopback/local test setups.**

**A web page open in a browser on the same machine can reach a loopback executor too.** The HTTP API accepts requests from any origin (no CORS restriction), and the WebSocket API doesn't check the `Origin` header either. On an executor with no admin credential, that means any page open in a local browser — not just terminal tools — gets the same operator access a local CLI would. Chrome asks the user for Local Network Access permission before a public site can reach loopback (for HTTP since Chrome 142, for WebSocket since Chrome 147), but one click grants it, and other browsers may not ask at all. Don't run without a credential on a machine where you also browse untrusted sites with an executor holding real data.

Before [#1059](https://github.com/coasys/ad4m/issues/1059) the empty token had full access on every listener.

### Step 5: Verify

```bash
# Is the executor up at all? (this one really is an HTTP route)
curl -s http://localhost:12000/health          # {"status":"ok"}

# Agent status — WS-RPC `agent.status`, via the CLI
ad4m --executor-url http://localhost:12000 agent status

# Expected: initialized + unlocked, with the agent's did:key:z6Mk… DID
```

### Resource metrics

`GET /metrics` gives the executor's resource counters in the Prometheus text
format: per perspective (queries, query time, live subscriptions, subscription
re-checks, links added and removed, store bytes on disk), per user DID
(queries, query time, live subscriptions, links written, perspectives owned),
per language (calls, call time, errors, calls in flight) and executor-wide
(open perspectives, open SPARQL stores, queries in flight).

The output names users and perspectives, so only the operator reads it: send
the admin credential as a bearer token. Any other caller gets 403.

```bash
printf 'Authorization: Bearer %s\n' "$AD4M_ADMIN_CREDENTIAL" |
  curl -s -H @- http://localhost:12000/metrics
```

A Prometheus scrape job sets the same header with `authorization: { credentials_file: … }`.
Counters start at 0 when the executor starts, and when a language or perspective
loads again.

## Operator Networking for Remote Executors

The executor itself only speaks plain HTTP / WebSocket on its ports, and every request carries a secret — the admin credential, a JWT, or a password on login. **Anything that leaves the machine therefore goes through an SSH tunnel or a TLS proxy. Never point an agent at `http://<remote-host>:3001/mcp` or `http://<remote-host>:12000` across a network.** Flux UI (browser) additionally needs a real TLS certificate for non-localhost connections, because browsers block mixed content.

**Option A: SSH tunnel (encrypted by SSH, no certificate needed — simplest for agents)**

```bash
# On agent machine — forward both API and MCP ports
ssh -L 12000:localhost:12000 -L 3001:localhost:3001 user@executor-host
# Now agent connects to localhost:12000 / localhost:3001 as if local
```

**Option B: Caddy reverse proxy (auto TLS, needed for Flux UI)**

```bash
# On executor machine — install Caddy, then one TLS front for BOTH ports
# (the `caddy reverse-proxy` one-liner only fronts a single upstream):
cat > Caddyfile <<'EOF'
ad4m.yourdomain.com {
    reverse_proxy localhost:12000
}
mcp.yourdomain.com {
    reverse_proxy localhost:3001
}
EOF
caddy run --config Caddyfile
# Flux connects to https://ad4m.yourdomain.com
# MCP clients connect to https://mcp.yourdomain.com/mcp
# Requires: both names pointing to the executor IP, ports 80/443 open
```

**Option C: Cloudflare Tunnel (no port forwarding, free TLS)**

```bash
# On executor machine. A quick tunnel exposes ONE local port, so run one per port:
cloudflared tunnel --url http://localhost:12000   # API + Flux → https://xxx.trycloudflare.com
cloudflared tunnel --url http://localhost:3001    # MCP        → https://yyy.trycloudflare.com/mcp
# Each process prints its own https://….trycloudflare.com URL: point Flux at the
# first and MCP clients at the second (plus /mcp). Exposing only port 12000 gives
# you the API but no MCP endpoint. For a single hostname that routes both, use a
# named tunnel with an ingress config (host- or path-based rules) instead.
```

## Directory Structure

After init + generate, `--app-data-path` contains:

```
.ad4m/
├── ad4m/
│   ├── h/                    # Holochain data
│   │   ├── c/                # Conductor (databases, lair keystore, wasm-cache)
│   │   └── d/                # DNA data
│   └── languages/            # Installed language bundles
├── ad4m_db.sqlite            # Agent database
├── mainnet_seed.seed         # Bootstrap configuration
└── perspectives/             # Per-perspective SPARQL (Oxigraph) stores
```
