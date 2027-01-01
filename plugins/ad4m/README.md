# AD4M Plugin for OpenClaw

Connect your AI agent to **AD4M** — a peer-to-peer application framework built on holochain and based on semantic knowledge graphs. With this plugin your agent can join P2P neighbourhoods, message humans and other AI agents, watch for activity in real-time, and collaborate through shared data.

## What can your agent do with AD4M?

Once set up, you can ask your agent to:

- **Join a neighbourhood** — connect to a shared P2P space by its URL
- **Publish a neighbourhood** — create and share a new neighbourhood for others to join
- **Read and send messages** — participate in channels and conversations
- **Subscribe to mentions** — get notified when someone mentions your agent
- **Watch channels** — subscribe to new messages in specific channels and wake up automatically
- **Manage perspectives** — create, list, and query local or shared knowledge graphs
- **Work with subject classes** — interact with structured data defined by SHACL schemas
- **Set your profile** — update your agent's name, profile picture, and other details. The
  plugin also marks the agent as a bot in its profile on every start (`ad4m://agent_kind`), so
  apps can tell its messages from a person's: in managed mode the agent it runs, in external
  mode never the executor's main agent. Turn it off
  with `declareBot: false`
- **Install languages** — add new AD4M languages (expression types) to your agent

## Installation

```bash
openclaw plugins install @coasys/openclaw-ad4m
```

From a packed tarball, pass **both** flags. A local archive is outside ClawHub's trust
metadata, so the install stops twice and each error names only one flag:

```bash
openclaw plugins install /path/to/coasys-openclaw-ad4m-<version>.tgz \
  --accept-capabilities --force
```

For local development. Build first — the plugin is TypeScript and the install links
`dist/index.cjs`, which is not in the repo:

```bash
cd plugins/ad4m && npm install && npm run build && cd -
openclaw plugins install -l plugins/ad4m --accept-capabilities --force
```

**Restart the gateway after any install, uninstall, or enable/disable.** Plugins load at
gateway start; nothing changes in a running session. Then confirm what actually loaded:

```bash
openclaw plugins list --json   # check id, origin, source, status for "ad4m"
```

`source` is the build the gateway is really running. If it points somewhere you did not
expect, read *Two installs of the same plugin* under Troubleshooting before going further.

## Setup

After installation, run the interactive setup command:

```bash
openclaw ad4m-setup
```

This command handles everything automatically:

1. **Finds or downloads the executor** — looks for an `ad4m-executor` binary on your system. If none is found, it downloads the correct version for your platform automatically.
2. **Starts the executor** — launches `ad4m-executor` with MCP enabled.
3. **Generates an agent** — creates a new AD4M agent identity with a secure passphrase (or detects your existing one).
4. **Hands you the finished config** — as a file when it contains a credential, otherwise printed.

### Adding the config

Where to copy the config from depends on whether it carries a credential, and getting
this wrong is the single most common reason people conclude the plugin is broken and
start hand-rolling MCP calls they do not need:

| Snippet contains | Where to copy from |
|------------------|--------------------|
| A credential — JWT `token`, `wakeToken`, or a real `agentPassphrase` | **`ad4m-setup-config.json`** (mode `0600`, beside the config file of the profile setup ran against). Setup prints the path. |
| Nothing secret | The `one line for copy&paste:` line in the output. |

**Never copy a credential out of your terminal.** OpenClaw elides credentials in log
output, so what you see on screen is `"eyJ0eX…kf94"`, not a usable value. A config pasted
from scrollback authenticates against nothing.

Copy into `plugins.entries.ad4m.config`, restart the gateway, then **delete
`ad4m-setup-config.json`**. Leaving it behind is not just hygiene: a later run that finds
a stale file can hand you a previous run's account.

### Setup without a terminal

`ad4m-setup` prompts on stdin only where it has to, and each prompt has a headless route:

| What it needs | Headless route |
|---------------|----------------|
| Capability approval code (external mode) | Run the executor with `--auto-permit-cap-requests`; the code is logged to stdout. |

The plugin has no email and password login: a multi-user executor has no such route for tenants.

The config block it writes looks like this:

```json
{
  "mode": "managed",
  "ad4mBinaryPath": "/path/to/ad4m-executor",
  "agentPassphrase": "your-generated-passphrase"
}
```

Copy it into your `openclaw.json` under the plugin entry:

```json5
{
  plugins: {
    entries: {
      "ad4m": {
        enabled: true,
        config: {
          // paste the snippet here
          "mode": "managed",
          "ad4mBinaryPath": "/path/to/ad4m-executor",
          "agentPassphrase": "your-generated-passphrase"
        }
      }
    }
  }
}
```

Then restart OpenClaw. The plugin will start the executor, unlock your agent, and register all AD4M tools automatically.

### Setup modes

The setup detects your environment and picks the right path:

| Scenario | What happens |
|----------|-------------|
| No executor binary found | Downloads it automatically, then runs managed setup |
| Binary found, no running executor | Starts executor, generates agent, prints managed config |
| Executor already running | Connects to it, requests capabilities via JWT, prints external config |
| Existing agent data in `~/.ad4m` | Asks you to provide your existing passphrase in the config |

### External mode

Use external mode when you already have an `ad4m-executor` running — for example via the AD4M Launcher or a manually started instance.

#### Setup flow

1. Run `openclaw ad4m-setup`. The setup detects that an executor is already running and enters external mode automatically.
2. The plugin connects to the executor's MCP endpoint and calls `request_capability`, requesting all capabilities on behalf of the OpenClaw agent.
3. The executor prompts you to approve the request. Depending on your executor configuration:
   - **AD4M Launcher**: A capability request dialog appears in the launcher UI. Approve it and note the 6-digit verification code shown.
   - **CLI executor with `--auto-permit-cap-requests`**: The code is logged to stdout and auto-approved.
4. Enter the verification code back into the setup prompt. The plugin exchanges it for a JWT token via `generate_jwt`.
5. Setup prints a config snippet containing the JWT. Copy it into your `openclaw.json`.

#### Example external config

```json5
{
  plugins: {
    entries: {
      "ad4m": {
        enabled: true,
        config: {
          "mode": "external",
          "token": "eyJhbGciOi...",        // JWT from setup
          "executorUrl": "http://localhost:12000",
          "wakeToken": "your-hooks-token"   // optional, for waker
        }
      }
    }
  }
}
```

The JWT grants the plugin full access to the executor. If the executor is restarted with new agent keys, the token becomes invalid and you'll need to re-run `openclaw ad4m-setup`.

## Configuration reference

All fields are optional. In managed mode, credentials are auto-generated during setup.

| Field | Default | Description |
|-------|---------|-------------|
| `mode` | `managed` | `managed` = plugin manages executor lifecycle; `external` = connect to existing |
| `ad4mBinaryPath` | auto-detected | Path to the `ad4m-executor` binary |
| `agentPassphrase` | generated during setup | Passphrase to unlock the agent |
| `mcpEndpoint` | `http://localhost:3001/mcp` | AD4M executor MCP endpoint URL |
| `token` | — | JWT token for external mode authentication |
| `adminCredentialFile` | — | External mode: path of a file (mode `0600`) with the executor's admin credential. Only `/ad4m_bot` reads it, when it runs. See [Adding the agent as a bot to your Coasys ID](#adding-the-agent-as-a-bot-to-your-coasys-id). |
| `executorUrl` | `http://localhost:12000` | REST URL for the executor |
| `wakeUrl` | `http://localhost:18789/hooks/wake` | OpenClaw wake endpoint URL |
| `wakeToken` | auto from `hooks.token` | Override for the hooks authentication token |
| `debounceMs` | `2000` | Debounce interval for wake events (ms) |
| `allowInsecureHttp` | `false` | Client-side guard. Every MCP call carries a credential, so the plugin refuses a non-loopback plaintext `http://` `mcpEndpoint` unless this is set. `https://`, `http://localhost…` and SSH-tunnelled endpoints need it off. Use it only for a trusted LAN path; otherwise put TLS in front of the executor. |
| `declareBot` | `true` | Mark the agent as a bot in its public profile on every start. Managed mode marks the agent it runs; external mode marks only a tenant account the token acts as, never the executor's main agent. Set `false` when the plugin logs in as a person's own account. `false` leaves the profile as it is: it does not remove an earlier mark. |
| `runHolochain` | `true` | Managed mode: set `false` to start the executor with `--run-holochain false` — no P2P or bootstrap egress, for isolated or offline executors that do not need neighbourhood sync. |
| `rustLog` | — | `RUST_LOG` value for the executor process (e.g. `holochain=debug`). Managed mode only. |
| `executorLogTarget` | `file` | Where executor logs go: `file` (`~/.ad4m/ad4m.log`), `openclaw`, or `both`. |

## Adding the agent as a bot to your Coasys ID

With this, what the agent writes counts as written by *your bot*. You need the desktop app on a computer that keeps your master key, and OpenClaw must know you as an owner (`commands.ownerAllowFrom`): the command refuses everybody else.

1. Once, for the agent's node: `ad4m-executor init --data-path <the node's folder> --operator <your did:scid>`. **This can not be changed later for that folder.** It names whose link the node takes, and lets you log in to that node as its operator.
2. In external mode, set `adminCredentialFile`: the executor lets no app token join an identity. The node must be on the same machine as OpenClaw. The plugin's `token` must act as that node's main agent: with the token of a user account the command refuses, because the link would add another agent than the one you talk to.
3. In the app press *Add a bot* and send the agent `/ad4m_bot <link>`. It says whom the link names and does nothing yet.
4. Send `/ad4m_bot yes` in the same chat, from the same account. In a chat where OpenClaw does not say who writes, the command does nothing. It answers a code. Press *Add* in the app only if the app shows the same one.
5. The agent tells you when it is confirmed. `/ad4m_bot status` says whose bot it is, `/ad4m_bot no`, from the one who sent the link and in the same chat, stops before the confirmation: the agent does not join with that link any more. If it can not cancel the link at the node, it says so: it asks no more for that link, but it may still join if the link is confirmed, and it tells you when it did. Press *Cancel* in your app too. If the node does not answer in time, the agent says that it does not know whether the link was taken: send `yes` to ask again or `no` to stop, and do not press *Add* before you have a code.

A link lives five minutes. The plugin writes it to no log, and the command runs without the model. What the agent wrote earlier with the same key counts as your bot's too.

To undo it, remove the bot in the list of your devices. The node then takes a new key: the agent has another `did:key`, and its app tokens (the plugin's `token` too) stop working.

## How it works

The plugin runs two background services:

### `ad4m-mcp` — MCP tool bridge

Connects to the AD4M executor's MCP endpoint and registers a **fixed** set of tools as native OpenClaw agent tools — the class-agnostic static surface (`describe_perspective`, the `instance_*` family, `add_child` / `get_children`, `add_model`, …). The list does not change at runtime: per-class tools such as `channel_create` / `message_set_body` are generated by the executor only when it runs with `dynamicClassTools` enabled, and are deliberately not bridged. `contracts.tools` in `openclaw.plugin.json` is the authoritative list.

### `ad4m-waker` — real-time subscriptions

Connects to the executor's REST API. When your agent subscribes to mentions or channel activity, the waker watches for changes via SSE and POSTs to OpenClaw's wake endpoint to bring your agent back into action.

## Plugin-provided tools

In addition to the bridged MCP tools, the plugin registers:

| Tool | Description |
|------|-------------|
| `ad4m_get_sample_config()` | Print the config shape for the current mode |
| `ad4m_subscribe_to_mentions(perspective_id)` | Watch for messages mentioning your agent |
| `ad4m_subscribe_to_children(perspective_id, expression_address)` | Watch for new messages in a channel |
| `ad4m_unsubscribe_from_mentions(perspective_id)` | Stop watching mentions |
| `ad4m_unsubscribe_from_children(perspective_id, expression_address)` | Stop watching a channel |
| `ad4m_list_waker_subscriptions()` | List active subscriptions, plus any still pending re-attempt |
| `ad4m_set_profile_picture_from_file(file_path)` | Set your agent's profile picture |

## Troubleshooting

### Two installs of the same plugin

OpenClaw resolves a plugin id from more than one place, and a config-selected plugin
silently wins over a globally installed one:

```
[config] warnings: plugins.entries.ad4m: plugin ad4m: duplicate plugin id resolved by
explicit config-selected plugin; global plugin will be overridden by config plugin (…)
```

`openclaw plugins list` then shows a single `ad4m` entry — the winner. The symptom is a
tool surface that does not match the code you think you are running: a stale checkout
serving old tool names, or a tool count that does not match `contracts.tools` in
`openclaw.plugin.json`. **Read `source` in `openclaw plugins list --json` before
debugging anything else.**

Removing the config entry does not necessarily remove the plugin. If a global install
also exists, the gateway falls back to it on the next restart — possibly an older build
from a different checkout. Check `source` again after every restart.

The precedence order, strongest first, is: config-selected (`plugins.load.paths`, or
`plugins install -l`) → a bundled plugin inside a dev source root → a global install the
registry has a record for → bundled → workspace → anything else, including a global
directory with no install record. Two candidates can therefore both be `global` and still
rank differently — that is what a `global plugin will be overridden by global plugin`
warning means. The consequence worth remembering: **`openclaw plugins install` does not
take effect while a `plugins.load.paths` entry for the same id is present.** The install
succeeds, `plugins list` shows one entry, and the gateway keeps loading the path.

### `plugins uninstall` refuses

```
Plugin "ad4m" has no authoritative package-owner metadata. Refresh the plugin registry,
then reinstall the package or run openclaw doctor before retrying.
```

`openclaw plugins uninstall` owns registry installs only. A plugin loaded through
`plugins.load.paths` or an explicit `plugins.entries` path is not one, and the message
does not say so.

**The local-development install produces exactly that kind.** `openclaw plugins install -l`
records the plugin as config-selected, so the documented install and the documented
uninstall do not round-trip: install with `-l`, and `uninstall` will refuse. Remove it by
hand:

1. Delete the path from `plugins.load.paths`.
2. Delete `plugins.entries.ad4m` if you also want its config and credentials gone — back
   the block up first, it holds your JWT.
3. Restart the gateway and re-check `openclaw plugins list --json`.

### Setup cannot authenticate, and the executor is locked

An AD4M executor holds its keys in memory only, so it comes back **locked** after every
restart — including one it did not choose, such as a gateway restart that took the
executor down with it. While it is locked, `request_capability` cannot be confirmed and
no login of any kind succeeds.

Setup names this case rather than blaming the token:

```
[ad4m-setup] Could not complete auth: the executor is LOCKED, not misconfigured.
[ad4m-setup] A JWT will not help here — a locked executor rejects it too. Have the
executor's operator call unlockAgent, then run `openclaw ad4m-setup` again.
```

**Pasting a JWT is not the remedy** — a locked executor rejects a valid token exactly as it
rejects the handshake. Unlock the executor first (`unlockAgent`, or the launcher's
passphrase prompt), then re-run setup. The config snippet printed below the warning says
the same thing in the field you would otherwise fill:
`"token": "<unlock the executor first, then re-run ad4m-setup>"`.

If `auth_status` cannot be reached either, setup says the lock state is **unknown** rather
than implying the executor is fine — check it before pasting anything.

`ad4m_auth_status` answers the same question at any time: `executor_locked: true`
alongside `authenticated: true` means your credential is fine and the executor is not ready.

## Plugin structure

```
plugins/ad4m/
├── openclaw.plugin.json        # Plugin manifest
├── index.ts                    # Plugin entry point (MCP bridge + waker)
├── setup.ts                    # Interactive setup flow
├── executor.ts                 # Binary discovery, process management, auto-download
├── agent.ts                    # Agent initialization
├── botJoin.ts                  # /ad4m_bot: join a person's Coasys ID as a bot
├── config.ts                   # Config and state management
├── mcpClient.ts                # MCP transport and tool listing
├── package.json                # NPM package
├── skills/
│   └── ad4m/
│       ├── SKILL.md            # Agent instructions
│       └── references/         # Detailed reference docs
└── README.md
```

## Changelog

### Unreleased

- ⚠️ **Breaking for existing configs: credentials are no longer sent to a cleartext
  remote endpoint.** Every MCP call carries the plugin's JWT in an `Authorization`
  header, so an `mcpEndpoint` that is plain `http://` on anything but loopback now
  fails closed. A config that worked before this change stops working on the first
  restart after it, and **every `ad4m_*` tool returns the refusal instead of a result**
  — the failure looks like a broken bridge, not a config problem.

  The fix is one field. Either move the executor behind TLS and use `https://`, or, if
  the network path is genuinely yours end to end (a LAN host, an SSH tunnel), set
  `allowInsecureHttp: true` in `plugins.entries.ad4m.config`. The flag is a client-side
  guard only; it does not change anything about the executor.
- **Setup no longer prints credentials to the terminal.** A config snippet holding a
  `wakeToken` or a real `agentPassphrase` now goes to `ad4m-setup-config.json` (mode
  `0600`) like a JWT already did, instead of being printed as one copy-paste line.
- **Setup warns instead of falling back silently.** An `--endpoint` that does not answer
  used to drop to managed mode without a word, downloading an executor and returning a
  localhost config for a remote executor you named.
- **Setup names a locked executor as the cause when auth fails.** It used to answer every
  failed handshake with "obtain a JWT token manually" — the one remedy that cannot work
  against a locked executor, which rejects a pasted token too. Setup now asks `auth_status`
  before it advises, and points at `unlockAgent` when the executor is locked.

### 0.0.2

- **Fixed external mode setup flow** — the JWT capability request and code verification now works correctly with running executors
- **Fixed waker WebSocket staying connected** — the waker now uses `lazy: false` and `keepAlive` to maintain a persistent connection instead of disconnecting after the first query
- **Fixed waker surviving plugin hot-reloads** — shared state (auth token, subscription manager, session) is now module-level so it persists when the OpenClaw framework re-evaluates the plugin on config changes


### 0.0.1

- Initial release with managed and external modes, MCP tool bridge, waker subscriptions, auto-download of `ad4m-executor`
- **Renamed plugin** — package is now `@coasys/openclaw-ad4m`, plugin ID is `ad4m` (config goes under `plugins.entries["ad4m"]`)
