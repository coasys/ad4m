# Rust client and CLI

`ad4m-client` (directory `rust-client/`) is the Rust client of the [RPC API](rpc-api.md). Its `Ad4mClient` has sub-clients (`agent`, `perspectives`, `neighbourhoods`, `languages`, `expressions`, `runtime`; no AI sub-client) over one `WsRpcClient`. The `cli/` crate builds two binaries on it: `ad4m`, the operator's command-line client, and `ad4m-executor`, which runs the executor itself (`init`, `run`, `config print`, `log`, `dev`, `claim`, `link-code`, `rekey`, `local-ai install`).

**Why:** Operators of headless executors need a shell tool. Literal URLs live in `ad4m-literal`, which this client re-exports as `literal` ([Literal expressions](../../languages/expressions/literals.md)). The executor binary lives in the CLI crate, so one release ships both.

**Parent:** [Executor interfaces](README.md)

<details><summary>How it works</summary>

`ad4m login <url>` stores one token per executor URL + seed hash (the universe) for the app "AD4M cli", in `sessions.json` under the package version (`TokenStore` in [connect.rs](../../../rust-client/src/connect.rs)). A token key without a seed hash (`url|app`, written by an older client) belongs to no universe: it is ignored, never read and never moved. A missing `sessions.json` is filled from `tokens.json` on the next write — its remembered URLs fold in, its tokens are dropped — and `tokens.json` stays as it was. `--email` and `--admin-credential` cannot be combined. `--admin-credential` checks the credential with `agent.status` and stores it; that dial waits at most 10 seconds. Otherwise `Ad4mConnect` runs the capability request or, on a multi-user executor, the email sign-in. An explicit email is not the anonymous operator session. A token minted on an executor that will not report its universe is not stored: `login` then fails, saying so, instead of printing "Logged in". At the email-code prompt, `resend` asks for a new code; a cooldown refusal leaves the current code in place and shows the executor's message.

A plaintext executor that is not on loopback is refused before a credential is sent, unless `--allow-insecure-remote` is set. `ad4m log` reads `ad4m.log` in the executor's data folder (`~/.ad4m`; `~/.ad4m-staging` or `~/.ad4m-dev` for a CLI of another universe) and does not open a socket. The CLI's own folders (`~/.ad4m-cli`, `~/.ad4m-publish`, the token folder `ad4m-connect`) take the same `-staging` / `-dev` suffix.

Other commands (`agent`, `languages`, `perspectives`, `neighbourhoods`, `runtime`, `expression`) use the token in this order:

1. With `--admin-credential`, the CLI uses it as the token (operator).
2. `--no-capability` sends no token.
3. Otherwise the command sends the token stored for that URL under the seed the executor reports now: an anonymous `runtime.info` reads it before the stored key is looked up, so a URL that moved to another universe sends none. `agent lock`, `agent unlock` and `agent generate` send it when one is stored, and send none when it is not. Any other command on loopback sends none when nothing is stored. A remote command with nothing stored stops and tells the operator to run `ad4m login`.

`ad4m unyt` commands that open an executor do not use that stored token. `status`, `agent-key`, `request-proof`, and `pow-status` stop before the token is read unless `--admin-credential` or `--no-capability` is set. `join`, `reset`, `pow-start`, and `pow-cancel` require `--admin-credential`; `reset` then deletes the host account and local session, and its flow is in [Billing and hosting](../executor/services/billing-and-hosting.md). `pow-start` fetches the index's challenge unless `--challenge`/`--challenge-file` gives one; `pow-status --watch` and `pow-start --wait` poll a running solve to its end; `join` and `request-proof` run that flow themselves when the index demands a proof of work and send the solved proof with the request. `host-signup`, `verify-email`, `login`, and `delete-host` talk only to the hosting index.

`ad4m-executor`:

| Command | Does |
|---|---|
| `init [--data-path] [--bootstrap-seed] [--operator <did:scid>] [--reset]` | prepares the data directory and seed; `--operator` records the operator ([Person identity](../identity/person-identity/README.md)); `--reset` empties the folder first under its lock (the reset conditions live in [Executor data](../executor/data.md)) and drops the `ad4m` CLI login for the port in that folder's `executor-port` (every loopback host, this version and older same-minor copies). A missing `sessions.json` is filled from `tokens.json`, those loopback entries are removed from the new file, and `tokens.json` is left as it was — except its seed-less `url|app` tokens, which belong to no universe and are never carried. An existing `sessions.json` is not filled from `tokens.json`. The legacy capability-token file and the Unyt host session are removed too. A folder with no `executor-port` file does not clear a port's tokens. The next `run` starts with no agent |
| `run [flags]` | merges config file, `AD4M_*` and flags ([Executor config](../executor/config.md)), calls `rust_executor::run`, optionally `unlock_agent_at_startup`, then `exit_when_api_fails` |
| `config print` | prints the merged config with secrets redacted |
| `claim <offer> [--hint] [--no-wait]` | with the admin credential, claims an identity's offer (`identity.claimOffer`), prints the match code and waits for the confirmation (`identity.joinStatus`) |
| `link-code` | with the admin credential, on a loopback address only: shows a device string, claims the offer a holder sends, asks the person to accept a held claim, and waits for the holder to confirm ([Joining](../identity/person-identity/joining.md)) |
| `rekey` | with the admin credential, on a loopback address only: gives the executor a new main wallet key (`identity.rekey`) |
| `local-ai install --store --state [--device] [--services]` | downloads the local AI runtimes and models without a running executor |

</details>

<details><summary>Where in the code</summary>

- [rust-client/src/lib.rs](../../../rust-client/src/lib.rs): `Ad4mClient`, and `pub use ad4m_literal as literal`.
- [rust-client/src/ws_rpc.rs](../../../rust-client/src/ws_rpc.rs): `WsRpcClient` (tokio-tungstenite, `{ id, type, params }`).
- [rust-client/src/agent.rs](../../../rust-client/src/agent.rs): `request_capability`, `retrieve_capability` (RPC `agent.generateJwt`) and the agent calls.
- [rust-client/src/connect.rs](../../../rust-client/src/connect.rs): `Ad4mConnect`, `TokenStore`, `refuse_insecure_remote`.
- [cli/src/ad4m.rs](../../../cli/src/ad4m.rs): the `ad4m` binary.
- [cli/src/login.rs](../../../cli/src/login.rs): `login`, `credential_transport`, `stored_token`, `verified_token`.
- [cli/src/startup.rs](../../../cli/src/startup.rs): `data_path`, `clear_login_state`, `reset_executor_port` (the `ad4m` side of `init --reset`).
- [cli/src/unyt.rs](../../../cli/src/unyt.rs): the Unyt host session (`session_path`, `AD4M_HOSTING_SESSION`) and its provision caches (`remove_saved_session`).
- [cli/src/ad4m_executor.rs](../../../cli/src/ad4m_executor.rs), [cli/src/run_config.rs](../../../cli/src/run_config.rs): the `ad4m-executor` binary.
- [cli/src/identity.rs](../../../cli/src/identity.rs): `init_with_operator`, `claim`, `link_code`, `rekey`, `admin_credential`.
- [docs-src/pages/developer-guides/cli.mdx](../../../docs-src/pages/developer-guides/cli.mdx).

</details>
