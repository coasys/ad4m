# Rust client and CLI

`ad4m-client` (directory `rust-client/`) is the Rust client of the [RPC API](rpc-api.md). Its `Ad4mClient` has sub-clients (`agent`, `perspectives`, `neighbourhoods`, `languages`, `expressions`, `runtime`; no AI sub-client) over one `WsRpcClient`. The `cli/` crate builds two binaries on it: `ad4m`, the operator's command-line client, and `ad4m-executor`, which runs the executor itself (`init`, `run`, `config print`, `log`, `dev`, `claim`, `link-code`, `rekey`, `local-ai install`).

**Why:** Operators of headless executors need a shell tool. Literal URLs live in `ad4m-literal`, which this client re-exports as `literal` ([Literal expressions](../../languages/expressions/literals.md)). The executor binary lives in the CLI crate, so one release ships both.

**Parent:** [Executor interfaces](README.md)

<details><summary>How it works</summary>

`ad4m login <url>` stores one token per executor URL for the app "AD4M cli", in `sessions.json` under the package version (`TokenStore` in [connect.rs](../../../rust-client/src/connect.rs)). A missing `sessions.json` is filled from `tokens.json` on the next write, and `tokens.json` stays as it was. `--email` and `--admin-credential` cannot be combined. `--admin-credential` checks the credential with `agent.status` and stores it; that dial waits at most 10 seconds. Otherwise `Ad4mConnect` runs the capability request or, on a multi-user executor, the email sign-in. An explicit email is not the anonymous operator session. At the email-code prompt, `resend` asks for a new code; a cooldown refusal leaves the current code in place and shows the executor's message.

A plaintext executor that is not on loopback is refused before a credential is sent, unless `--allow-insecure-remote` is set. `ad4m log` reads `ad4m.log` in the executor's data folder (`~/.ad4m`; `~/.ad4m-staging` or `~/.ad4m-dev` for a CLI of another network) and does not open a socket. The CLI's own folders (`~/.ad4m-cli`, `~/.ad4m-publish`, the token folder `ad4m-connect`) take the same `-staging` / `-dev` suffix.

Other commands (`agent`, `languages`, `perspectives`, `neighbourhoods`, `runtime`, `expression`) use the token in this order:

1. `--admin-credential` is the operator token, and so are `AD4M_ADMIN_CREDENTIAL` and the file `AD4M_ADMIN_CREDENTIAL_FILE` names where the command may inherit them (`login`, `logout`, `log`, `--no-capability` and index-only `unyt` commands never do).
2. `--no-capability`, `log`, `logout` and `login` send no token.
3. On a literal loopback executor URL (`localhost`, 127.0.0.0/8, `::1`; the host is never resolved): an empty `user.currentSession` probe that finds open mode (`--insecure-no-admin-credential`) sends no token; otherwise the credential `run` saved in `<data-folder>/admin-credential` is the token. Neither ever applies to a remote URL.
4. `agent lock`, `agent unlock` and `agent generate` send the token `login` stored when there is one, none otherwise.
5. Otherwise the token `ad4m login` stored for that executor URL; loopback without one sends no token, remote the command answers `Run ad4m login <url>`.

`ad4m unyt` commands that open an executor do not use that stored token. `status`, `agent-key`, and `request-proof` stop before the token is read unless `--admin-credential` or `--no-capability` is set. `join` and `reset` require `--admin-credential`; `reset` then deletes the host account and local session, and its flow is in [Billing and hosting](../executor/services/billing-and-hosting.md). `host-signup`, `verify-email`, `login`, and `delete-host` talk only to the hosting index.


`ad4m-executor` (`claim`, `link-code` and `rekey` resolve the admin credential as `ad4m` does: flag or `AD4M_ADMIN_CREDENTIAL`, then `AD4M_ADMIN_CREDENTIAL_FILE`, then `<data-folder>/admin-credential` on a literal loopback executor URL only):

| Command | Does |
|---|---|
| `init [--data-path] [--network-bootstrap-seed] [--operator <did:scid>] [--reset]` | prepares the data directory and seed; `--operator` records the operator ([Person identity](../identity/person-identity/README.md)); `--reset` empties the folder first under its lock (the reset conditions live in [Executor data](../executor/data.md)) and drops the `ad4m` CLI login for the port in that folder's `executor-port` (every loopback host, this version and older same-minor copies). A missing `sessions.json` is filled from `tokens.json`, those loopback entries are removed from the new file, and `tokens.json` is left as it was. An existing `sessions.json` is not filled from `tokens.json`. The legacy capability-token file and the Unyt host session are removed too. A folder with no `executor-port` file does not clear a port's tokens. The next `run` starts with no agent |
| `run [flags]` | merges config file, `AD4M_*` and flags ([Executor config](../executor/config.md)), reuses or generates the saved admin credential, calls `rust_executor::run`, optionally `unlock_agent_at_startup`, then `exit_when_api_fails` |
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
- [cli/src/login.rs](../../../cli/src/login.rs): `login`, `credential_transport`, `stored_token`.
- [cli/src/startup.rs](../../../cli/src/startup.rs): `data_path`, `clear_login_state`, `reset_executor_port` (the `ad4m` side of `init --reset`).
- [cli/src/unyt.rs](../../../cli/src/unyt.rs): the Unyt host session (`session_path`, `AD4M_HOSTING_SESSION`) and its provision caches (`remove_saved_session`).
- [cli/src/ad4m_executor.rs](../../../cli/src/ad4m_executor.rs), [cli/src/run_config.rs](../../../cli/src/run_config.rs): the `ad4m-executor` binary.
- [cli/src/identity.rs](../../../cli/src/identity.rs): `init_with_operator`, `claim`, `link_code`, `rekey`, `admin_credential`.
- [cli/src/local_admin.rs](../../../cli/src/local_admin.rs): `bootstrap` (reuse or generate `<data-folder>/admin-credential`), `client_credential`, `open_loopback`, `is_loopback_url`.
- [docs-src/pages/developer-guides/cli.mdx](../../../docs-src/pages/developer-guides/cli.mdx).

</details>
