# Rust client and CLI

`ad4m-client` (directory `rust-client/`) is the Rust client of the [RPC API](rpc-api.md). Its `Ad4mClient` has sub-clients (`agent`, `perspectives`, `neighbourhoods`, `languages`, `expressions`, `runtime`; no AI sub-client) over one `WsRpcClient`. The `cli/` crate builds two binaries on it: `ad4m`, the operator's command-line client, and `ad4m-executor`, which runs the executor itself (`init`, `run`, `config print`, `log`, `dev`, `claim`, `link-code`, `rekey`, `local-ai install`).

**Why:** Operators of headless executors need a shell tool. Literal URLs live in `ad4m-literal`, which this client re-exports as `literal` ([Literal expressions](../../languages/expressions/literals.md)). The executor binary lives in the CLI crate, so one release ships both.

**Parent:** [Executor interfaces](README.md)

<details><summary>How it works</summary>

`ad4m <domain> <command>` (domains: `agent`, `languages`, `perspectives`, `neighbourhoods`, `runtime`, `expression`, `log`) picks its token in this order:

1. With `--admin-credential`, the CLI uses it as the token (operator).
2. `--no-capability`, `log`, `agent lock`, `agent unlock` and `agent generate` send no token.
3. Otherwise `startup::get_cap_token` reads `~/.ad4m-cli/cap_token` and tests it with a call that lists perspectives.
4. If that fails, the CLI runs the capability-request flow of [App grants](../access/app-grants.md) as app "AD4M cli" with the full capability `{*, [*], [*]}`. It reads the code from the terminal and stores the JWT.

`ad4m-executor`:

| Command | Does |
|---|---|
| `init [--data-path] [--network-bootstrap-seed] [--operator <did:scid>] [--reset]` | prepares the data directory and seed; `--operator` records the operator ([Person identity](../identity/person-identity/README.md)); `--reset` empties the folder first under its lock (the reset conditions live in [Executor data](../executor/data.md)) and drops the `ad4m` CLI's saved login files, so the next `run` starts with no agent |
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
- [cli/src/ad4m.rs](../../../cli/src/ad4m.rs): the `ad4m` binary.
- [cli/src/startup.rs](../../../cli/src/startup.rs): `get_cap_token`, `data_path`, `clear_login_state` (the `ad4m` side of `init --reset`).
- [cli/src/unyt.rs](../../../cli/src/unyt.rs): the Unyt host session (`session_path`, `AD4M_HOSTING_SESSION`) and its provision caches (`remove_saved_session`).
- [cli/src/ad4m_executor.rs](../../../cli/src/ad4m_executor.rs), [cli/src/run_config.rs](../../../cli/src/run_config.rs): the `ad4m-executor` binary.
- [cli/src/identity.rs](../../../cli/src/identity.rs): `init_with_operator`, `claim`, `link_code`, `rekey`, `admin_credential`.
- [docs-src/pages/developer-guides/cli.mdx](../../../docs-src/pages/developer-guides/cli.mdx).

</details>
