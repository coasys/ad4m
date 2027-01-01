# Executor config

`Ad4mConfig` is the one struct that `run()` reads. `ad4m-executor run` builds it from a JSON config file (`--config` / `AD4M_CONFIG`), then applies `AD4M_*` environment variables and flags on top. The executor's own secrets never sit in the file. The inline credentials are a TURN relay's, in `sfu_ice_servers`: a fixed `credential`, which `sfu.getConfig` hands to every member, or the relay's shared `secret` ([SFU](services/sfu.md) mints from it). Neither is a secret of the executor's own. Without the key, the seed's relay-login service grants the relay login. A shape error in that key names the key, never its value. `ExecutorSecrets` (admin credential, unlock passphrase) come from `AD4M_*_FILE` paths or environment variables, and a `--admin-credential` flag beats both. The launcher maps its own state through the same file type.

**Why:** A headless executor and the launcher must give every key the same meaning, so one mapping (`ExecutorConfigFile::to_ad4m_config`) serves both. Unknown keys and inline executor secrets fail the parse. A typo or a pasted secret therefore stops the start; it is not ignored.

**Parent:** [Executor](README.md)

<details><summary>How it works</summary>

```
config file (JSON) ─┐
AD4M_* env, flags ──┴─ cli/src/run_config.rs merges ─► ExecutorConfigFile ─┐
launcher state ─ LauncherState::executor_config ─► ExecutorConfigFile ─────┼─ to_ad4m_config ─► Ad4mConfig ─► config.prepare() ─► run()
AD4M_*_FILE, AD4M_ADMIN_CREDENTIAL ─┬► ExecutorSecrets ───────────────────────┘
--admin-credential ─────────────────┘
```

Settings that decide who the operator is and who can connect:

| Setting | Default | Effect |
|---|---|---|
| `admin_credential` (`--admin-credential`, else `AD4M_ADMIN_CREDENTIAL[_FILE]`) | none: `run` refuses to start | the operator's token |
| `insecure_no_admin_credential` | `false` | tests only: no token on a loopback listener is the operator |
| `localhost` | `true` | RPC listener on `127.0.0.1`; `false` binds `0.0.0.0` |
| `public_origins` (`--public-origin`, `AD4M_PUBLIC_ORIGINS`) | none | the origins that a key login may name; without them, the executor's own loopback origins, and none on a network listener ([Key login](../identity/key-login.md)) |
| `tls` (file: `multi_user_config.tls_config`) | none | HTTPS/WSS on `0.0.0.0:tls_port`; the cleartext listener moves to loopback |
| `enable_multi_user` (file: `multi_user_config.enabled`) | `false` | managed agents: sign-up and login; see below |
| `custody_channel` (`--custody-channel` or `AD4M_CUSTODY_CHANNEL`; no config-file key) | `false` | serve the [custody channel](../identity/person-identity/client-flows/custody-channel.md) to the desktop app's custody service; needs the custody credential as the first line of stdin; allowed with multi-user mode: it serves the owner's main agent only, never a tenant |
| `auto_permit_cap_requests` | `true` for `ad4m-executor run` without a config file, else `false` | approve every app capability request for the main agent without the operator |
| `enable_mcp` (file: `mcp_enabled`), `mcp_port` | `false`, `3001` | MCP server |
| `port` | `12000` | RPC port |
| `wallet_backend`, `db_backend` (only the environment variables `WALLET_BACKEND`, `DB_BACKEND`, read in `prepare()`; no file key or flag) | local | `shared` for hosted mode |
| `internal_api_token` (only the environment variable `INTERNAL_API_TOKEN`) | none | executor → hosting service; in hosted mode it must differ from `admin_credential` |

The multi-user flag lives in a `settings` row of SQLite. `run()` sets it when `enable_multi_user` is true; `user.setMultiUserEnabled` changes it at runtime. A restart with `enable_multi_user` off leaves the row as it is ([lib.rs](../../../rust-executor/src/lib.rs)).

Other defaults from `Ad4mConfig::prepare`: `app_data_path = ~/.ad4m` (`~/.ad4m-staging` for a staging build, `~/.ad4m-dev` for a development build), `run_holochain = true`, `run_dapp_server = true`, Holochain bootstrap and proxy at `bootstrap.ad4m.dev`.

`log_dir` (`--log-dir`, `AD4M_LOG_DIR`) sends the log to files in that folder; without it the executor logs to stdout. A run starts a new `executor-0.log`, and a file that reaches 50 MiB (`MAX_FILE_BYTES`) rotates: each file moves one index up, and the five newest (`executor-0.log` to `executor-4.log`) stay. The size is where a file rotates, not a cap: while a rotation fails the file grows past it, and one longer line goes whole into one file. The names `executor-0.log` to `executor-4.log` and `executor-new.log` belong to the executor, which replaces or removes a file under them whoever wrote it; other names stay. `runtime.logTail` (operator only) returns the newest lines across the kept files, at most 2000; without `log_dir` it answers `no-log-file` ([log_files.rs](../../../rust-executor/src/log_files.rs), [LOGGING.md](../../../rust-executor/LOGGING.md)).

`ad4m-executor config print` prints the merged result with secrets redacted. At runtime the operator reads the config file with `runtime.config` and writes it with `runtime.setConfig`; a key that a flag or an environment variable pins is refused, and without `--config` nothing is written.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/config.rs](../../../rust-executor/src/config.rs): `Ad4mConfig`, `prepare`, `check_admin_credential`, `signing_key_name`, `redacted_json`, `DEFAULT_PORT`, `get_global_config`, `auto_permit_cap_requests`.
- [rust-executor/src/config_file.rs](../../../rust-executor/src/config_file.rs): `ExecutorConfigFile`, `ExecutorSecrets` (`from_env`, with `AD4M_UNLOCK_PASSPHRASE_FILE`), `MultiUserSettings`, `TlsSettings`, `to_ad4m_config`, `INLINE_SECRETS`.
- [cli/src/run_config.rs](../../../cli/src/run_config.rs): `RunArgs`, the flag/env/file merge.
- [rust-executor/src/config_rpc.rs](../../../rust-executor/src/config_rpc.rs): `runtime_config`, `set_config`; [api/config_ws.rs](../../../rust-executor/src/api/config_ws.rs): the two RPC methods.
- [ui/src-tauri/src/app_state.rs](../../../ui/src-tauri/src/app_state.rs): the launcher's `launcher-state.json` and its mapping to `ExecutorConfigFile`.
- [docs-src/pages/developer-guides/executor-config.mdx](../../../docs-src/pages/developer-guides/executor-config.mdx): every key, with flags and variables.

</details>
