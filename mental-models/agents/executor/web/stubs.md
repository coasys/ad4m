# Web executor stubs

A stub is the wasm32 stand-in for a module the [web executor](README.md) does not run. `lib_wasm.rs` declares it at the crate root under the native module's name. A stub returns an error, or the native answer for an absent service. It does not panic. The message says what is not available in the web executor. `not_available` returns an `anyhow::Error` that holds a `NotAvailable` value. `LanguageError::RuntimeError` and `WsRpcError` carry the same text and are not that value, so a caller cannot downcast them to `NotAvailable`.

**Why:** Deno, Holochain, scryer-prolog and the AI stack do not build for wasm32. The native signatures stay, so the modules the web executor does compile call them unchanged.

**Parent:** [Web executor](README.md)

<details><summary>How it works</summary>

| Module | On wasm32 |
|---|---|
| `languages` | `capability`, `error`, `literal`, `byte_array`, `mount_types` and `report` are the native files. `call_stats` returns an empty list. `global_instance` returns the controller. A language the [web language host](languages.md) registered takes its calls through that channel. `language_by_ref` and `install_language` install by address through the host's install records; `load_core_system_languages` waits for the seed's system languages there. `is_language_loaded` and `language_by_address` answer for a registered language whose install is not running. `create_neighbourhood_with_context`, `get_neighbourhood` and `get_language_name` go through the seed's languages. Every other `LanguageController` call returns `LanguageError::RuntimeError` (the language runtime is not available in the web executor), `expression_interact` included — the host channel has no interact call. `Language` has the capability set the host reported: `has` answers for it, and a capability it lacks gets the native absent answer (`commit` returns `None`, `sync` returns `Ok`). `literal` is a URL codec, not a runtime: `expression_create` signs and encodes through the shared native path, and `get_expression` decodes and re-verifies the proof (`check_signed_own`), as native does on every read. |
| `identity` | Not a stub: `resolver`, `cache`, `backend`, `head` and `verdict` are the native files on wasm32. `prepare_link_signers` resolves each signer's key log through the agent language's `identityLog`/`identityKeyOwner` exports over the [web language host](languages.md); `judge` reads the key map as native. [Link verdicts](../../../perspectives/links/verdicts.md) states the rules. `identity_wasm.rs` stubs only what a tab does not run: `service()` returns 503, `anchor_for` returns `None`, `admit_call` refuses every custody call, inbox/rekey are inert. |
| `prolog_service` | `PrologService` has the native signatures. `PROLOG_MODE` is `Disabled`. Every query on the service returns the error `Prolog is not available in the web executor`. `ensure_perspective_pool` and `update_perspective_links` return the same error. `mark_dirty` does nothing. `has_perspective_pool` returns false. `_remove_perspective_pool` returns `Ok`. |
| `ai_service` | The native module, not a stub: the `ai.*` handlers run, and the providers reach their model servers with `fetch` from the Worker — the tab still runs no model itself. Its `local` (child-process model servers) and `harness` (tool-calling loop) submodules are the stubs (`web/stubs/ai_local.rs`, `web/stubs/ai_harness.rs`), so `ai.local*` stays unavailable and no interpretation or agent session runs. |
| `ai_sessions` | `types` is the native file. `session_any` reads the database. No `ai.session*` method is registered. |
| `interpretation`, `agent_session` | Declared from `perspectives/mod.rs` by path. A run returns an error. A perspective that declares auto-processors logs that once per boot, and its auto-processor tick stays idle. |
| `holochain_service` | `load_core_languages` returns `LanguageError::RuntimeError`. The message is the text of `NotAvailable("Holochain")`. |
| `runtime_service` | `notification_access` is the native file. There is no bootstrap seed. `get_direct_message_language` is empty. `get_trusted_agents` is the database list plus this agent's DID. |
| `mcp` | No MCP server. `shacl` is the native file. |
| `sfu` | Re-exports the native event payloads and `IceServerSetting`. No call is hosted. |
| `config_rpc` | The `ConfigChanged` payload only. `runtime.config` is not registered. |
| other RPC namespaces | A method the SDK knows that no module registered answers 501 "not supported in the web executor" (`unsupported_wasm.rs`: `ai.local*`, `ai.session*` and the rest); a name outside the SDK answers 404. |

`entanglement_service` is the native module, not a stub.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/web/stubs/](../../../../rust-executor/src/web/stubs): one file per stub. [mod.rs](../../../../rust-executor/src/web/stubs/mod.rs): `NotAvailable`, `not_available`. [AGENTS.md](../../../../rust-executor/src/web/stubs/AGENTS.md): the file list.
- [rust-executor/src/web/stubs/identity_wasm.rs](../../../../rust-executor/src/web/stubs/identity_wasm.rs): the service-level items of `identity` the tab does not run (`service`, `inbox`, `custody`, `rekey`). The verdict path is the native [identity/](../../../../rust-executor/src/identity/) module.
- [rust-executor/src/web/prolog_service/mod.rs](../../../../rust-executor/src/web/prolog_service/mod.rs): `PrologService`, `PROLOG_MODE`.
- [rust-executor/src/api/mod_wasm.rs](../../../../rust-executor/src/api/mod_wasm.rs): which handler modules register methods.

</details>
