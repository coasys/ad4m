# Web executor stubs

A stub is the wasm32 stand-in for a module the [web executor](README.md) does not run. `lib_wasm.rs` declares it at the crate root under the native module's name. A stub returns an error, or the native answer for an absent service. It does not panic. The message says what is not available in the web executor. `not_available` returns an `anyhow::Error` that holds a `NotAvailable` value. `LanguageError::RuntimeError` and `WsRpcError` carry the same text and are not that value, so a caller cannot downcast them to `NotAvailable`.

**Why:** Deno, Holochain, scryer-prolog and the AI stack do not build for wasm32. The native signatures stay, so the modules the web executor does compile call them unchanged.

**Parent:** [Web executor](README.md)

<details><summary>How it works</summary>

| Module | On wasm32 |
|---|---|
| `languages` | `capability`, `error`, `literal`, `mount_types` and `report` are the native files. `load_core_system_languages` returns `Ok(())`. There is no system language to load. `call_stats` returns an empty list. `is_language_loaded` returns false. `global_instance` returns the controller. `expression_create` and `get_expression` answer for the `literal` language — a URL codec, not a runtime: the stub shares `literal::literal_create_signed_expression` and `literal_decode` with native, and `get_expression` re-verifies the signature on every read (`check_signed_own`), overwriting `proof.valid` / `proof.invalid` as native does. Every other `LanguageController` call returns `LanguageError::RuntimeError`. The message says the language runtime is not available in the web executor. `install_language` and `language_by_address` wrap that error in `anyhow`. `Language` has an empty capability set: `has` is false, `commit` returns `None`, `sync` returns `Ok`. |
| `identity` | The signature check is real (`signature_holds`, then `verdict::judge`). There are no key logs. [Link verdicts](../../../perspectives/links/verdicts.md) states the rule. `service()` returns 503. `anchor_for` returns `None`. `admit_call` refuses every custody call. |
| `prolog_service` | `PrologService` has the native signatures. `PROLOG_MODE` is `Disabled`. Every query on the service returns the error `Prolog is not available in the web executor`. `ensure_perspective_pool` and `update_perspective_links` return the same error. `mark_dirty` does nothing. `has_perspective_pool` returns false. `_remove_perspective_pool` returns `Ok`. |
| `ai_service` | `AIService::global_instance` returns an error. No model server runs. |
| `ai_sessions` | `types` is the native file. `session_any` reads the database. No `ai.session*` method is registered. |
| `interpretation`, `agent_session` | Declared from `perspectives/mod.rs` by path. A run returns an error. |
| `holochain_service` | `load_core_languages` returns `LanguageError::RuntimeError`. The message is the text of `NotAvailable("Holochain")`. |
| `email_service` | Returns `not_available("email")`. |
| `runtime_service` | `notification_access` is the native file. There is no bootstrap seed. `get_direct_message_language` is empty. `get_trusted_agents` is the database list plus this agent's DID. |
| `mcp` | No MCP server. `shacl` is the native file. |
| `sfu` | Re-exports the native event payloads and `IceServerSetting`. No call is hosted. |
| `config_rpc` | The `ConfigChanged` payload only. `runtime.config` is not registered. |
| other RPC namespaces | `register_ws_handlers` is empty. A call answers 404. |

`entanglement_service` is the native module, not a stub.

The mount engine's drive side is native-only too: `perspective.mount`, `perspective.unmount` and `perspective.syncMount` answer 501 (`the mount engine is not available in the web executor`), while `perspective.mounts` answers what the store holds — the mount read and apply machinery is pure Rust and compiles ([Mounts](../../../perspectives/mounts.md)).

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/web/stubs/](../../../../rust-executor/src/web/stubs): one file per stub. [mod.rs](../../../../rust-executor/src/web/stubs/mod.rs): `NotAvailable`, `not_available`. [AGENTS.md](../../../../rust-executor/src/web/stubs/AGENTS.md): the file list.
- [rust-executor/src/web/stubs/identity.rs](../../../../rust-executor/src/web/stubs/identity.rs): `check_signed`, `check_signed_own`, `check_signed_import`, `anchor_for`, `service`.
- [rust-executor/src/web/prolog_service/mod.rs](../../../../rust-executor/src/web/prolog_service/mod.rs): `PrologService`, `PROLOG_MODE`.
- [rust-executor/src/api/mod_wasm.rs](../../../../rust-executor/src/api/mod_wasm.rs): which handler modules register methods.

</details>
