# web/stubs/ — agent guide

The modules the web executor (wasm32) does not run, as hand-written stubs. `lib_wasm.rs`
declares each by path at the crate root (`crate::languages`, `crate::ai_sessions`, ...), so
ring 2 compiles unchanged. `perspectives/mod.rs` declares `interpretation.rs` and
`agent_session.rs` the same way, next to S7's native-only gates.

| File | Real (native file by `#[path]`) | Stubbed |
|---|---|---|
| `languages/` | `capability`, `error`, `literal`, `byte_array`, `report` | `LanguageController` (a language the host registered takes calls through `crate::language_host`; `language_by_ref`, `install_language` and the system-language wait delegate to `language_host::install`'s records; `get_agent_language` answers the seed's `agentLanguage` pin; `expression_create` / `get_expression` answer for `literal`, see the rule exception; the rest keeps `NotAvailable`/`NotFound`), `Language` (the host-reported capability set: `has()` as native, the native absent answer for the rest) |
| `ai_service/` | all of it (the real module compiles: the `ai.*` RPCs, the OpenAI-compatible providers over `fetch`, the utterance feed) — declared in `lib_wasm.rs`, not here | `ai_harness.rs`: the tool-calling loop (`interpretation`/`agent_session` never run, so only the `CreditGate` ring 2 names is here). `ai_local.rs`: `local/` (child processes, model files — a tab runs no model server); every `local::` item the shared files name answers as native does when nothing is installed. Both declared by `#[path]` inside `ai_service/mod.rs` |
| `ai_sessions.rs` | `types` | `ai_session_store()` (a database lookup, as native) |
| `identity_wasm.rs` | — | `identity` itself is real on wasm32 (see below); the stub covers only the service-level items ring 2 names: `service()` 503s (no identity service — rekey, inbox, custody, claims), `anchor_for`/`check`/`settings` the native absent answer, `fork`/`verified_profiles_of` the same |
| `runtime_service.rs` | `notification_access` | `RuntimeService` without a seed |
| `holochain_service.rs`, `email_service.rs` | — | errors |
| `sfu.rs`, `config_rpc.rs` | `sfu/types.rs` | payload types only |
| `mcp.rs` | `shacl` | — |
| `interpretation.rs`, `agent_session.rs` | `interpretation/types.rs` | every run and overlay call an error; two pure helpers copied |
| `mod.rs` | — | `NotAvailable` and `not_available()` (an `anyhow::Error` that holds that value) |

Rules:
- Only the items ring 2 names. Add an item when the wasm32 check asks for it, not before.
- Same signatures as native. A stub returns an error or the native "absent" answer; it never
  panics (no `unimplemented!`, `todo!`, `unwrap`). The message is the text of `NotAvailable`
  ("... is not available in the web executor"). Language and Holochain put that text in
  `LanguageError::RuntimeError`. Identity returns a `WsRpcError` with that text. A caller
  cannot downcast those to `NotAvailable`. `not_available()` is the `anyhow::Error` that
  holds one.
  Exceptions — work the native path does in pure Rust, without the runtime being
  stubbed, so an "absent" answer would invent behaviour native never had:
  - `LanguageController::expression_create` and `get_expression` for the literal
    language: `literal` is a URL codec, not a language runtime, and the signature
    is `crate::agent`'s (ring 2). The signed envelope is the stored value itself —
    a model property with `resolveLanguage:"literal"` has no other form to store,
    so a refusal breaks `resolve_property_value` outright. The stub shares
    `literal::literal_create_signed_expression` and `literal_decode` with native
    rather than copying or refusing them. `get_expression` also re-verifies the
    decoded envelope on every read, as native `verify_expression_proof` does,
    through `check_signed_own` — the stub's one check under which a signature
    counts without a key map — and overwrites `proof.valid` / `proof.invalid`,
    so a marker the URL carried never survives. Every other language address is
    refused.

## `identity` on wasm32

The identity module is not a stub: `resolver`, `cache` (`KelCache` on
`SqliteChainStore`), `backend`, `head`, `verdict` and `types` compile for wasm32 and run
the native code. `IdentityBackend` calls the agent language's `identityLog` /
`identityKeyOwner` exports over the host channel (`crate::language_host::call_answer` —
the agent language is the seed's `agentLanguage` pin), `prepare_link_signers` fills the
key map before a write's links are judged, and `check_signed*` are the native functions.
The store's trust comes from the seed's `identityStore` (`IdentitySettings::from_config`
reads it on either target); heads verify against `identityStore.keys` as on native. What
is cfg'd out is only what has no meaning in a tab: `src_fetch`/the DID-document `resolve`
family (no reqwest DNS), `service`/`key_login`/`inbox`/`claim`/`rekey`/`custody` (no
identity service behind `identity.*`), `unlink`/`resume_pending_unlinks`, the script-call
machinery of `call_export` (the host serves flat exports by name, never scripts) and the
in-flight `Envelope` writer. One wire difference the decode must preserve: the host's
`{ok, undefined}` reply keeps `undefined` apart from `null` — `identityLog` answering
`undefined` is `Refused` (an error), while `null` is "no log" (`NoLog`), exactly as
`read_answer` judges it natively.

Check: `bash scripts/web-executor/check.sh` (from the repo root).
