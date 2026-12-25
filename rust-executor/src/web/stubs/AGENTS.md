# web/stubs/ — agent guide

The modules the web executor (wasm32) does not run, as hand-written stubs. `lib_wasm.rs`
declares each by path at the crate root (`crate::languages`, `crate::ai_sessions`, ...), so
ring 2 compiles unchanged. `perspectives/mod.rs` declares `interpretation.rs` and
`agent_session.rs` the same way, next to S7's native-only gates.

| File | Real (native file by `#[path]`) | Stubbed |
|---|---|---|
| `languages/` | `capability`, `error`, `literal`, `byte_array`, `mount_types`, `report` | `LanguageController` (a language the host registered takes calls through `crate::language_host`; `language_by_ref`, `install_language` and the system-language wait delegate to `language_host::install`'s records; `get_agent_language` answers the seed's `agentLanguage` pin; `expression_create` / `get_expression` answer for `literal`, see the rule exception; `expression_interact` stays `NotAvailable` — the host channel has no interact call; the rest keeps `NotAvailable`/`NotFound`), `Language` (the host-reported capability set: `has()` as native, the native absent answer for the rest) |
| `ai_service/` | all of it (the real module compiles: the `ai.*` RPCs, the OpenAI-compatible providers over `fetch`, the utterance feed) — declared in `lib_wasm.rs`, not here | `ai_harness.rs`: the tool-calling loop (`interpretation`/`agent_session` never run, so only the `CreditGate` ring 2 names is here). `ai_local.rs`: `local/` (child processes, model files — a tab runs no model server); every `local::` item the shared files name answers as native does when nothing is installed. Both declared by `#[path]` inside `ai_service/mod.rs` |
| `ai_sessions.rs` | `types` | `ai_session_store()` (a database lookup, as native) |
| `identity_wasm.rs` | all of `identity/` (the real module compiles: `resolver`, `cache`, `backend`, `head`, `verdict`, `types`, `device` — the device key derivations `status` needs: `device_key`, `multikey_of`, `enc_key_of`; a signer's key log is resolved through the agent language's `identityLog`/`identityKeyOwner` exports on the [web language host](../languages/mod.rs) channel, and `judge` reads the key map as native) — declared by path inside `identity/mod.rs` | `service` (the `identity.*` API beyond `status` — always the native "not started" answer; `identity.status` alone is served, through `identity_ws_wasm.rs` over `STARTED`), `inbox`, `custody`, `rekey`, key login, `src` resolution |
| `runtime_service.rs` | `notification_access` | `RuntimeService` without a seed |
| `holochain_service.rs` | — | errors |
| `sfu.rs`, `config_rpc.rs` | `sfu/types.rs` | payload types only |
| `hosting.rs` | `hosting/types.rs` | `tenants::admit_call` admits every call (no tenants); `meter::count_ai_run` counts nothing (no tenants) |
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
  - `identity::check_signed*` and `verdict::judge` do real work (they verify the
    signature and judge it against the signer's resolved log) and so return
    verdicts, not an "absent" answer.
  - `identity.status` answers for real (`identity/mod.rs::status` over the link
    path's `STARTED`: the device keys from the wallet, the binding from
    `identity_agents`, the key record, head, forks and store position from the
    cache), so apps that read it (We's selfAcrossDevices) get the same shape as
    native, not a refusal.
  - `LanguageController::expression_create` and `get_expression` for the literal
    language: `literal` is a URL codec, not a language runtime, and the signature
    is `crate::agent`'s (ring 2). The signed envelope is the stored value itself —
    a model property with `resolveLanguage:"literal"` has no other form to store,
    so a refusal breaks `resolve_property_value` outright. The stub shares
    `literal::literal_create_signed_expression` and `literal_decode` with native
    rather than copying or refusing them. `get_expression` also re-verifies the
    decoded envelope on every read, as native `verify_expression_proof` does,
    through `check_signed` — the non-own check: the envelope came from the
    caller, not from this read, so a local key earns no own-write exception —
    and overwrites `proof.valid` / `proof.invalid`, so a marker the URL
    carried never survives. The flags admit `Valid` verdicts only. A
    registered language's `get_expression` goes through the host channel, and
    its answer's flags are recomputed the same way — the signer's log is
    prepared into the key map (`service().resolver.prepare`, the agent
    language's `identityKeyOwner`/`identityLog`), then `signatures::verify`
    judges it through `check_signed`, so a revoked signer's real signature
    reads invalid. A `did:scid` author verifies only through `verify_expression`
    on its `proof.record`, admitted on the agent language alone — native's
    `honours_record`; an unregistered one is refused.

## Link verdicts on wasm32 (`identity_wasm.rs`)

The real `identity` module compiles on wasm32: `prepare_link_signers` resolves each
signer's key log through the agent language's `identityLog`/`identityKeyOwner` exports over
the web language host channel (`AgentLanguageBackend` in `identity/backend.rs`), the cache
holds the logs the seed's `identityStore` trusts, and `verdict::judge` reads the key map as
on native. Booted without a seed's `identityStore` there is no store to trust, so no log
speaks for anyone and every signer resolves to `NoLog`.
- A copied helper says which native function it copies; keep the two the same.

Check: `bash scripts/web-executor/check.sh` (from the repo root).
