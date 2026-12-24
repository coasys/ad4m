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
| `identity.rs` | `types`, `verdict`; `check_signed*` verify for real (see below) | `service()` always 503, no `did:scid`, no anchor, no key map |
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
  - `identity::check_signed*` do real work (they verify the signature) and so
    return verdicts, not an "absent" answer.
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
    carried never survives. With no key log here a good signature from any
    author is `cantCheck`, so the flags admit `Valid` verdicts only. A
    registered language's `get_expression` goes through the host channel, and
    its answer's flags are recomputed the same way — with `signature_holds`,
    the strongest check left without a key map (a revoked signer's real
    signature still reads valid); an unregistered one is refused.

## Link verdicts on wasm32 (`identity.rs`)

Every signer's log is `SignerLog::Unknown` (the tab holds no key map):

| Link | Verdict |
|---|---|
| bad, empty or non-hex signature; author not a `did:key` | `invalid:badSignature` (as native) |
| good signature, no anchor, signed by one of this executor's agents in the write call (`check_signed_own`) | `valid`, `person: None` |
| good signature, no anchor, any other signer or path (`check_signed`, `_entered`, `_import`, an `addLinkExpression` or import of a link signed elsewhere) | `cantCheck`, as native import judges a signer whose log it does not hold |
| good signature, with anchor | `cantCheck`, permanently |

**Merge condition for the language work:** revocation is not enforced in the tab. A link
from another signer never counts (`cantCheck`), anchored links never count, and a link the
tab's own agent signs counts with no revocation check. Before a neighbourhood syncs into a web
executor, fetch signer logs from the identity store, so that peers' links can count.
- A copied helper says which native function it copies; keep the two the same.

Check: `bash scripts/web-executor/check.sh` (from the repo root).
