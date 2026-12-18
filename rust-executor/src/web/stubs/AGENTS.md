# web/stubs/ — agent guide

The modules the web executor (wasm32) does not run, as hand-written stubs. `lib_wasm.rs`
declares each by path at the crate root (`crate::languages`, `crate::ai_service`, ...), so
ring 2 compiles unchanged. `perspectives/mod.rs` declares `interpretation.rs` and
`agent_session.rs` the same way, next to S7's native-only gates.

| File | Real (native file by `#[path]`) | Stubbed |
|---|---|---|
| `languages/` | `capability`, `error`, `literal`, `byte_array` | `LanguageController` (a language the host registered takes calls through `crate::language_host`; `language_by_ref`, `install_language` and the system-language wait delegate to `language_host::install`'s records; `get_agent_language` answers the seed's `agentLanguage` pin; `expression_create` / `get_expression` answer for `literal`, see the rule exception; the rest keeps `NotAvailable`/`NotFound`), `Language` (the host-reported capability set: `has()` as native, the native absent answer for the rest) |
| `ai_service.rs` | — | `AIService` (never there), config AI keys as opaque JSON, `CreditGate`, `ProgressEvent`, `Backend`, three pure helpers |
| `ai_sessions.rs` | `types` | `ai_session_store()` (a database lookup, as native) |
| `identity.rs` | `types`, `verdict`; `check_signed*` verify for real (see below) | `service()` always 503, no `did:scid`, no anchor, no key map |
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
    through the non-own `check_signed`, admitted only on a `Valid` verdict (never `counts()`),
    and overwrites `proof.valid` / `proof.invalid`,
    so a marker the URL carried never survives. Every other language address is
    refused.

## Link verdicts on wasm32 (`identity.rs`)

Every signer's log is `SignerLog::Unknown` (the tab holds no key map):

| Link | Verdict |
|---|---|
| bad, empty or non-hex signature; author not a `did:key` | `invalid:badSignature` (as native) |
| good signature, no anchor, signed by one of this executor's agents in the write call (`check_signed_own`) | `valid`, `person: None` |
| good signature, no anchor, any other signer or path (`check_signed`, `_entered`, `_import`, an `addLinkExpression` or import of a link signed elsewhere) | `cantCheck`, as native import judges a signer whose log it does not hold |
| good signature, with anchor | `cantCheck`, permanently |

**What counts (`LinkVerdict::counts`, the one place the policy lives):** on wasm32 every
shown verdict counts — `valid`, `cantCheck`, `flagged`; `invalid` never. Temporary until
native identity lands on wasm32 and `cantCheck` is a transient verdict again: a tab can
never fetch a key log, so `cantCheck` is the best verdict an anchored link gets there, and
an app reading a model query or subscription still needs the link to hydrate its instances.
The stored `proofValid` is `true` for a counted `cantCheck` link (a client-authored
`proofValid "true"` SPARQL filter and `DecoratedLinkExpression::counts` agree); the stored
`linkVerdict` and each row's `verdict` keep `cantCheck`, which is what a UI marks
"unverified" — `perspective.get`, `queryLinks` and a model query's `links:` option all
return it. Display reads (`get_links_shown`) already showed `cantCheck`; the policy changes
only the counting cut. Native is unchanged: `counts()` is `valid` only.

**Authority reads keep `valid` only (`LinkVerdict::authorizes`):** the SDNA action a write
runs (`first_target`, the SHACL action links), role grants and tombstones
(`compute_proof_valid`) and `signatures::verify` ignore the interim policy, so a peer's
`cantCheck` link is shown and hydrates models but cannot grant, revoke or define anything.

The link rows persist each link's verdict with the judge's version (`VERIFIER_VERSION`):
a boot rebuild (`link_rows::restore`) writes a row's verdict back and judges a proof again
only when the row has no verdict or another version's. A stored `cantCheck` therefore stays
`cantCheck` across restarts — the periodic re-check that would revisit it natively runs
inside the identity service, which never starts on wasm32.

**Merge condition for the language work:** revocation is not enforced in the tab. An
unanchored `did:key` link counts with no revocation check (as native judges it while the
signer's log is not fetched), and an anchored link counts as `cantCheck` under the interim
policy above — it is shown unverified, not verified. Before a neighbourhood syncs anchored
(`did:scid`-signed) data into a web executor, fetch signer logs from the identity store, so
that those links verify for real; then `counts()` returns to `valid` only.
- A copied helper says which native function it copies; keep the two the same.

Check: `bash scripts/web-executor/check.sh` (from the repo root).
