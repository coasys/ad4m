# web/stubs/ — agent guide

The modules the web executor (wasm32) does not run, as hand-written stubs. `lib_wasm.rs`
declares each by path at the crate root (`crate::languages`, `crate::ai_service`, ...), so
ring 2 compiles unchanged. `perspectives/mod.rs` declares `interpretation.rs` and
`agent_session.rs` the same way, next to S7's native-only gates.

| File | Real (native file by `#[path]`) | Stubbed |
|---|---|---|
| `languages/` | `capability`, `error`, `literal`, `byte_array` | `LanguageController` (a language the host registered takes calls through `crate::language_host`; `language_by_ref`, `install_language` and the system-language wait delegate to `language_host::install`'s records; `get_agent_language` answers the seed's `agentLanguage` pin; the rest keeps `NotAvailable`/`NotFound`), `Language` (the host-reported capability set: `has()` as native, the native absent answer for the rest) |
| `ai_service.rs` | — | `AIService` (never there), config AI keys as opaque JSON, `CreditGate`, `ProgressEvent`, `Backend`, three pure helpers |
| `ai_sessions.rs` | `types` | `ai_session_store()` (a database lookup, as native) |
| `identity.rs` | `types`, `verdict`; `check_signed*` verify for real (see below) | `service()` always 503, no `did:scid`, no anchor, no key map |
| `runtime_service.rs` | `notification_access` | `RuntimeService` without a seed |
| `holochain_service.rs`, `email_service.rs` | — | errors |
| `sfu.rs`, `config_rpc.rs` | `sfu/types.rs` | payload types only |
| `mcp.rs` | `shacl` | — |
| `interpretation.rs`, `agent_session.rs` | `interpretation/types.rs` | every run and overlay call an error; two pure helpers copied |
| `mod.rs` | — | `NotAvailable`, the error every stub returns |

Rules:
- Only the items ring 2 names. Add an item when the wasm32 check asks for it, not before.
- Same signatures as native. A stub returns `NotAvailable` ("... is not available in the web
  executor") or the native "absent" answer; it never panics (no `unimplemented!`, `todo!`,
  `unwrap`).
  Exception: `identity::check_signed*` do real work (they verify the signature) and so
  return verdicts, not an "absent" answer.

## Link verdicts on wasm32 (`identity.rs`)

Every signer's log is `SignerLog::Unknown` (the tab holds no key map), and `verdict::judge`
decides the rest:

| Link | Verdict |
|---|---|
| bad, empty or non-hex signature; author not a `did:key` | `invalid:badSignature` (as native) |
| good signature, no anchor, any signer or path (`check_signed`, `_entered`, `_import`, `_own`, an `addLinkExpression` or a sync's links) | `valid`, `person: None` — as `judge` rules a link whose log is not fetched; a `did:key` can have no log at all |
| good signature, with anchor | `cantCheck`, permanently: the log that lists the key cannot be read |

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

A link a previous web executor stored `cantCheck` heals on the next start: the store is
rebuilt from the SQLite link rows on every boot (`link_rows::restore`), which keeps no
verdict and judges every proof again — the periodic re-check that would revisit it natively
runs inside the identity service, which never starts on wasm32.

**Merge condition for the language work:** revocation is not enforced in the tab. An
unanchored `did:key` link counts with no revocation check (as native judges it while the
signer's log is not fetched), and an anchored link counts as `cantCheck` under the interim
policy above — it is shown unverified, not verified. Before a neighbourhood syncs anchored
(`did:scid`-signed) data into a web executor, fetch signer logs from the identity store, so
that those links verify for real; then `counts()` returns to `valid` only.
- A copied helper says which native function it copies; keep the two the same.

Check: `bash scripts/web-executor/check.sh` (from the repo root).
