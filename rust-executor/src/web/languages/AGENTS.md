# web/languages/ — agent guide

The language host channel: the web executor's answer to `languages/`'s runtime.
A language lives on the JS side (flat exports); the core reaches it through one
request queue per address. Declared from `lib_wasm.rs` as `crate::language_host`
(and `crate::language_host::install`); native never compiles this.

| File | Role |
|---|---|
| `mod.rs` | The channel itself: per-language request queue + owner task, the registry (`register_language`, `is_registered`), the deadline/`LANGUAGE_CALL_DEADLINE` semantics of `language_runtime_handle`, and the `host_*` functions `ad4m:host` ops land on (`host_agent_did`, `host_agent_create_signed_expression`, …) |
| `language.rs` | One helper per flat export `crate::languages` calls (`expression_get`, `expression_create`, `perspective_diff_sync`, …): `Capability::export_name` + JSON args → the host's JSON answer |
| `install.rs` | Install-by-address and the system-language load: `ensure_install`'s dedup/retry records (`INSTALLS`), `Pipeline::HashOnly` (joins, known link languages) vs `Pipeline::Trusted` (`language.get`'s meta-proof+author path), `start_system_languages` (boot) and `wait_system_languages` (the `load_core_system_languages(false)` delegate, called at generate/unlock — the seed's known link languages start there, after the agent exists) |

Entry points: `boot.rs` calls `install::start_system_languages`; the stub
`LanguageController` delegates `install_language`, `language_by_address` and the
system-language waits here; `web::boot::attach_link_language` reads the registry;
`web-executor/src/lib.rs` registers the JS loader through `call_language_loader`.

Invariants:
- Calls are `(language, export, args)`: an export name, never a script — nothing
  here evaluates a Rust-built JavaScript string.
- One call at a time per language, in send order; `LANGUAGE_CALL_DEADLINE` and
  "a request whose caller is gone is never started" match native's runtime.
- `is_registered` precedes `init`: the loader registers first, so an init-time
  emit routes; `install_running` is the clock that says "loaded".
- Every fetched bundle hashes to the requested address before `load_bundle`
  (`require_requested_hash`); the trusted path verifies the meta's proof and
  author first.

Restrictions:
- No JS values in the core's structs; the host function lives in owner tasks.
- Templates: `run_trusted` checks the template meta's proof, its signed
  `address` == `template_source`, and the fetched source's hash before applying.
- An `init` that fails leaves a `Failed` record the next `ensure_install`
  retries; it never poisons later installs.
