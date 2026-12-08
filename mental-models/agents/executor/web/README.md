# Web executor

The **web executor** is the wasm32 build of the executor crate (`ad4m-executor`, lib `rust_executor`). On that target [lib.rs](../../../../rust-executor/src/lib.rs) includes [lib_wasm.rs](../../../../rust-executor/src/lib_wasm.rs). On every other target it includes [lib_native.rs](../../../../rust-executor/src/lib_native.rs). The wasm crate root compiles the agent, the perspectives, the database, the wallet and the `agent` and `perspective` RPC handlers from their native source. The other modules are [stubs](stubs.md).

**Why:** Deno, Holochain, RocksDB and the other native-only crates do not build for wasm32. A second crate root keeps them off this build. Stubs keep the native module names, so call sites compile unchanged. Tasks and clocks go through the [executor runtime](../runtime.md).

**Parent:** [Executor](../README.md)

## Parts
- [Web executor boot](boot.md): in-memory start, `dispatch` of one RPC frame, and the six calls the smoke test makes.
- [Web executor transport](transport.md): `Ad4mClient` on a `WorkerSocket`. One operator connection per socket, on the shared RPC loop.
- [Web language host](languages.md): the typed channel to the page's languages, local bundles and install by address.
- [Web executor stubs](stubs.md): languages, identity, Prolog, AI, Holochain, the SFU and the other modules this build does not run.

<details><summary>How it works</summary>

1. [rust-executor/Cargo.toml](../../../../rust-executor/Cargo.toml) splits dependencies by target. The wasm32 table has no `deno_core`, Holochain, the SFU, scryer-prolog or RocksDB. Oxigraph uses the `js` feature. Randomness comes from the JS host (`getrandom` with a JS feature). SQLite uses `rusqlite` with `fallible_uint`.
2. [build.rs](../../../../rust-executor/build.rs) returns at once on wasm32. It embeds no Deno snapshot, no dapp and no Holochain DNA.
3. `lib_wasm.rs` declares the native modules it compiles, `rt`, `web`, and one stub per module it does not run. `crate::api` is [api/mod_wasm.rs](../../../../rust-executor/src/api/mod_wasm.rs): no HTTP server. The `agent`, `perspective`, `neighbourhood`, `expression` and `ai` handlers are the native ones (the real `ai_service` compiles — endpoints and models over `fetch` from the Worker; `ai.local*` and `ai.session*` stay 501, and an utterance feed is the `ai.transcriptionFeed` worker op, not an HTTP route); `language.get` and `language.applyTemplate` are the only `language.*` methods ([Web language host](languages.md)), `runtime.linkLanguageTemplates` the only `runtime.*` one ([runtime_ws_wasm.rs](../../../../rust-executor/src/api/runtime_ws_wasm.rs)), and `sfu.getConfig` the only `sfu.*` one — it answers `mode` "mesh" with the boot config's ICE servers, since the tab hosts no SFU ([sfu_ws_wasm.rs](../../../../rust-executor/src/api/sfu_ws_wasm.rs)). The other methods the SDK knows answer 501 "not supported in the web executor" ([unsupported_wasm.rs](../../../../rust-executor/src/api/unsupported_wasm.rs)); a name outside the SDK still answers 404.
4. The crate takes the name `scryer_prolog` and re-exports `Term` and `LeafAnswer` from `web/scryer_types.rs`. No engine builds these values. `prolog_service` is the stub. A Prolog query on a perspective (`prolog_query_with_context`, `prolog_query_sdna`, `prolog_query_sdna_with_context`) returns empty matches when Prolog is disabled. It does not call the Prolog service.
5. On wasm32, `SparqlStore::new(Some(path))` returns an error and `new(None)` opens an in-memory store. `flush` and `backup` are native-only. `SharedDb` and `SharedWallet` are native-only. `find_port` is native-only. jemalloc stats are zeros.
6. [scripts/web-executor/check.sh](../../../../scripts/web-executor/check.sh) type-checks the crate for wasm32, links [web-executor-link-test](../../../../web-executor-link-test) as a cdylib, and prints the Wasm size. The export `ad4m_web_link_probe` opens an in-memory database and an in-memory store and builds the handler map. The script then runs that crate's tests under Node. A missing `wasm-bindgen-test-runner` fails the script. In-process boot and `dispatch` are [Web executor boot](boot.md). A page's Worker is [Web executor transport](transport.md).
7. [scripts/web-executor/e2e.sh](../../../../scripts/web-executor/e2e.sh) runs the browser build in headless Chromium through playwright-core ([tests/web-executor/e2e/](../../../../tests/web-executor/e2e)). esbuild bundles a test page and `browser-worker.ts`, and a local static server serves them with the Wasm. The page sends RPC frames over the executor's `WorkerSocket`. The cases are a reload, a leader change between two tabs, two browser contexts, two contexts in one neighbourhood through a local link-server ([Executor data](../data.md)), a mesh call between them with `iceTransportPolicy: 'relay'` and a local node-turn server proving media crossed a TURN allocation, the AI surface against a stub OpenAI-compatible server (`ai.addEndpoint`/`addModel`/`addTask`, `ai.prompt`, and a fed utterance returning `transcription-text`), and ad4m-connect's "Run ADAM in this browser": create the agent, reload, unlock, same DID ([ad4m-connect](../../interfaces/typescript-sdk/ad4m-connect.md)).
8. **Credentialed fetches fail closed.** reqwest's fetch backend has no redirect control, so `credentialed_http` ([http.rs](../../../../rust-executor/src/ai_service/providers/http.rs), `redirect_guard`) wraps the realm's `fetch` once. The wrapper rebuilds any `Request` carrying `x-api-key` or `Authorization` with `redirect: 'error'` (method, headers and body kept); a 3xx rejects the send, so the key never reaches the redirect target. Policy: the guard is marked installed only after the replacement is read back; if it cannot be installed, `credentialed_http` returns a builder whose `build()` errors, so no credentialed request is sent; if the protected request cannot be built, the fetch is rejected and the original request is never sent. The wrapper is realm-wide (a per-request policy needs a fetch backend that exposes `redirect`); requests without a credential header pass through untouched.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/lib.rs](../../../../rust-executor/src/lib.rs): the `include!` of the two crate roots.
- [rust-executor/src/lib_wasm.rs](../../../../rust-executor/src/lib_wasm.rs): the wasm32 crate root.
- [rust-executor/src/web/](../../../../rust-executor/src/web): `rt.rs`, `time.rs`, `fs.rs`, `boot.rs`, `session.rs`, `eval_watchdog.rs`, `scryer_types.rs`, `prolog_service/`, `stubs/`. Its [AGENTS.md](../../../../rust-executor/src/web/AGENTS.md) lists the files.
- [web-executor/](../../../../web-executor): the wasm-bindgen entry. [scripts/web-executor/build.sh](../../../../scripts/web-executor/build.sh) builds it.
- [web-executor-link-test/src/lib.rs](../../../../web-executor-link-test/src/lib.rs): `ad4m_web_link_probe`. Empty on native.
- [tests/web-executor/e2e/](../../../../tests/web-executor/e2e): `page.ts` (the page's `e2e` object), `connect-page.ts` (an app on ad4m-connect) and `run.mjs` (the build, the static server and the cases).
- [scripts/web-executor/census.py](../../../../scripts/web-executor/census.py): counts direct uses of `tokio::spawn`, std clocks and threads. A call through `crate::rt` is not counted.
- [scripts/web-executor/check-prolog-stub.py](../../../../scripts/web-executor/check-prolog-stub.py): checks that every `prolog_service::` path and every `scryer_prolog::` path the shared source uses is in the stand-ins.

</details>
