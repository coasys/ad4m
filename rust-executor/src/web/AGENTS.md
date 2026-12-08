# web/ — agent guide

Code that exists only in the web executor (`target_arch = "wasm32"`). Declared from
`src/lib_wasm.rs` only; a native build never compiles a file here.

| File | Role |
|---|---|
| `rt.rs` | `spawn`, `spawn_blocking`, `JoinHandle`, `AbortHandle`, `JoinError`, `JoinSet` on the JS event loop (`wasm_bindgen_futures::spawn_local`). `crate::rt` re-exports it on wasm32 and tokio on native |
| `time.rs` | Clocks (`web_time`: `Instant`, `SystemTime`) and timers on `setTimeout`: `sleep`, `sleep_until`, `timeout`, `interval`, their clock `TimerInstant`. One `setTimeout` per pending sleep, cleared and freed on drop. Not wasmtimer: 0.4.5 stops every timer after 19 cleared timeouts. `crate::rt::time` re-exports it on wasm32 and std/tokio on native |
| `fs.rs` | `crate::rt::fs` on wasm32: an in-memory map from path to bytes (the agent file, profiles), written through to the page's file store once `restore` attached one before boot (IndexedDB, `web-executor/js/file-store.ts`); `flush` waits for the writes. Without a store, gone on reload |
| `boot.rs` | The web executor's way in: `boot(config_json)` (in-memory config, SQLite on the backend `db.rs` chose, the stored perspectives, local wallet, agent service, handler map, the operator context of an empty token on loopback), `dispatch(frame_json)` (one RPC frame in, its reply frame out, outside any connection: the smoke test's entry). No JS types: the `web-executor` crate makes them wasm-bindgen exports |
| `db.rs` | Where SQLite lives (phase A2): `open_storage(persist)` before boot reopens the backend recorded in the file store (`/ad4m-web/db-backend`), else tries OPFS SAHPool, a snapshot in the `rt::fs` file store, then `:memory:`, and installs the VFS as SQLite's default. No `relaxed-idb` (no owner guard, no commit barrier). A held or missing recorded OPFS gives memory. `flush` writes the snapshot and waits for the store; a failed snapshot is retried. Unencrypted at rest |
| `session.rs` | `connect(on_frame, on_closed) -> Socket`: one RPC connection on native's own loop (`api::rpc_session::serve`) over two channels, events from `build_event_stream` per connection, the operator context with a fresh `connection_id`. One per `WorkerSocket` |
| `ai.rs` | The `ai.transcriptionFeed` worker op: the web executor's half of native's `POST /api/v1/ai/transcription/feed` — the page (connect's fetchImpl) posts Float32 PCM utterances, which land in `ai_service`'s `feed_utterance` under the operator context |
| `eval_watchdog.rs` | `perspectives::sparql_store`'s eval watchdog as a task instead of a thread. Declared by path inside `sparql_store` (it reaches the store's private stop record) |
| `scryer_types.rs` | scryer-prolog's `Term` and `LeafAnswer`, same shape. `lib_wasm.rs` names this crate `scryer_prolog` (`extern crate self as scryer_prolog`) and re-exports both at its root, so ring 2's `use scryer_prolog::Term;` compiles unchanged |
| `stubs/` | The modules outside ring 2, hand-written: only the items ring 2 names, each returning `stubs::NotAvailable` or native's "absent" answer. Declared by path in `lib_wasm.rs` (and two in `perspectives/mod.rs`). See `stubs/AGENTS.md` |
| `languages/` | The language host channel (`crate::language_host`, declared by path in `lib_wasm.rs`): typed language/export/args requests on an mpsc queue, served one at a time by the owner task that holds the page's host function. `mod.rs` is the channel and registry, `language.rs` the typed calls `crate::languages` makes, `install.rs` install-by-address and the boot-time system-language load (the trust paths and the per-address install records) |
| `prolog_service/` | `crate::prolog_service` without scryer: the items ring 2 names, same signatures as native, `PROLOG_MODE` `Disabled`; every query is an error ("Prolog is not available in the web executor"). `_remove_perspective_pool` returns `Ok` (there is no pool). Declared by path in `lib_wasm.rs` as `crate::prolog_service`. `python3 -I scripts/web-executor/check-prolog-stub.py` checks that every `prolog_service::` path ring 2 uses is here |

Invariants:
- Same names as the tokio items `crate::rt` re-exports on native. `JoinError` on both
  targets has `is_cancelled` and `is_panic`. A wasm join has no panic payload
  (`try_into_panic`, `into_panic` and `id` are native only), so `is_panic` is always false.
- No threads: `spawn` needs no `Send`, `spawn_blocking` runs its closure at once.
- Stubs return errors and never panic.

Check: `bash scripts/web-executor/check.sh` (repo root) prints `wasm32 check: <n> errors`,
`wasm32 link: ok` and the Wasm size.

Tests: `wasm-bindgen-test` under Node in `web-executor-link-test/tests/` (the executor's own
`--lib` tests do not build for wasm32: ring-2 test modules import `crate::test_utils`, which
`lib_wasm.rs` does not declare). `check.sh` runs that suite. The smoke test:
`bash scripts/web-executor/build.sh && node tests/web-executor/smoke.mjs`.
