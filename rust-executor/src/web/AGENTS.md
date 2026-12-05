# web/ — agent guide

Code that exists only in the web executor (`target_arch = "wasm32"`). Declared from
`src/lib_wasm.rs` only; a native build never compiles a file here.

| File | Role |
|---|---|
| `rt.rs` | `spawn`, `spawn_blocking`, `JoinHandle`, `AbortHandle`, `JoinError` on the JS event loop (`wasm_bindgen_futures::spawn_local`). `crate::rt` re-exports it on wasm32 and tokio on native |
| `time.rs` | Clocks (`web_time`: `Instant`, `SystemTime`) and timers on `setTimeout` (`wasmtimer`: `sleep`, `sleep_until`, `timeout`, `interval`, their clock `TimerInstant`). `crate::rt::time` re-exports it on wasm32 and std/tokio on native |

Invariants:
- Same names as the tokio items `crate::rt` re-exports on native. `JoinError` on both
  targets has `is_cancelled` and `is_panic`. A wasm join has no panic payload
  (`try_into_panic`, `into_panic` and `id` are native only), so `is_panic` is always false.
- No threads: `spawn` needs no `Send`, `spawn_blocking` runs its closure at once.
- Stubs return errors and never panic.

Tests: `wasm-bindgen-test` under Node, as CI runs `ad4m-hash-chain` on wasm32:
`CARGO_TARGET_WASM32_UNKNOWN_UNKNOWN_RUNNER=wasm-bindgen-test-runner cargo test -p ad4m-executor --lib --target wasm32-unknown-unknown`.
The timer tests pause wasmtimer's clock (`tokio-test-util` on the wasm32 dev-dependency) and advance it.
