# Executor runtime

The executor spawns tasks and reads clocks through `crate::rt`. On native the names are tokio's and `std`'s. On the [web executor](web/README.md) the same names run on the JS event loop.

**Why:** A call site that uses the methods below compiles for both targets. The timer clock is separate from `Instant`, so a test that pauses tokio's clock pauses only the timers.

**Parent:** [Executor](README.md)

<details><summary>How it works</summary>

| Item | Native | wasm32 |
|---|---|---|
| `spawn` | `tokio::spawn`. The future is `Send`. | `wasm_bindgen_futures::spawn_local`. The future need not be `Send`. |
| `spawn_blocking` | `tokio::task::spawn_blocking` | Runs the closure at once, on the caller's stack. The handle is already finished. |
| `JoinHandle` | tokio's | Drop detaches the task: it runs on. `abort` stops it at its next await. `JoinError` has `is_cancelled` and `is_panic`. There is no panic payload, and `is_panic` is always false: a panic aborts the Wasm module. |
| `Instant`, `SystemTime`, `UNIX_EPOCH` | `std::time` | `web_time`: `performance.now()` and `Date.now()`. |
| `TimerInstant`, `sleep`, `sleep_until`, `timeout`, `interval` | `tokio::time` | `wasmtimer`, on `setTimeout`. `sleep_until` takes `TimerInstant`. |

A `sleep` wakes no earlier than asked. The JS host decides how much later. A background tab can throttle `setTimeout` to 1 s or more.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/rt.rs](../../../rust-executor/src/rt.rs): the re-exports. `rt::time` holds the clocks and the timers.
- [rust-executor/src/web/rt.rs](../../../rust-executor/src/web/rt.rs): `spawn`, `spawn_blocking`, `JoinHandle`, `AbortHandle`, `JoinError`.
- [rust-executor/src/web/time.rs](../../../rust-executor/src/web/time.rs): the wasm32 clocks and timers.

</details>
