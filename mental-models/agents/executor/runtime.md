# Executor runtime

The executor spawns tasks and reads clocks through `crate::rt`. On native the names are tokio's and `std`'s. On the [web executor](web/README.md) the same names run on the JS event loop.

**Why:** One call site compiles for both targets. On native, `TimerInstant` is tokio's clock and `Instant` is `std`'s, so a test that pauses tokio's clock pauses only the timers. On wasm32 both names are `web_time::Instant`.

**Parent:** [Executor](README.md)

<details><summary>How it works</summary>

| Item | Native | wasm32 |
|---|---|---|
| `spawn` | `tokio::spawn`. The future is `Send`. | `wasm_bindgen_futures::spawn_local`. The future need not be `Send`. |
| `spawn_blocking` | `tokio::task::spawn_blocking` | Runs the closure at once, on the caller's stack. The handle is already finished. |
| `JoinHandle` | tokio's | Drop detaches the task: it runs on. `abort` stops it at its next await. `JoinError` has `is_cancelled` and `is_panic`. There is no panic payload, and `is_panic` is always false: a panic aborts the Wasm module. |
| `JoinSet` | `tokio::task::JoinSet` | A `FuturesUnordered` of `JoinHandle`s over `spawn`. `try_join_next` returns a finished task and does not wait. `join_next` waits, and returns `None` when the set is empty. `abort_all` aborts every task that is still running. A task that already finished keeps its `Ok` result. A task that was still running comes back from `join_next` cancelled. Drop aborts the tasks. |
| `Instant`, `SystemTime`, `UNIX_EPOCH` | `std::time` | `web_time`: `performance.now()` and `Date.now()`. |
| `TimerInstant`, `sleep`, `sleep_until`, `timeout`, `interval` | `tokio::time` | One `setTimeout` per pending sleep, cleared when the sleep is dropped. `sleep_until` takes `TimerInstant`. `interval` ticks at once, then every period. |
| `fs` (`exists`, `read_to_string`, `write`, `create_dir_all`) | `std::fs` | An in-memory map from path to bytes, for the agent file and the profiles. `create_dir_all` does nothing. A reload starts with no files. |

A `sleep` wakes no earlier than asked. The JS host decides how much later. A background tab can throttle `setTimeout` to 1 s or more.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/rt.rs](../../../rust-executor/src/rt.rs): the re-exports. `rt::time` holds the clocks and the timers.
- [rust-executor/src/web/rt.rs](../../../rust-executor/src/web/rt.rs): `spawn`, `spawn_blocking`, `JoinHandle`, `JoinSet`, `AbortHandle`, `JoinError`.
- [rust-executor/src/web/time.rs](../../../rust-executor/src/web/time.rs): the wasm32 clocks and timers.
- [rust-executor/src/web/fs.rs](../../../rust-executor/src/web/fs.rs): the wasm32 files. `rt::fs` re-exports them.

</details>
