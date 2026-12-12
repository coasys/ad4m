# Web executor boot

The [web executor](README.md) starts in memory and serves RPC frames in process. The crate `web-executor` turns that into three wasm-bindgen exports: `boot`, `dispatch` and `on_event`. A reload starts with no agent and no perspectives.

**Why:** The host has no disk path and no HTTP server of its own. `boot` opens one operator session with an empty token on a loopback listener, the same rule as an executor with no admin credential. Every `dispatch` uses that session.

**Parent:** [Web executor](README.md)

<details><summary>How it works</summary>

1. `boot(config_json)` reads a JSON object. Every key is optional. Unknown keys are refused. `{}` is the default. `languageLanguageOnly` is stored and has no effect: no system language loads. A second boot fails.
2. The core sets `Ad4mConfig::unprepared()` with no app data path, Holochain off and the dapp server off. SQLite is `:memory:`. The wallet is a `LocalWallet`. The agent service uses the path prefix `/ad4m-web`, which is only a key in [rt::fs](../runtime.md). Each perspective's store is in memory.
3. The operator context is `RequestContext::open` with an empty token and `ListenerReach::Loopback`.
4. `dispatch(frame_json)` takes one frame `{id, type, params}` and returns `{id, result}` or `{id, error}`. It does not fail the promise. A frame that is not JSON answers 400. A call before `boot` answers 503.
5. `on_event` calls its callback with each event its listener receives, unfiltered by session, as the socket's event frame (`{type, ...payload}`) in a JSON string the caller parses. It is not every published event: a listener that lags behind the broadcast channel loses events, which are logged, not delivered.
6. `load_core_system_languages` returns `Ok(())`. There is no system language to load. A later request for a language still answers that the language runtime is not available. `agent.generate` and `agent.unlock` call this after the keys are made.
7. The SPARQL eval watchdog is a task ([eval_watchdog.rs](../../../../rust-executor/src/web/eval_watchdog.rs)), not a thread. `spawn_blocking` runs the eval on the caller's stack before that task is polled, so the watchdog does not stop an eval that is already running. It marks the stop on the deadline or on cancel, and an eval that starts after that mark sees the stop.
8. The smoke test calls `agent.generate`, `agent.status`, `perspective.create`, `perspective.mutate` (an `addLink` op), `perspective.queryLinks` and `perspective.querySparql`.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/web/boot.rs](../../../../rust-executor/src/web/boot.rs): `boot`, `dispatch`, `on_event`, `BootConfig`.
- [web-executor/src/lib.rs](../../../../web-executor/src/lib.rs): the wasm-bindgen exports. Logs go to the console. The level argument defaults to `warn`. The code does not read `AD4M_WEB_LOG`. Empty on native.
- [scripts/web-executor/build.sh](../../../../scripts/web-executor/build.sh): release build, then wasm-bindgen glue for Node (`web-executor/pkg/node`) or the browser (`web-executor/pkg/web`). The CLI version must match `wasm-bindgen` in `Cargo.lock`. `wasm-opt -Oz` runs when it is installed.
- [tests/web-executor/smoke.mjs](../../../../tests/web-executor/smoke.mjs): the six calls.

</details>
