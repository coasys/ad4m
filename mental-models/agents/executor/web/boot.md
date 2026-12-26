# Web executor boot

The [web executor](README.md) runs in a Worker. The crate `web-executor` exports `boot`. Every call goes through a connection: a page's sockets are [Web executor transport](transport.md). With a file store, a reload keeps the agent, the database and each perspective's links. With `files: null`, a reload starts with no agent and no perspectives.

**Why:** The host has no disk path and no HTTP server of its own. A connection with an empty token is the operator: a loopback listener on an executor with no admin credential, the native rule. `boot` checks that this holds.

**Parent:** [Web executor](README.md)

<details><summary>How it works</summary>

1. `boot(config_json)` reads a JSON object. Every key is optional. Unknown keys are refused. `{}` is the default. `seed` is the network seed (`BootSeed`): the native `BootstrapSeed` keys plus `languageSettings`. `languageLanguageOnly` limits the system-language load to the language language. `iceServers` sets `sfu_ice_servers`: the ICE servers `sfu.getConfig` hands callers. A second boot fails.
2. The core sets `Ad4mConfig::unprepared()` with no app data path, Holochain off and the dapp server off. The wallet is a `LocalWallet`. The agent service uses the path prefix `/ad4m-web`, which is only a key in [rt::fs](../runtime.md). Before `boot`, `restore_files` loads the file store (the agent file and profiles), and `open_storage` puts SQLite in OPFS, in a snapshot in the file store, or in memory ([web::db](../../../../rust-executor/src/web/db.rs)). Each perspective's links are rows in that SQLite; Oxigraph stays in memory and is rebuilt from the rows at boot. With no file store, SQLite and the files are in memory.
3. The operator context is `RequestContext::open` with an empty token and `ListenerReach::Loopback`.
4. `dispatch(frame_json)` takes one frame `{id, type, params}` and returns `{id, result}` or `{id, error}`. It does not fail the promise. A frame that is not JSON answers 400. A call before `boot` answers 503. It does not serve `events.watch` or `request.cancel`. Its context has no `connection_id`. A page's socket is `connect` ([web::session](../../../../rust-executor/src/web/session.rs)).
5. The boot kicks `load_core_system_languages` in the background: it evaluates the seed's `languageLanguageBundle` and installs the seed's system languages by address through it ([Web language host](languages.md)). Once that load has run it starts the seed's `knownLinkLanguages` in the background: their `init` can read the agent DID, which has no answer until then. With no seed there is no system language to load. `agent.generate` and `agent.unlock` answer once the agent is ready — they do not wait on the load. The agent, neighbourhood and perspective slots are set before the load waits on the language language, so a join or publish made during boot finds its address and waits on that language's record instead of answering "not loaded". A call that needs a language waits on that language's install record alone (`wait_language_ready`, 120 s; `wait_language_language` for the language language, same bound; `wait_system_languages` for the whole load), and each step emits a `boot-progress` event (phase, language, n of m, error) that the Worker's `{op:'progress'}` relays to the page and, through `events.watch`, to the client. A shared tab forwards progress from the moment its Worker's host exists (`startLeader`'s attach hook), not from when it leads. The same channel counts the rest of the boot: each stored perspective posts `perspective <name>` with its place in the boot's plan, the rows its links restore (status `restoring`), and the proofs the rebuild rejudges (`verifying`); a neighbourhood's link language posts `sync <name>` on its first sync and `synced` when it lands.
6. The SPARQL eval watchdog is a task ([eval_watchdog.rs](../../../../rust-executor/src/web/eval_watchdog.rs)), not a thread. `spawn_blocking` runs the eval on the caller's stack before that task is polled, so the watchdog does not stop an eval that is already running. It marks the stop on the deadline or on cancel, and an eval that starts after that mark sees the stop.
7. The smoke test calls `agent.generate`, `agent.status`, `perspective.create`, `perspective.addLink`, `perspective.queryLinks` and `perspective.querySparql`.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/web/boot.rs](../../../../rust-executor/src/web/boot.rs): `boot`, `dispatch`, `BootConfig`.
- [web-executor/src/lib.rs](../../../../web-executor/src/lib.rs): the wasm-bindgen exports. `agent_peek` reads the stored agent file without the booted core (the worker's `agent.peek` op — Connect's unlock prompt while boot still queues RPC frames); `executor_status` the version, commit and the languages' states. Logs go to the console. The level argument defaults to `warn`. The code does not read `AD4M_WEB_LOG`. Empty on native.
- [scripts/web-executor/build.sh](../../../../scripts/web-executor/build.sh): release build, then wasm-bindgen glue for Node (`web-executor/pkg/node`) or the browser (`web-executor/pkg/web`). `build.sh node test` adds the `test-hooks` feature (`panic_for_test`) into `pkg/node-test`. The CLI version must match `wasm-bindgen` in `Cargo.lock`. `wasm-opt -Oz` runs when it is installed.
- [tests/web-executor/smoke.mjs](../../../../tests/web-executor/smoke.mjs): the six calls, over a `connect` connection.

</details>
