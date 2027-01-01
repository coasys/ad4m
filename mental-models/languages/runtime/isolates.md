# Language isolates

A **language isolate** is one Deno `MainWorker`, built from the executor's V8 snapshot, that runs one language bundle on its own OS thread. The bundle reaches the executor through the `ad4m:host` module, which wraps Rust `#[op2]` ops. The executor runs one isolate per language, and every agent on the executor shares it: each request names the agent it runs as.

**Why:** Third-party code must not see the agent's keys. The isolate gets file access only to its own storage directory. Signing is an op that returns a signature, never a key. One isolate per language, not one per agent, means an executor runs one instance of a language even when several of its agents share a neighbourhood. [`docs-src/host-contract.md`](../../../docs-src/host-contract.md) describes the `host.js` surface for other hosts (browser, Node.js).

**Parent:** [Language runtime](README.md)

<details><summary>How it works</summary>

Sandbox (`JsCore::new_for_language`):

| Permission | Normal language | System language |
|---|---|---|
| read / write | own storage directory | own storage directory + executor working directory |
| net | any host | any host |
| import | only `ad4m.language` (the bundle's own URL) | same |
| env, run, ffi, sys | denied | denied |

`ad4m:host` exports (from `host.js`):

| Area | Exports |
|---|---|
| agent | `agentDid`, `agentSigningKeyId`, `agentSign`, `agentSignStringHex`, `agentOpenSealed`, `agentCreateSignedExpression`, `agentGetAllLocalUserDids`, `agentCreateSignedExpressionForUser`, `agentDidForUser` |
| Holochain | `holochainRegisterDnas`, `holochainAppInfo`, `holochainCall`, `holochainCallAsync` |
| HTTP, hash | `httpFetch` (10 s timeout, URL secrets redacted in errors), `hash` |
| language context | `languageStorageDirectory`, `languageAddress`, `languageSettings` |
| emit | `emitPerspectiveDiff`, `emitSyncStateChange`, `emitTelepresenceSignal`, `emitSignal` |
| storage | `storageGet`, `storagePut`, `storageDelete`, `storageListKeys`; optional `readStorageFile`, `writeStorageFile` (atomic replace) |

`host.js` is a wrapper. The ops behind it are also on globals that bundle code can call directly: `AGENT`, `HOLOCHAIN_SERVICE`, `LANGUAGE_CONTROLLER`.

Key-value store: one SQLite file per language, `language-kv.sqlite` in its storage directory, opened by the isolate's thread on the first storage call. Each put and delete is one WAL transaction; a failed write throws to the language. Reads go per key, so the store does not live in the isolate's heap.

Heap limit: each isolate may use `LANGUAGE_HEAP_LIMIT` (1 GiB) of V8 heap. Near the limit its callback stops the running script and raises the limit once, by 64 MiB, so V8 can unwind it. The runtime then logs one error naming the language, fails the calls in flight and queued, and drops the isolate; every later call fails at once with the same error. The language stays stopped until the executor restarts: nothing reloads it. The other languages and the executor go on.

Threading:

1. `process_requests` selects between the request channel and the V8 event loop, so timers and signals run between requests.
2. Each `Execute(js, ctx, kind)` has a `CallKind`. An **ordered** call runs alone among the ordered calls, in send order: commits, sync, expression creates, interactions, signal delivery. A **concurrent** call (a read, or an emit whose order does not matter) starts at once and runs beside the others, up to `MAX_CONCURRENT_CALLS` (16) in flight. On a WASM language (wasm-bindgen bundle) it depends on the bundle: a bundle built with a concurrency-aware ALDK carries its marker export (`ad4m_ldk::MARKER_EXPORT`, emitted by `ad4m_language!`), and its calls run by their declared kind. A WASM bundle without the marker (published before the marker existed; bundles are content-addressed and keep circulating) is serialized: `load_module` sets `unmarked_wasm`, and `send` rewrites every call on it to ordered. Plain-JS bundles always keep the declared kind. Loading, callback registration and teardown run alone, in send order.
   In a marked WASM bundle each export pins its call's agent token across polls (an `await` inside the export does not lose the agent), and takes the ALDK instance lock on the side its kind says: a concurrent export takes it shared, an ordered export exclusive. So concurrent reads run beside each other, and a commit waits until they end.
3. Each call carries its own agent. The runtime registers `ctx` under the call's id (`register_call_agent`); the script takes it out as a call token (`agent_call_token`), and the agent ops and the Holochain ops act as that token's agent ([Holochain service](../../agents/executor/services/holochain.md)). Code outside any call has no agent, and the ops refuse.
4. Only the heap limit interrupts a running call: else its caller waits until it ends. Once the running ordered call has run for the language call deadline (`LANGUAGE_CALL_DEADLINE`, 60 s), an ordered call queued behind it gets an error, and a new ordered call fails at once without being queued. A call that has not started within the deadline after it was sent also gets an error. The runtime never starts a call whose caller has gone.
5. `emitPerspectiveDiff` and `emitSyncStateChange` queue the executor's work on them (the ingest of the diff, the state update) to the executor's runtime, one at a time in emit order (`spawn_host_task`). An ingest can wait on the fetch of a signer's key log, and the next one starts only when it ends: a removal must follow the add it removes. The queue outlives the isolate's thread: when the thread ends (a reload, a removal), the queued work still runs, because the link language does not send those diffs again. A reloaded language's new thread runs its work only after the old thread's queued work (`HOST_QUEUES`, per language address).
6. Holochain signals arrive through `lib.rs::holochain_signal_receiver`. It looks up the cell in `HOLOCHAIN_SIGNAL_HANDLERS` and calls `__handleHolochainSignal__` in that language's isolate, as the main agent, or as the managed agent whose user cell received the signal.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/js_core/mod.rs](../../../rust-executor/src/js_core/mod.rs): `JsCore`, `new_for_language` (permissions), `execute`.
- [rust-executor/src/languages/language_runtime_handle.rs](../../../rust-executor/src/languages/language_runtime_handle.rs): `LANGUAGE_CALL_DEADLINE`, `wait_for_call`, `is_wasm_bundle`, `aldk_marked`, `unmarked_wasm`, `spawn_host_task`; [ad4m-ldk/rust/src/state.rs](../../../ad4m-ldk/rust/src/state.rs), [agent.rs](../../../ad4m-ldk/rust/src/agent.rs): the instance lock and the per-poll agent token; [language_runtime.rs](../../../rust-executor/src/languages/language_runtime.rs): `CallKind`, `MAX_CONCURRENT_CALLS`, `process_requests`, `RunningRequest`.
- [rust-executor/src/js_core/agent_extension.rs](../../../rust-executor/src/js_core/agent_extension.rs): `register_call_agent`, `CallAgent`, the agent of each call.
- [rust-executor/src/js_core/options.rs](../../../rust-executor/src/js_core/options.rs): `ad4m_language_extensions()` (the op extensions every isolate gets), worker options, `LANGUAGE_HEAP_LIMIT`, module loader.
- [rust-executor/src/js_core/language_kv.rs](../../../rust-executor/src/js_core/language_kv.rs): the key-value store ops.
- [rust-executor/src/js_core/host.js](../../../rust-executor/src/js_core/host.js): the `ad4m:host` module.
- [rust-executor/src/js_core/language_bootstrap.js](../../../rust-executor/src/js_core/language_bootstrap.js): main module of every isolate; `initLanguage`, the export table, DOM and `Buffer` shims.
- [rust-executor/src/js_core/agent_extension.rs](../../../rust-executor/src/js_core/agent_extension.rs), [languages_extension.rs](../../../rust-executor/src/js_core/languages_extension.rs), [signature_extension.rs](../../../rust-executor/src/js_core/signature_extension.rs), [utils_extension.rs](../../../rust-executor/src/js_core/utils_extension.rs): the ops.
- [rust-executor/src/holochain_service/holochain_service_extension.rs](../../../rust-executor/src/holochain_service/holochain_service_extension.rs), [rust-executor/src/runtime_service/runtime_service_extension.rs](../../../rust-executor/src/runtime_service/runtime_service_extension.rs): Holochain and runtime ops.

</details>