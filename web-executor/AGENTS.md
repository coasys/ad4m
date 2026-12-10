# web-executor/ — agent guide

The web executor's entry crate: `ad4m-executor` built for wasm32 behind wasm-bindgen exports,
and `js/`, which runs it in a Worker behind a WebSocket the unchanged `Ad4mClient` takes. The
core side is `rust-executor/src/web/` (`boot.rs`, `session.rs`); this crate only turns it into
JS calls and sends the core's `log` records to the console.

- `src/lib.rs`: `boot(config_json, log_level?)`; `connect(on_frame, on_closed) -> Connection`
  (`send(frame)`, `close()`): one RPC connection on the core's own loop (`api/rpc_session.rs`),
  so `ping`, `request.cancel`, `events.watch` and live queries behave as on the native socket;
  `dispatch(frame_json) -> Promise<string>` (one frame outside any connection, for the smoke
  test); `on_panic(callback)` (the panic message, before the module aborts); `panic_for_test`;
  the language host channel: `register_language_host(call)` (the page's host, once),
  `register_language_loader(call)` (the install path's loader — `local-language.ts`'s
  `loadFetchedLanguage`), `register_boot_progress(call)` (the boot's `boot-progress`
  events, replayed from the latest), `registerLanguage(address, exports)` and
  `isLanguageRegistered(address)` (synchronous host functions a language callback may
  re-enter mid-call).
- `js/` (erasable TypeScript: Node runs it as it is; a bundler builds the browser side):
  `WorkerSocket.ts` (`WorkerHost`, and the WebSocket surface `ApiClient` uses: each socket is
  one connection), `worker.ts` (the Worker's side), `node.ts` + `node-worker.ts`
  (`worker_threads`), `browser.ts` + `browser-worker.ts` (a module Worker; `startTabExecutor` shares one Worker per
  origin), `multitab.ts` (Web Locks leader election, liveness pings and tab-lock-steal takeover
  (`steal` and `signal` exclude each other — a steal is unabortable) of a frozen leader — only
  the tab lock is stolen; the Worker's storage lock never is (`browser-worker.ts`) — and the
  BroadcastChannel relay followers' sockets take; `tests/web-executor/multitab.test.mjs`), `protocol.ts`
  (the messages), `language-host.ts` (the page's languages behind the fixed export table;
  `serveCore` registers the host at boot, and the one test fixture only when the boot
  message's `testFixture` asks for it — `node.ts`'s test option, never a production boot),
  `local-language.ts` (the `ad4m:host` implementation every loaded bundle calls, plus
  `loadLocalLanguage`/`loadFetchedLanguage` — the loader `register_language_loader` points
  at), `hwc/` (the opt-in holo-web-conductor zero-arc bridge: `conductor.ts` runs in the
  Worker — linker WebSocket, SAB fetch/sign proxies, publish — and spawns
  `ribosome-worker.ts` as a nested module Worker for the zome calls; `keys.ts`,
  `memory-storage.ts`; Node runs the sources, the browser bundler builds
  `hwc-conductor.js` + `ribosome-worker.js` as two entries of the package), `language-globals.ts` (the realm globals installed before any bundle evaluates:
  `Buffer`, and the `HTMLElement`/`document`/`customElements`/`window` stubs native's
  `language_bootstrap.js` gives each language isolate — imported for effect by
  `local-language.ts`), `ad4m-host-shim.mjs` (the module a fetched bundle's bare `ad4m:host` specifier is
  rewritten to; `?key=<address>` keys the host lookup and gives each address its own cached
  shim), `worker-assets.ts` (the real URL of each file the Worker resolves beside its script,
  for when the script is a blob: URL — how Connect loads a package or cross-origin worker.js, passed explicitly since a blob: URL is no base; the names
  come in `browser.ts`'s `assets` Worker option; `tests/web-executor/worker-assets.test.mjs`).
  `new Ad4mClient(url, '', { webSocketImpl: host.WorkerSocket })`.
- The boot seed (`config.seed`, `BootSeed` in `rust-executor/src/web/boot.rs`): the same
  keys as the native `BootstrapSeed` plus `languageSettings` (per-language settings by
  address, what the `languageSettings()` host call answers — `{"storagePath": "<dir>"}`
  gives a store language its shared dir). `languageLanguageBundle` is the trust root,
  evaluated directly at the system-language load and never fetched; the seed's system
  addresses (`agentLanguage`, `neighbourhoodLanguage`, `perspectiveLanguage`) and
  `knownLinkLanguages` install by address through it at boot, in the background, each on
  its own install record — `agent.generate`/`unlock` do not wait on the load; a call that
  needs one language waits on that language's record (`wait_language_ready`, timed).
  `languageLanguageOnly` scopes it to the language language alone. A boot
  with no seed: no system languages, and install-by-address errors when asked.
- The `holochain` object of the boot config (`config.holochain`, `BootHolochain`
  in `rust-executor/src/web/boot.rs`; a `holochain.configure` worker op can also
  set it later): its presence opts the HWC bridge in — the `holochain*` host
  calls (`ad4m-host-shim.mjs` → `local-language.ts`'s `hwc()`) lazily import the
  bridge on first use and spawn the ribosome worker; absent, they answer the
  same not-available error as before. `linkerUrl`/`linkerWsUrl` point at an
  h2hc-linker (the ws URL derives from `linkerUrl` when absent), `bootstrapUrl`
  is the deployment's k2 bootstrap the linker consumes. All optional: `{}`
  runs a local chain with no DHT. Nothing of the bridge reaches `worker.js`:
  `local-language.ts` imports it through a runtime specifier, so the bundle's
  size is unaffected.
- The web RPC surface (`rust-executor/src/api/mod_wasm.rs`): `agent.*`, `perspective.*`,
  `expression.*` (the native handlers: `get`, `getRaw`, `getMany`, `create` run on the
  channel-backed languages; `interact`/`interactions` answer that interactions are not
  available in the web executor), `language.get` and `language.applyTemplate` (the only
  `language.*`: install-by-address — `languages_ws` points at `languages_ws_wasm.rs`
  there), `runtime.linkLanguageTemplates`, the native `neighbourhood.*` set (`join`,
  `publish` and the telepresence family), and `ai.*` (the real `ai_service` compiles:
  endpoint and model registration, `ai.prompt`, `ai.embed`, transcription streams — the
  OpenAI-compatible providers reach their model servers with `fetch` from the Worker;
  `ai.local*` and `ai.session*` stay stubbed — a tab runs no model server and has no
  harness). A transcription utterance feed is the `ai.transcriptionFeed` worker op
  (`web/ai.rs`), not an HTTP route. The other methods the SDK knows answer 501
  "not supported in the web executor" (`unsupported_wasm.rs`); the modules
  `no_handlers!` lists register nothing of their own, and a method name outside the SDK
  answers method-not-found. Calls into a language itself (`expressionGet`, commits) are
  host-channel calls, not RPCs: ordered calls run one at a time per language while the
  exports native marks `CallKind::Concurrent` run beside them, up to
  `MAX_CONCURRENT_CALLS` (`rust-executor/src/web/languages/mod.rs`).
- Install-by-address (`rust-executor/src/web/languages/install.rs`, native
  `languages/mod.rs`): two trust paths. Hash-only (`install_language`: joins, the seed's
  pins, `knownLinkLanguages`) checks only that the fetched source hashes to the requested
  address — the CID is the pin. The trusted path (`language.get` → `language_by_address`)
  needs a meta expression whose proof verifies and whose author is trusted (the seed's
  `trustedAgents`, the runtime's trusted agents, or the executor's own DID), or a
  templated meta whose template source a trusted author signed and whose applied params
  produce the requested address; the meta must name the requested address and on both
  paths the fetched bytes must hash to it — a store that answers a request for A with B's
  valid meta+bundle is refused. One install record per address dedups concurrent
  installs, a `Failed` one re-runs on the next caller, and a `get` that lands while the
  record is `Running` waits it out: the loader registers a bundle before `init` runs
  (init-time emits must route), so `is_registered` is not "loaded". Every attempt imports
  under its own `data:` specifier, so a retry after a failed init gets a fresh module —
  the failed one sits in the ESM cache for good.
- Storage file IO (`readStorageFile`/`writeStorageFile` in `local-language.ts`): scoped
  to the language's own directory — the `storagePath` the seed's `languageSettings`
  names (the operator's grant, never the bundle's words). A path that resolves outside
  it, absolute or through `..`, is refused; a language whose settings name no
  `storagePath` gets no file IO at all. The calls are synchronous in the host contract,
  so they need a synchronous fs — Node's builtin under `worker_threads` and the test
  harness; where `process.getBuiltinModule` is absent they throw the not-available
  error, and a store language runs on its in-memory KV mode.
- A panic aborts the module: the Worker catches the `RuntimeError`, posts `dead` with the
  panic message, and every socket closes 1011 with it; later sockets close at once the
  same way.
- Build: `bash scripts/web-executor/build.sh [node|web]` (release, wasm-bindgen CLI of the
  lockfile's version, `wasm-opt -Oz` when installed). Glue in `pkg/` (not committed).
- Tests (after `build.sh` and `cd core && pnpm run build`): `node tests/web-executor/smoke.mjs`
  (six calls, `6/6 ok`; `SMOKE_IDLE_MS=10000` counts timer wake-ups),
  `client.test.mjs` (`Ad4mClient` through the Worker, `5 passed`), `worker-death.test.mjs`,
  `language-host.test.mjs` (the host contract: registration, the export table, the
  storage-path scoping), and — it also needs `cd link-server && npm run build` —
  `language-install.test.mjs` (install by address, the trust refusals, pending-init and
  failed-init semantics, neighbourhood publish/join and link sync over the repo's
  link-server).
- Real browser (headless Chromium, playwright-core): `bash scripts/web-executor/e2e.sh`
  (`tests/web-executor/e2e/`: reload on OPFS, the two-tab leader change, a frozen leader
  flagged `unresponsive` and taken over (the page busy-blocks on a SharedArrayBuffer a
  pre-armed Worker flips on a broadcast — `?coi=1` gets the isolation that needs), two browser
  contexts, a neighbourhood through the link-server, the Connect boot paths). Not run by CI:
  no CI job provisions a Chromium browser; run locally. Expected result: 10 pass, 0 skipped —
  the brotli shim (`js/brotli-shim.ts`) supplies Wasm brotli where
  `CompressionStream('brotli')` is unavailable, so the neighbourhood test no longer skips.
- Persistence: in a browser the agent file and profiles are written through to IndexedDB
  (`file-store.ts`), and the database (perspectives, links) lives in OPFS SAHPool, else an
  IndexedDB snapshot (`rust-executor/src/web/db.rs`). A reload keeps the agent (locked
  until `agent.unlock`), its perspectives and links; `{"files": null}` in the Worker's name
  keeps the files in memory only. Under Node `startWebExecutor({ files: dir })` does the
  same with a directory.
- The page is the operator (no token, decision 6): every socket is the operator; any script on the page
  can call anything.
- Brotli fallback (`js/brotli-shim.ts`): where the Worker has no brotli in
  `CompressionStream` (Chromium), `browser-worker.ts` gives the languages a Wasm one
  (brotli-wasm 3.0.1, Apache-2.0: the Rust `brotli` crate compiled to Wasm, not Google's C
  library; `js/package.json`: `cd web-executor/js && npm ci`). Decompression streams in
  64 KiB steps and errors past 32 MiB (`maxDecompressedBytes`): input comes from other room
  members, so a brotli bomb must not fill the Worker. Its
  `brotli_wasm_bg.wasm` (1.06 MB, 0.50 MB gzip) must be served next to the Worker's script —
  or through the `assets` redirect (`worker-assets.ts`) when the script is a blob: URL; it
  is fetched on the first brotli stream only. Do not change a language bundle to avoid
  brotli: the bundle hash is the language address. Test: `node --test
  tests/web-executor/brotli-shim.test.mjs` (shim ↔ Node zlib, both ways; a 211 B → 256 MiB bomb).
- Native: `#![cfg(target_arch = "wasm32")]` and wasm32-only dependencies, so an empty lib.
- Do not put JS types into `rust-executor`: they stay here and in `src/web/`.
