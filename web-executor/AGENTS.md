# web-executor/ — agent guide

The web executor's entry crate: `ad4m-executor` built for wasm32 behind wasm-bindgen exports,
and `js/`, which runs it in a Worker behind a WebSocket the unchanged `Ad4mClient` takes. The
core side is `rust-executor/src/web/` (`boot.rs`, `session.rs`); this crate only turns it into
JS calls and sends the core's `log` records to the console.

- `src/lib.rs`: `boot(config_json, log_level?)`; `connect(token, on_frame, on_closed) -> Connection`
  (`send(frame)`, `close()`): one RPC connection on the core's own loop (`api/rpc_session.rs`),
  so `ping`, `request.cancel`, `events.watch` and live queries use the native socket protocol. Unlike native, the Worker
  runs SPARQL evaluation inline and cannot process cancellation until it returns.
  `on_panic(callback)` (the panic message, before the module aborts). Feature `test-hooks`
  only (`build.sh node test`, glue in `pkg/node-test`): `panic_for_test`. A release build
  has no test-only export.
- `js/` (erasable TypeScript: Node runs it as it is; a bundler builds the browser side):
  `WorkerSocket.ts` (`WorkerHost`, and the WebSocket surface `ApiClient` uses: each socket is
  one connection), `worker.ts` (the Worker's side), `node.ts` + `node-worker.ts`
  (`worker_threads`), `browser.ts` + `browser-worker.ts` (a module Worker), `protocol.ts`
  (the messages). `new Ad4mClient(url, '', { webSocketImpl: host.WorkerSocket })`.
- A panic aborts the module: the Worker catches the `RuntimeError`, posts `dead` with the panic
  message, and every socket closes 1011 with it; later sockets close at once the same way.
- Build: `bash scripts/web-executor/build.sh [node|web]` (release, wasm-bindgen CLI of the
  lockfile's version, `wasm-opt -Oz` when installed). Glue in `pkg/` (not committed).
- Node tests need Node >= 22.18 (default TypeScript stripping; `node.ts` refuses older).
- Tests (after `build.sh` and `cd core && pnpm run build`): `node tests/web-executor/smoke.mjs`
  (six calls, `6/6 ok`; `SMOKE_IDLE_MS=10000` counts timer wake-ups),
  `client.test.mjs` (`Ad4mClient` through the Worker, `7 passed`), `worker-death.test.mjs`
  (needs `build.sh node test`), `worker-socket.test.mjs` (the WebSocket surface
  `ApiClient` uses, no Wasm: `7 passed`).
- In memory only: a reload starts with no agent and no perspectives. A socket's
  token (`?token=` in its URL) selects its session, as on native; an empty token is the
  operator, so a script on the page without a token can call anything.
- Native: `#![cfg(target_arch = "wasm32")]` and wasm32-only dependencies, so an empty lib.
- Do not put JS types into `rust-executor`: they stay here and in `src/web/`.
