# Web executor transport

A page talks to the [web executor](README.md) with `Ad4mClient` and a `WorkerSocket`. Each socket is one operator connection on `rpc_session::serve`, the same message loop as the native WebSocket. There is no HTTP upgrade.

**Why:** The TypeScript client already speaks the [RPC API](../../interfaces/rpc-api.md). `WorkerSocket` has the WebSocket methods that the client calls. The URL and the token are not used. The connection is the operator, as [boot](boot.md) opens it.

**Parent:** [Web executor](README.md)

<details><summary>How it works</summary>

1. `startWebExecutor` starts a Worker and posts `{op: 'boot'}`. The Worker boots the core and posts `{op: 'ready'}`. A Worker that does not boot is stopped, and the start fails. While it boots it posts `{op: 'progress', progress}` — the boot phase it is in and the boot's per-language installs — which the host keeps as `progress` and reports on `onProgress`; in a shared tab the booting tab reports it from the host's creation (`startLeader` gets an attach hook, `startWebExecutor` an `onHost` option) and relays it to every follower, also before it announces: a tab that opens mid-boot gets the latest update in answer to its `hello`, then each update live (`multitab.ts`). Node uses `worker_threads` (`node.ts`, `node-worker.ts`). A browser page uses a module Worker (`browser.ts`, `browser-worker.ts`).
2. The client is `new Ad4mClient(url, '', { webSocketImpl: host.WorkerSocket })`. The socket stores the URL the client builds and does not send it to the core. `connect` opens `RequestContext::open` with an empty token and `ListenerReach::Loopback`, and a new `connection_id` (a UUID). A `connect` before `boot` fails with `the web executor is not booted`. A `connect` that arrives while the Worker is still booting waits until `ready`.
3. The host's `cid` is one socket. Frames go in as `{op: 'send', cid, text}` and come back as `{op: 'frame', cid, text}` (a reply, a `pong` or an event). `{op: 'close', cid}` ends that connection. Closing a connection ends its live queries and cancels calls that are still opening one, and it cancels `user.loginWithKey`. The core drains the other calls. A closed `WorkerSocket` drops their replies. The socket opens and closes on a later task, so the client sets its handlers first.
4. Beside the sockets, `{op: 'call', call, args}` runs a worker op (`localLanguage.load`, `linkLanguage.attach`, `files.flush`, `storage.status`, `worker.close`, `ai.transcriptionFeed` — the utterance bytes of a transcription stream, the web executor's half of native's `POST /api/v1/ai/transcription/feed`) answered as `{op: 'reply'}`. A small set is early — answered at any time, booted or not: `agent.peek` reads the stored agent file (so a locked agent's prompt does not wait on the boot), `executor.status` reports version, commit and per-language state, `log.tail` the Worker's console tail (each line capped at 2 KiB, 300 lines). In a shared tab the booting tab sends every op to its own Worker before it leads: these three answer at once (`multitab.ts` `EARLY_OPS`), the rest wait there for `ready`; the relay to a leader would hold them until a leader announces, which this tab does only after its boot. Ops and sockets from before the tab's Web Lock grant (Connect calls `agent.peek` right after `startTabExecutor`) wait on the relay; the grant moves them, unsent and unclosed, to the tab's own Worker as soon as it exists. An op already sent to a leader stays there, except an early read, which retries once on this tab's Worker if the relay fails it. While the Worker boots, every other message — frames and the rest of the ops — queues until `ready`.
5. The message loop is the [RPC API](../../interfaces/rpc-api.md). This transport sends no WebSocket protocol ping. It does not close an idle connection. The socket class declares `noSilentDrop`: the client's ping, silence-probe and network-change redial do not run on it — silence there is a busy executor (a booting Worker answers nothing), and every end arrives as a close.
6. Each phase change also logs `[ad4m boot] phase X took N ms` to the Worker's console (the wasm fetch/instantiate logs its own failure with the URL and the error); the page logs `worker started` / `worker failed`. `log.tail` keeps the last lines for Connect's diagnostics copy.
7. A panic aborts the Wasm module. The Worker posts `{op: 'dead', reason}`. Every open socket closes with code 1011 and that reason. A later socket closes the same way. When the host stops the Worker, sockets close with code 1001.

`dispatch` stays the one-frame entry for the smoke test. It stands outside a connection ([Web executor boot](boot.md)).

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/web/session.rs](../../../../rust-executor/src/web/session.rs): `connect`, `Socket`. The writer calls `ConnStats::sent` and `ConnStats::pong_left`.
- [rust-executor/src/api/rpc_session.rs](../../../../rust-executor/src/api/rpc_session.rs): `serve`, `Connection`, `ConnStats`, `PONG`. The [RPC API](../../interfaces/rpc-api.md) owns this loop.
- [web-executor/src/lib.rs](../../../../web-executor/src/lib.rs): wasm-bindgen `connect`, `Connection`, `on_panic`. Empty on native.
- [web-executor/js/protocol.ts](../../../../web-executor/js/protocol.ts): the host and Worker messages. `CLOSE_DEAD` is 1011.
- [web-executor/js/WorkerSocket.ts](../../../../web-executor/js/WorkerSocket.ts): `WorkerHost` and `WorkerSocket`.
- [web-executor/js/worker.ts](../../../../web-executor/js/worker.ts): `serveCore`, one core connection per `cid`.
- [web-executor/js/node.ts](../../../../web-executor/js/node.ts), [node-worker.ts](../../../../web-executor/js/node-worker.ts): the Node host and its Worker.
- [web-executor/js/browser.ts](../../../../web-executor/js/browser.ts), [browser-worker.ts](../../../../web-executor/js/browser-worker.ts): the browser host and its module Worker.
- [tests/web-executor/client.test.mjs](../../../../tests/web-executor/client.test.mjs): `Ad4mClient` through a Worker, and two sockets with their own `events.watch` filters.

</details>
