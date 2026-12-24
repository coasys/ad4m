# Web executor transport

A page talks to the [web executor](README.md) with `Ad4mClient` and a `WorkerSocket`. Each socket is one connection on `rpc_session::serve`, for the token in its URL, the same message loop as the native WebSocket. There is no HTTP upgrade.

**Why:** The TypeScript client already speaks the [RPC API](../../interfaces/rpc-api.md). `WorkerSocket` has the WebSocket methods that the client calls. The token in the URL selects the session, by the same call as on the native socket, so one auth rule holds on both transports. An empty token is the operator.

**Parent:** [Web executor](README.md)

<details><summary>How it works</summary>

1. `startWebExecutor` starts a Worker and posts `{op: 'boot'}`. In a browser, the default Worker starts with the constant options `{type: 'module'}`, because Vite only finds the Worker when its options are constant. So the host first posts `{op: 'identity', name, persist}`: the executor name and whether its storage persists across reloads. `browser-worker.ts` consumes this message itself; it never reaches the core protocol. If no `identity` message comes, the Worker reads a JSON value from its Worker `name` instead (the `workerUrl` path still passes the name in the Worker options). The Worker boots the core and posts `{op: 'ready'}`. A Worker that does not boot is stopped, and the start fails. While it boots it posts `{op: 'progress', progress}` — the boot phase it is in and the boot's per-language installs — which the host keeps as `progress` and reports on `onProgress`; in a shared tab the booting tab reports it from the host's creation (`startLeader` gets an attach hook, `startWebExecutor` an `onHost` option) and relays it to every follower, also before it announces: a tab that opens mid-boot gets the latest update in answer to its `hello`, then each update live (`multitab.ts`). Node uses `worker_threads` (`node.ts`, `node-worker.ts`). A browser page uses a module Worker (`browser.ts`, `browser-worker.ts`).
2. The client is `new Ad4mClient(url, '', { webSocketImpl: host.WorkerSocket })`. The socket reads the `?token=` of the URL the client builds and sends it in `{op: 'connect', cid, token}`. `connect` opens `RequestContext::open(token, &None, ListenerReach::Loopback)`, as `api/auth.rs` does, and a new `connection_id` (a UUID). A token that opens no session gets the socket's open and then the close native sends: 1008, or 1013 for a locked wallet. The direct core `connect` export before `boot` throws `{code: 1011, reason: 'the web executor is not booted'}`. The Worker queues incoming `connect` messages until successful boot.
3. The host's `cid` is one socket. Frames go in as `{op: 'send', cid, text}` and come back as `{op: 'frame', cid, text}` (a reply, a `pong` or an event). `{op: 'close', cid}` ends that connection. Closing a connection ends its live queries and cancels calls that are still opening one, and it cancels `user.loginWithKey`. The core drains the other calls. A closed `WorkerSocket` drops their replies. The socket opens and closes on a later task, so the client sets its handlers first.
4. The message loop is the [RPC API](../../interfaces/rpc-api.md). This transport sends no WebSocket protocol ping. It does not close an idle connection. The socket class declares `noSilentDrop`: the client's ping, silence-probe and network-change redial do not run on it — silence there is a busy executor (a booting Worker answers nothing), and every end arrives as a close.
5. A panic aborts the Wasm module. The Worker posts `{op: 'dead', reason}`. Every open socket closes with code 1011 and that reason. A later socket closes the same way. When the host stops the Worker, sockets close with code 1001.

No other RPC frame enters the core: the smoke test and the wasm tests use `connect` too. The page also makes host calls (`{op: 'call'}`), which the Worker answers itself. The `panic_for_test` export exists only in a `test-hooks` build; a release core recognizes the `panic-for-test` op and ignores it.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/web/session.rs](../../../../rust-executor/src/web/session.rs): `connect`, `Socket`. The writer calls `ConnStats::wrote`, as the native writer does.
- [rust-executor/src/api/rpc_session.rs](../../../../rust-executor/src/api/rpc_session.rs): `serve`, `Connection`, `ConnStats`, `PONG`. The [RPC API](../../interfaces/rpc-api.md) owns this loop.
- [web-executor/src/lib.rs](../../../../web-executor/src/lib.rs): wasm-bindgen `connect`, `Connection`, `on_panic`. Empty on native.
- [web-executor/js/protocol.ts](../../../../web-executor/js/protocol.ts): the host and Worker messages. `CLOSE_DEAD` is 1011.
- [web-executor/js/WorkerSocket.ts](../../../../web-executor/js/WorkerSocket.ts): `WorkerHost` and `WorkerSocket`.
- [web-executor/js/worker.ts](../../../../web-executor/js/worker.ts): `serveCore`, one core connection per `cid`.
- [web-executor/js/node.ts](../../../../web-executor/js/node.ts), [node-worker.ts](../../../../web-executor/js/node-worker.ts): the Node host and its Worker.
- [web-executor/js/browser.ts](../../../../web-executor/js/browser.ts), [browser-worker.ts](../../../../web-executor/js/browser-worker.ts): the browser host and its module Worker.
- [tests/web-executor/worker-socket.test.mjs](../../../../tests/web-executor/worker-socket.test.mjs): the WebSocket surface `ApiClient` uses (`readyState`, `send` before open and after close, `onerror` before an unclean close, the token), on a recording host.
- [tests/web-executor/client.test.mjs](../../../../tests/web-executor/client.test.mjs): `Ad4mClient` through a Worker, two sockets with their own `events.watch` filters, an app token refused a call the operator makes, and a bad token closed with 1008.

</details>
