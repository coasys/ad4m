# RPC API

The **RPC API** is one WebSocket per client at `GET /api/v1/ws?token=…`. The client sends `{ id, type, params }`; the executor answers `{ id, result }` or `{ id, error: { code, message } }`. The web executor (wasm32) serves the same protocol in process: a page's `WorkerSocket` hands frames to the same message loop, with no HTTP upgrade ([Web executor transport](../executor/web/transport.md)). In a tab that is not the leader of its origin, the `WorkerSocket` sends the frames over a BroadcastChannel to the leader tab's Worker ([Executor data](../executor/data.md)). The same socket carries the [events](events.md) that the client asked for and the updates of its [live queries](../../perspectives/querying/live-queries.md). The web handler map dispatches `agent.*` and `perspective.*` methods alongside the inline connection controls. The native `HandlerMap` registers about 240 methods in eleven namespaces: `agent`, `user`, `identity`, `perspective`, `neighbourhood`, `language`, `expression`, `runtime`, `ai`, `hosting` and `sfu`.

**Why:** One socket carries calls, events and live-query updates. A client authenticates once, with the `?token=` of its socket URL (on the web executor, the token its `WorkerSocket` URL carries; an empty one is the operator), and the executor checks the session again on each call. A session that ends while the socket is open (expired or revoked) closes it with 1008 on native and web alike. Each method registers its params and result types (`map.method::<P, R>`), and a unit test writes the TypeScript contracts from them. When the committed contracts are stale, that unit test fails (`committed_sdk_rpc_methods_are_current` in [tests/handler_table_tests.rs](../../../rust-executor/src/api/tests/handler_table_tests.rs)). At run time, dispatch still refuses params that do not fit a contract (400). There is no version negotiation: clients ship with the executor of the same revision.

**Parent:** [Executor interfaces](README.md)

<details><summary>How it works</summary>

1. Upgrade: `ws_rpc::ws_rpc` opens a `RequestContext` from `?token=` ([Sessions](../access/sessions.md)). A refused token closes the socket (1008, or 1013 when locked). The executor sends a WebSocket ping every 20 s and ends a connection whose client sent no frame for 60 s, or longer while a large write can still be on its way to it (`Liveness` in `ws_rpc.rs`).
2. Each message: the executor answers inline control messages (`ping` with `pong`, `events.watch`, `events.unwatch`, `request.cancel`) at once. Any other message runs `Session::check()` (a failure answers 401 and closes the socket), then `HandlerMap::dispatch(type, params, ctx)`. Dispatch answers 404 for an unknown method and 400 for params that do not fit the method's contract.
3. Dispatch runs the method's guard: its capability, if it has one (403), then its rule (403, or 404 for a resource that is missing or not the caller's) ([Access checks](../access/checks.md)). Then the handler runs and returns JSON. Errors are `WsRpcError { code, message }` with HTTP-like codes (400, 401, 403, 404, 499 cancelled, 500, 501).
4. Method flags: `.read()` marks an idempotent method, which the SDK retries after a reconnect. `.long()` marks a method that runs for minutes; the SDK waits 20 minutes for it instead of 30 seconds. `.or_null()` answers `null` in place of 404. `.guard(..)` sets the method's guard; the executor does not start with a method that has none. `.local_only()` answers 403 after the guard unless the caller is the operator on this machine. A custody session meets its own method list in place of both ([Custody channel](../identity/person-identity/client-flows/custody-channel.md)).
5. Events: the socket gets none until `events.watch`. Each delivered event runs `Session::check()` again and must pass `Session::may_receive`: the session is in the event's audience and holds its capability ([Events](events.md)). The exception is a custody session: it holds no capability and receives the events of `Audience::LocalOperator` ([Access checks](../access/checks.md)).
6. One message loop, two transports: `rpc_session::serve` reads frames, answers the control messages, dispatches calls, sends events and cancels on close, and it keeps the connection stats (`ConnStats`). Native `ws_rpc` feeds it from the axum socket and writes its frames back, with WebSocket pings and `Liveness`. The web executor's `web/session.rs` feeds it from the page (`connect`, `Socket`) and hands each frame to a callback. It has no WebSocket ping and no idle timeout. Both writers count each frame sent and pop the ping queue when a `pong` leaves. The loop's log target is `rust_executor::api::ws_rpc`.
7. Live queries (`perspective.subscribe`, with a client-made subscription id and one of `sparql` or `model`) belong to the RPC connection that opened them and end when it closes. Closing drops the calls that still open one, and `user.loginWithKey`. It also stops the evaluation of any call that runs a query, such as `perspective.querySparql`. Other calls keep running after the socket closes. If the session ends instead (expiry or revocation), the connection also drops every other call in flight. One connection runs at most 8 of these opens at once (`MAX_OPENING_LIVE_QUERIES`). The client repairs a gap with `perspective.resyncSubscription` and ends a live query with `perspective.disposeQuery` ([Live queries](../../perspectives/querying/live-queries.md)).

Other routes in the same axum server:

| Route | Purpose |
|---|---|
| `GET /` | open executor info: name, version, WebSocket path |
| `POST /api/v1/ai/transcription/feed` | binary audio feed for a transcription stream |
| `/v1/*`, `/api/v1/openai/v1/*` | OpenAI-compatible chat, embeddings, audio, realtime over `AIService` |
| `GET /health` | open health check |
| `GET /metrics` | resource counters, Prometheus text; the operator only ([metrics.rs](../../../rust-executor/src/api/metrics.rs)) |
| `POST /internal/shutdown` | hosting service, `INTERNAL_API_TOKEN` |

Listeners: cleartext on `127.0.0.1:port` (or `0.0.0.0` with `localhost: false`). With TLS configured, HTTPS/WSS listens on `0.0.0.0:tls_port`, and the cleartext listener stays on `127.0.0.1`.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/api/mod.rs](../../../rust-executor/src/api/mod.rs): routes, `listener_router`, `bind_api_listeners`, `start_server`.
- [rust-executor/src/api/rpc_session.rs](../../../rust-executor/src/api/rpc_session.rs): the shared message loop: `serve`, `Connection`, control messages, cancellation, `ConnStats`.
- [rust-executor/src/api/ws_rpc.rs](../../../rust-executor/src/api/ws_rpc.rs): the native socket: upgrade, writer, pings, `Liveness`.
- [rust-executor/src/web/session.rs](../../../rust-executor/src/web/session.rs): the web executor's in-process transport (`connect`). [Web executor transport](../executor/web/transport.md).
- [rust-executor/src/api/ws_handler.rs](../../../rust-executor/src/api/ws_handler.rs): `HandlerMap`, `method`, `read`, `long`, `or_null`, `guard`, `dispatch`, `WsRpcError`, `build_handler_map`.
- [rust-executor/src/api/guards.rs](../../../rust-executor/src/api/guards.rs): `Guard`; the guard of every method is the generated table in [api/AGENTS.md](../../../rust-executor/src/api/AGENTS.md).
- [rust-executor/src/api/agent_ws.rs](../../../rust-executor/src/api/agent_ws.rs), [users_ws.rs](../../../rust-executor/src/api/users_ws.rs), [perspectives_ws.rs](../../../rust-executor/src/api/perspectives_ws.rs), [runtime_ws.rs](../../../rust-executor/src/api/runtime_ws.rs) and the other `*_ws.rs`: one file per namespace, plus [agent_session_ws.rs](../../../rust-executor/src/api/agent_session_ws.rs) for `perspective.runAgent`.
- [rust-executor/src/api/events_ws.rs](../../../rust-executor/src/api/events_ws.rs), [event_interest.rs](../../../rust-executor/src/api/event_interest.rs): events ([Events](events.md)).
- [rust-executor/src/api/types.rs](../../../rust-executor/src/api/types.rs): request and response structs (ts-rs).
- [rust-executor/src/api/tests/handler_table_tests.rs](../../../rust-executor/src/api/tests/handler_table_tests.rs): writes `RpcMethods.ts` and `Events.ts`, fails when they are stale.
- [core/src/generated/api/](../../../core/src/generated/api): the generated contracts (`pnpm run generate:api-types` in `core/`).
- [rust-executor/src/api/openai_compat/](../../../rust-executor/src/api/openai_compat): the OpenAI-compatible routes, and the interpretation harness's bridge (`harness_bridge.rs`) and tool grammar (`tool_grammar.rs`).

</details>
