# Gateway

The **gateway** (`ad4m-executor gateway`) is the front door of hosted executors. It is isomorphic with a self-hosted executor: a client dials `<instance>.<base domain>` as it would dial its own executor, with the same URLs and the executor's own credential, and the gateway finds the node that runs that instance and relays HTTP and WebSocket through the node's proxy. It checks no token of its own. It runs only when its command runs.

**Why:** Clients should not know which node runs their executor. The gateway holds that knowledge and nothing else, so the executors stay as they are: the instance executor's own authentication applies to everything the gateway forwards, and the SDK's own reconnect handles a move.

**Parent:** [Executor](README.md)

<details><summary>How it works</summary>

1. **Routing is by host name.** The instance is the first label of `Host` under `--base-domain` (`acme.hosted.example` is instance `acme`; the label must be a valid instance name). A path prefix would change every URL the SDK builds from the executor's origin; the host leaves them unchanged. The node is started with the same base domain (`ad4m-executor node --base-domain`) and gives each instance `https://<instance>.<base domain>` as its public origin, the audience of a key login. The bare base domain serves only `GET /metrics`. Any other host is `404`.
2. Everything else is forwarded unchanged to `<proxy>/t/<instance><path and query>`: method, headers, body, the `Authorization` header and the executor's `?token=`. `Host` and hop-by-hop headers are dropped, and `X-Forwarded-For` is set to the client's address, so per-address limits of the executor see the client and not the gateway. The gateway never reads or removes a credential.
3. The router asks the directory `Resolve`, or `Activate` when no node holds the instance, and keeps the node, its proxy address and the epoch. The directory knows only registered instances: an unknown one is `404` (`not_found`) and nothing is placed or started. `421` (the node's fence or an instance not running), `410` (drained) or a node that cannot be reached drops the cache entry and asks again.
4. A call that finds no node ready is **held**: instance `Starting`, `Moving`, `FailedOver`, or no node with room. The router asks again with a backoff until the hold deadline (`--hold-ms`, default 5 s) and then ends the call `429 overloaded` with the reason (`starting`, `moving`, `failed_over`) and `Retry-After`. No call waits without bound. A `held` instance (stopped for billing, [directory](directory.md)) is not a wait: the call ends at once with `423 held`.
5. HTTP bodies are held (8 MiB at most) so the call can go again; responses stream.
6. A WebSocket connects upstream before the gateway accepts the client's upgrade, so a hold past the deadline is a `429`. The gateway then relays frames both ways and keeps nothing of them.
7. When the upstream is lost without a client close (end of stream, an error, or a close with 1001, 1012 or 1013), the gateway forgets the route and closes the client's socket with 1012. The SDK reconnects on any close, sends its event watch again and opens its live queries again (`core/src/apiClient.ts` `_onOpen`, `core/src/perspectives/LiveQuery.ts` `onReconnect`); the new connection is held until the new node is ready. The new node has unlocked the instance's agent by then ([node agent](node-agent.md)), so the client unlocks nothing. Any other close of the executor (such as 1008 for an unknown credential) passes to the client.
8. `GET /metrics` on the bare base domain needs the bearer in `AD4M_GATEWAY_METRICS_TOKEN` (no such route without it). It renders the gateway's counters (`ad4m_gateway_*`: connections, holds by reason, retries, overloaded). An instance's own metrics are its executor's `/metrics` at its own host.
9. The gateway's token for the directory (`AD4M_DIRECTORY_GATEWAY_TOKEN`) is only in the environment.
10. **Shard mode** (`GatewayConfig.shard`, set by code, not by a flag): a WebSocket is not relayed but routed per call, by the perspective the call names, to the instance that holds it ([space shards](space-shards.md)).

</details>

<details><summary>Where in the code</summary>

- [gateway/mod.rs](../../../rust-executor/src/gateway/mod.rs): `GatewayServer`, `GatewayConfig`, host routing (`target_of`), the HTTP proxy, `/metrics`, `GatewayError`.
- [gateway/router.rs](../../../rust-executor/src/gateway/router.rs): `NodeRouter`, `HoldReason`, the epoch cache.
- [gateway/session.rs](../../../rust-executor/src/gateway/session.rs): the WebSocket relay and the 1012 close.
- [gateway/shard.rs](../../../rust-executor/src/gateway/shard.rs): shard mode, the per-call router.
- [gateway/fanin.rs](../../../rust-executor/src/gateway/fanin.rs): `Metrics`.
- [gateway_cmd.rs](../../../cli/src/gateway_cmd.rs): the `gateway` command. [tests/gateway.rs](../../../cli/tests/gateway.rs): the tests and the measurements.
- The directory it asks: [Tenant directory](directory.md). The proxy it dials: [Node agent](node-agent.md).

</details>
