# Gateway

The **gateway** (`ad4m-executor gateway`) is the front door of hosted executors. A client presents a platform access token; the gateway checks it once, finds the node that runs the token's tenant and relays the client's HTTP and WebSocket through that node's proxy. It runs only when its command runs.

**Why:** Clients should not know which node runs their executor, and a move or a failover should not end their socket. The gateway holds that knowledge and the subscriptions, so the executors stay as they are: the tenant executor's own authentication still applies to everything the gateway forwards.

**Parent:** [Executor](README.md)

<details><summary>How it works</summary>

1. The token is a compact JWS (`alg` `EdDSA`, `typ` `at+jwt`, a `kid`) with `iss`, `aud`, `sub`, `did`, `sid`, `jti`, `iat` and `exp`. The gateway checks it against the JWKS file of Ed25519 keys given in its config, read once at start: the signature, the `kid`, `typ`, `iss`, `aud`, and `exp` and `iat` with a small skew. `sub` is the tenant. A bad token ends the call `401`.
2. The token comes in `Authorization: Bearer`, or in the `access_token` query parameter, which a browser can set on a WebSocket. The parameter is not named `token` because the executor's own `?token=` is for the executor. The gateway removes the platform token from what it forwards, and the `Authorization` header with it when the token came in the header. A token in a URL can end up in the access log of a proxy in front of the gateway.
3. The router asks the directory `Resolve`, or `Activate` when no node holds the tenant, and keeps the node, its proxy address and the epoch. A request goes to `<proxy>/t/<tenant>/<path>`. `421` (the node's fence), `410` (drained) or a node that cannot be reached drops that cache entry and asks again.
4. A call that finds no node ready is **held**: tenant `Suspended` (the proxy wakes it on the first byte), `Moving`, `FailedOver`, or no node with room. The router asks again with a backoff until the hold deadline (`--hold-ms`, default 5 s) and then ends the call `429 overloaded` with the reason (`waking`, `moving`, `failed_over`) and `Retry-After`. No call waits without bound.
5. HTTP bodies are held (8 MiB at most) so the call can go again; responses stream. The gateway sets `X-Forwarded-For` to the client's address, so per-address limits of the executor see the client and not the gateway.
6. A WebSocket connects upstream before the gateway accepts the client's upgrade, so a hold past the deadline is a `429`. The gateway then relays frames and tracks, per connection, a `GatewaySession`: the answered `events.watch` and the answered `perspective.subscribe` calls, minus `perspective.disposeQuery`.
7. When the upstream is lost without a client close (end of stream, an error, or a close with 1001, 1012 or 1013), the session answers the calls in flight with a `503` error frame, asks the router for the tenant's node, opens a new upstream (a dial that does not answer in 10 s is tried again), sends its `events.watch` and its live queries again, swallows their replies and sends the client the `lagged` frame of the events socket (the client then resyncs its live queries). The client's socket stays open. A new node starts the tenant's executor with a locked agent: the client sends `agent.unlock` again, as after any wake. If no node is ready in the hold deadline the client's socket closes with 1013. Any other close of the executor (such as 1008 for an unknown credential) passes to the client and ends the session.
8. `GET /metrics` needs the bearer in `AD4M_GATEWAY_METRICS_TOKEN` (no such route without it). It renders the gateway's counters (`ad4m_gateway_*`: connections, holds by reason, retries, overloaded, resubscribes and their time). With `?tenant=<name>` the tenant executor's `/metrics` follows, fetched through its node's proxy with the executor's operator credential from `X-Tenant-Authorization`; a series the gateway already declares is not repeated.
9. The gateway's token for the directory (`AD4M_DIRECTORY_GATEWAY_TOKEN`) is only in the environment.

</details>

<details><summary>Where in the code</summary>

- [gateway/mod.rs](../../../rust-executor/src/gateway/mod.rs): `GatewayServer`, `GatewayConfig`, the token channel, the HTTP proxy, `/metrics`, `GatewayError`.
- [gateway/token.rs](../../../rust-executor/src/gateway/token.rs): `TokenVerifier`.
- [gateway/router.rs](../../../rust-executor/src/gateway/router.rs): `NodeRouter`, `HoldReason`, the epoch cache.
- [gateway/session.rs](../../../rust-executor/src/gateway/session.rs): `GatewaySession`, the relay and the replay.
- [gateway/fanin.rs](../../../rust-executor/src/gateway/fanin.rs): `Metrics` and the merge.
- [gateway_cmd.rs](../../../cli/src/gateway_cmd.rs): the `gateway` command. [tests/gateway.rs](../../../cli/tests/gateway.rs): the tests and the measurements.
- The directory it asks: [Tenant directory](directory.md). The proxy it dials: [Node agent](node-agent.md).

</details>
