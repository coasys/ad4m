# TypeScript SDK

`@coasys/ad4m` (directory `core/`) is the TypeScript client of the [RPC API](../rpc-api.md). `Ad4mClient` groups the calls by namespace (`agent`, `perspective`, `neighbourhood`, `languages`, `expression`, `runtime`, `ai`, `identity`). All namespaces share one `ApiClient`, which owns the WebSocket, matches replies to calls, sends `events.watch` and reconnects. The package also holds the shared types and the model class decorators.

**Why:** Apps call typed methods, not raw messages. The types come from the executor's own contracts (`core/src/generated/api/`), so a change on one side breaks the build on the other. A refused token stops every automatic dial until the app calls `setToken` (`onAuthFailed`), so an app cannot loop on a dead credential.

**Parent:** [Executor interfaces](../README.md)

## Parts
- [Connect](connect.md): the app's side of Coasys Connect on the web. It asks the app's signer to sign in and gives the app a connected `Ad4mClient`.
- [ad4m-connect](ad4m-connect.md): deprecated; the older library that finds an executor, runs a login flow and gives an app a connected `Ad4mClient`.
- [Model classes](model-classes.md): `Ad4mModel` and its decorators: how an app class becomes a subject class, and how its queries and live updates map to RPC calls.
- [Client data mirror](client-mirror.md): the values and live queries a client reads once and keeps fresh from executor events.

<details><summary>How it works</summary>

1. `new Ad4mClient(baseUrl, token, options?)` builds one `ApiClient(baseUrl, token)`. The socket URL is `<ws base>/api/v1/ws?token=<token>`, unless the caller passes `wsAuth: 'subprotocol'` (the third option of `Ad4mClient`, off by default). A caller sets it from `wsAuthMode(await (await fetch(`${baseUrl}/health`)).json())`: only an executor whose `/health` lists `subprotocol` in `wsAuth` gets it. Then the address has no token and the client offers `ad4m.auth` and `ad4m.token.<token>`. A token that does not fit a subprotocol value stays on the query form. An old executor's `/health` (`{"status":"ok"}`) has no `wsAuth`, so `wsAuthMode` answers `query` and no `ad4m.auth` is offered (an old executor does not answer it, and the browser would close the socket). A caller may keep the `/health` answer per host, but must read it again when a dial with the subprotocol closes at once: a host can go back to an older version.
2. `ApiClient.call(type, params, { signal?, timeoutMs? })` sends `{ id, type, params }` and waits for the reply. The default timeout is 30 s, and 20 min for `LONG_METHODS`. Aborting sends `request.cancel`. Errors are `RpcError { status, body }`. A reply whose message carries `Insufficient compute credits` — a hosted executor's refusal of a metered call once the balance is gone — also calls `onInsufficientCredits` callbacks with the `RpcError`.
3. `ApiClient.on(event, handler, { perspective? })` registers a handler and keeps `events.watch` in step with the registered events (retried up to 5 times).
4. Reconnect uses backoff (0.5 s to 30 s). A socket that does not answer a ping within a ping interval (10 s) counts as closed and reconnects the same way. `Ad4mClient.reconnectNow()` ends a pending wait and dials at once; in a browser the client calls it itself on `online` and when the page becomes visible. Calls in `READ_METHODS` are retried after a reconnect, and `onReconnect` callbacks fire.
5. Close code 1008, or the close of a socket that answered a call with 401 (a safety timer ends the wait if no close comes) → `onAuthFailed(reason)`: every call fails with 401, and the client stops reconnecting. A 401 reply rejects only its own call, so a call that ends its own session (`host.leave`) still gets its reply; a call made meanwhile fails with 401 at once, while `on()` still registers its handler, and a network change does not redial the draining socket. Close code 1013 (locked) → reconnect and keep the token. `Ad4mClient.setToken(token)` clears the failure and moves the client to a new socket for the token, which opens as a reconnect does. The token must act as the same principal (a renewed session); another principal needs a new client.
6. Each sub-client takes `baseUrl` and `token`. When no `ApiClient` is passed in, it builds its own, so a sub-client created alone opens its own socket (`AgentClient` constructor).
7. Sub-clients map methods to RPC names, e.g. `agent.requestCapability` → `agent.requestCapability`, `agent.loginWithKey` → `user.loginWithKey`, `agent.revokeToken(requestId)` → `agent.revokeToken { token: requestId }`.

</details>

<details><summary>Where in the code</summary>

- [core/src/Ad4mClient.ts](../../../../core/src/Ad4mClient.ts): `Ad4mClient`, the sub-client getters.
- [core/src/apiClient.ts](../../../../core/src/apiClient.ts): `ApiClient`, `RpcError`, `LONG_TIMEOUT_MS`, `onAuthFailed`, `onInsufficientCredits`, `onReconnect`.
- [core/src/agent/AgentClient.ts](../../../../core/src/agent/AgentClient.ts): agent, auth and user calls.
- [core/src/identity/IdentityClient.ts](../../../../core/src/identity/IdentityClient.ts): the `identity.*` calls ([Person identity](../../identity/person-identity/README.md)).
- [core/src/generated/api/](../../../../core/src/generated/api): `RpcMethods.ts` (`RpcMethods`, `READ_METHODS`, `LONG_METHODS`), `Events.ts`, one file per wire type. `generate:api-types` writes these files; [index.ts](../../../../core/src/generated/api/index.ts) is written by hand and needs an export line for each new type.
- [core/src/perspectives/](../../../../core/src/perspectives), [core/src/model/](../../../../core/src/model), [core/src/shacl/](../../../../core/src/shacl): perspective proxy and models (see [Model classes](model-classes.md)).
- [ad4m-hooks/](../../../../ad4m-hooks): React and Vue hooks.

</details>
