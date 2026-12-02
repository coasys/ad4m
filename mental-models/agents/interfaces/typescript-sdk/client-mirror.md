# Client data mirror

Each `ApiClient` owns one `Mirror`: the values the SDK reads from its executor (agent status and DID, the own agent, other agents' profiles, expressions, the perspective list, hosting info, the SFU status) and its live queries. A value is read once, then served locally until an executor event changes it, the socket drops, or the executor's `lagged` marker says events were lost.

**Why:** A round trip to the executor costs time on every view that opens. One store per client, kept fresh by the events the executor already sends, answers most reads with no request. Each client has its own mirror, and what it stores across reloads is keyed by its token, so two users, or two tokens of one user, never read each other's stored values.

**Parent:** [TypeScript SDK](README.md)

<details><summary>How it works</summary>

1. An `Entry` holds one value (one per RPC name per client). A `KeyedCache` holds a value per key (profiles by DID, expressions by URL) and batches the misses of one tick into one call. States: `unknown`, `loading`, `fresh`, `stale`, `error`. Identical reads share one request.
2. Each entry's spec names the events that keep it fresh. An event pushes a new value or makes the value stale. An own write's result (for example `agent.unlock`, `perspective.add`) replaces the value with no read.
3. The loss of the socket, a refused token and `closeAll()` mark every value stale and send no request. Expressions are the exception: they are kept through a socket loss and `closeAll()` and expire by age (`EXPRESSION_TTL_MS`), an `interact` or a refused token. Other agents' profiles also expire by age (`REMOTE_AGENT_TTL_MS`). Each socket open then reads every watched value that is stale or failed once (`Mirror.reloadWatched`).
4. `mirror.live` keeps one executor subscription per perspective, RPC and params. Each caller gets its own `LiveQuery` view. The subscription stays open 30 s (`DEFAULT_KEEP_ALIVE_MS`) after its last view closes.
5. `PerspectiveClient.modelQuery` and `querySparql` answer from an open live subscription with the same key. After an own write (`Mirror.wrote`) they ask the executor until an update arrives.
6. The getter of a mirrored value (for example `agent.me`, `perspective.all`) returns a `Live` view: awaited, it gives the value; subscribed, every change. An answer that an event, an invalidation or a reconnect overtook is not kept, and an await waits for the next value (pushed, or read again), up to three more reads; an entry overtaken on every one of them gives its newest answer, so the await always settles. `perspective.all` gives one `PerspectiveProxy` per perspective, updated in place.
7. In a browser, values survive a page reload in IndexedDB. Every stored value (entry and live-result copies, profiles, expressions) is keyed by the executor's address and a fingerprint of the token, because the executor decides per token what a read may see; a new token starts with none. After a reload the mirror shows a stored value to subscribers as `stale` and reads it once; an `await` of a getter and a live query's `first` never resolve with it. Keyed values are the exception: a stored profile answers the read that finds it, and a stored expression is fresh until its age passes. A stored live result never answers `modelQuery` or `querySparql`. An own write or a removed perspective drops its stored live results. Each store is bounded (the records written longest ago go first), and the records of a refused token are removed, and those of a token that logs out (`agent.logout()` clears them before it calls the executor, also when the call fails).
8. The hooks in `ad4m-hooks` subscribe to the mirror's `Live` views and keep no state of their own.

</details>

<details><summary>Where in the code</summary>

- [core/src/mirror/Mirror.ts](../../../../core/src/mirror/Mirror.ts): `Mirror` (`entry`, `cache`, `live`, `liveResult`, `oneShot`, `wrote`, `markAllStale`, `refuse`, `reloadWatched`, `reset`).
- [core/src/mirror/Entry.ts](../../../../core/src/mirror/Entry.ts): `Entry`, one value and its state.
- [core/src/cache/KeyedCache.ts](../../../../core/src/cache/KeyedCache.ts): `KeyedCache`, per-key values with memory limits and a persistent tier.
- [core/src/mirror/live.ts](../../../../core/src/mirror/live.ts): `SharedLive`, one executor subscription shared by its views.
- [core/src/mirror/persisted.ts](../../../../core/src/mirror/persisted.ts): `Persisted`, the bounded IndexedDB stores: copies of entries and live results, and the keyed caches' records.
- [core/src/perspectives/perspectiveList.ts](../../../../core/src/perspectives/perspectiveList.ts): the perspective list's entry and `PerspectiveProxies`, its proxies.
- [core/src/apiClient.ts](../../../../core/src/apiClient.ts): `ApiClient.mirror`; the socket open, close and refusal call the mirror.
- [core/src/mirror/AGENTS.md](../../../../core/src/mirror/AGENTS.md): the full freshness rules of each entry.

</details>
