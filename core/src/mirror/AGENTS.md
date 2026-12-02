# Client data mirror (`core/src/mirror/`)

Each `ApiClient` owns one `Mirror` (`apiClient.mirror`): one `Entry` per data
point the SDK reads from the executor, keyed by scope (`executor | agent |
{perspective} | {neighbourhood}`) + RPC name + canonical params. Two clients
share nothing in memory (for what they keep across reloads, see below). The getters of mirrored values (`client.agent.status()`, `me()`,
`byDID(did)`, `hostingUserInfo()`, `client.perspective.all()`,
`client.runtime.sfuStatus()`) return a `Live<T>` (`getSnapshot`, `subscribe`,
`then`): awaited, it reads the value through the mirror; subscribed, it follows
it. Nothing is requested until one of the two. It is a `PromiseLike` (no
`.catch` or `.finally`), and an `async` function that returns one awaits it.
Each of these values has this one getter.

- States: `unknown | loading | fresh | stale | error`. A read of an unknown,
  stale or failed entry sends one request; concurrent reads share it. A value push (`entry.push`) replaces the value and notifies unless
  it is equal; an invalidation or the
  `lagged` marker (`{"type":"query-subscription-update","lagged":true}`; the socket
  is up) calls `invalidate`: the entry is stale and reloads at once only if it
  has subscribers. One rule for the absence of a socket: the loss of the socket
  that had opened (`ApiClient._onClose`), a refused token (`ApiClient._failAuth`:
  close code 1008 or a 401, after which no reconnect comes) and `closeAll()`
  (`Mirror.reset`) mark every value stale and send **no request**
  (`markAllStale(false)`, `invalidate(false)`, `markStale(false)`). Every socket
  open (`ApiClient._onOpen`, a reused client's first open included) then calls
  `Mirror.reloadWatched()`: each value with a subscriber that is stale or failed (a read
  made while the socket was down ends in `error`) loads once; fresh values and reads in
  flight are left alone. A reset (`closeAll()`)
  or a refusal that a subscriber makes while the loss is announced (or while a socket-open
  reload, or the stored value of a `persistentStale` key, is being shown) stops the reads the
  announcement had queued, and `_onClose` then asks for no reconnect. So a watched value never dials a
  socket by itself, and a reconnect reads each watched value once, after the
  socket is back. A keyed read that has not reached the executor yet (it waits on
  the persistent tier or for the tick's batch) when something cancels it (a socket loss,
  `closeAll()`, a refusal, a `set` or `delete` of its key) goes there only if the app
  awaits it (`get`, `getMany`): such a read can still dial once after `closeAll()`, and so
  can an `await` that waits for an entry's stored copy. A refused
  token (`Mirror.refuse`) also makes the expression cache stale and blocks its
  persistent tier, so after it every read fails with 401: a cache the mirror creates
  after the refusal is refused from the start, and a call made while the refusal
  notifies (`_authFailed` is set while the socket is still open) rejects with 401
  without a frame. `markAllStale` and `refuse` mark every entry, cache key and live
  result before they tell any subscriber (two phases), so a subscriber told first
  cannot read another value still shown as fresh. Until the
  1008 close arrives, a client whose token was revoked still answers from the
  values it holds.
- An answer is kept only if nothing changed the entry since its request went
  out (an event, an invalidation, a reconnect or a reset). An `await` whose
  answer is not kept waits for the entry's next value, pushed or read again, up
  to `OVERTAKEN_READS` (3) more reads; only an entry overtaken on every one of
  them resolves the `await` with its newest answer, still not kept, so a list a
  syncing neighbourhood keeps changing cannot hold its reader for ever. Such an
  answer changes no `PerspectiveProxy`. A failure is never kept.
- What keeps an entry fresh is written in its spec, not in a kind: the events
  it listens to (`on`) and its `load`. An `Entry` is keyed by its RPC name
  (`mirror.entry({ method, load, on })`: one entry per method per client); the
  perspective uuid in a key belongs only to live queries and one-shot reads
  (`live`, `liveResult`, `oneShot`, `wrote`). The loss of the socket, `closeAll()` or `lagged` makes every
  entry stale, and every keyed cache except the expressions (`staleOnReconnect: false`). Entries (see the sections below and the code for each one's events):
  - `agent.status`: pushed by `agent-status-changed` and the results of
    `agent.unlock/lock/generate/import`; `client.agent.status()`. `agentDid`
    (`NeighbourhoodProxy.createSession`) does not keep a status with no DID.
  - `sfu.status`: fixed for an executor process (`client.runtime.sfuStatus()`); a
    failure is not kept.
  - `agent.get`, `hosting.info` and `perspective.all`: below.
  `NeighbourhoodProxy.createSession` reads `agent.status` and `sfu.status` together;
  `PerspectiveClient.getNeighbourhoodProxy(uuid)` returns one proxy per uuid, and
  a `perspective-removed` event or `remove()` drops that uuid's proxy.
- `Entry.watch` keeps a value derived from an entry in step: it is called with the
  value held, then with each value the entry takes (the stored copy it starts to
  show, flagged as such; an answer; a push), before subscribers. It loads nothing. A
  spec's `watch` follows the entry from its creation.
- A mounted view (a `Live` with a subscriber, a hook) reloads on an executor
  event that changes the value, on a reconnect or `lagged` marker, on a
  remount, or on a read. It does not reload on the age of a keyed value
  (`REMOTE_AGENT_TTL_MS`, `EXPRESSION_TTL_MS`) by itself: an aged value is old
  and no one is told, so the next read or subscribe loads it. There is no expiry
  timer.
- A keyed cache answers `null` for an unknown key and does not keep it (the next
  `get()` asks again), but a key with a subscriber shows it as `{ state: 'fresh',
  value: null }`. Its maps hold only keys with a value, a read in flight or a
  subscriber (a failed read's error is kept only while a view watches the key, even when the key has a value, until
  its next read, a reconnect, or the last subscriber leaving); a read that finds
  nothing for a key that had a value drops the value and its persisted copy;
  `storedUsed` follows the held values.
- Profiles and expressions. The own agent (`agent.get`, read through
  `client.agent.me()`) is pushed: `agent-updated`
  for the own DID (while the own DID is not known yet, the event only makes the entry
  stale: a read in flight is not kept, and its reader gets the next read) and the result of `updatePublicPerspective` /
  `updateDirectMessageLanguage` (read-your-writes) replace it; a write's reply is dropped when
  an event or an invalidation changed the entry since the write went out. `agent-status-changed`
  with another `identity` makes the held agent stale, and an agent pushed when the entry is not
  fresh (it carries no identity) makes it stale instead of keeping a revoked one. Other agents
  (`agent.byDIDs`, `client.agent.byDID(did)`) are
  keyed: fresh for `AgentClient.REMOTE_AGENT_TTL_MS` (5 min), replaced at
  once by `agent-updated`, stale after a reconnect or `lagged`; bounded to
  `MAX_MEM_ENTRIES` (200) and `MAX_MEM_BYTES` (5 MB) in memory. Expressions
  (`expression.get`) are keyed too, with `staleOnReconnect: false`: bounded to
  200 entries / 5 MB, fresh for `ExpressionClient.EXPRESSION_TTL_MS` (5 min) in
  memory and in the persistent tier, kept through a reconnect and `lagged`,
  dropped by that age or an `interact`.
- The perspective list (`perspective.all`, `client.perspective.all()`) is pushed: `perspective-added`,
  `-updated` and `-removed` change it, and so do the handles an own write
  returns (`add`, `update`, `remove`, `neighbourhood.joinFromUrl`), with no
  read. An event or write on a list that is not fresh makes it stale instead
  (no sound base to patch). An own `update` compares the list's handle before and after the
  call; with no fresh list before it, the reply is not applied and the list is made stale
  (a perspective removed meanwhile does not come back). `neighbourhood.publishFromPerspective`
  changes a handle (shared URL, state) but returns only the URL, so it makes the list stale,
  done or failed: a read after it asks the executor. The list gives `PerspectiveProxy`
  objects, one per uuid per client (`PerspectiveProxies`): a changed handle updates the proxy
  in place (`updateHandle`), a removed uuid drops out, and `byUUID`, `add` and `update` give
  the same proxy (made from the list's handle while the list is fresh and holds the uuid). An
  answer the entry did not keep updates no proxy. The array is the same object until the
  entry takes another list. The hosting account (`hosting.info`,
  `client.agent.hostingUserInfo()`) is
  pushed: `hosting-user-info-changed` for its own email replaces it, an event
  for another email (an operator hears every user's) and `setHotWalletAddress`
  make it stale. `connect` reads it, so it no longer polls. `agent.getApps` is
  not mirrored: `apps-changed` is sent only when a grant is minted and carries
  one app; `removeApp` and `revokeToken` send nothing, so no push source says
  when the list is stale.
- Keyed values (profiles, expressions) live in a `KeyedCache` the mirror owns, one
  per RPC name (`mirror.cache({method, staleOnReconnect?, options, on?})`; the first
  call's spec wins), so two clients share nothing. It has its own per-key state (same
  states and rules as `Entry`) and adds tick batching through `loadMany` (50 `byDID`
  misses in one tick = one `agent.byDIDs`; the per-key retry applies only to an `RpcError`
  500 with more than one DID, any other failure rejects the whole shared batch; a failure is
  never kept), `maxAgeMs`, the memory limits and the persistent tier. The limits never
  evict a key a view is subscribed to (its view would go blank): while views hold them,
  watched keys may take a cache past its limits.
  `mirror.persistent('profiles' | 'expressions')` is the IndexedDB tier (databases
  `ad4m-agent-cache`, `ad4m-expression-cache`; Node has none), keyed
  `origin|#fingerprint of the token|key` (`Persisted.scope`, as for the copies below: only
  the same token on the same executor reads a record), and `clear()` removes only this
  client's. A profile loaded from the tier is shown `stale` and read again once per session
  (`persistentStale`; the `get()` that finds it resolves with it, and so does the `await`
  of `byDID(did)`); an expression is used as fresh while younger than
  `persistentMaxAgeMs`. The tier is bounded and a refused token clears it, as for the copies
  below.
  `markAllStale()` skips caches with `staleOnReconnect: false`.
- Copies across reloads (`persisted.ts`, `Persisted`). In a browser, the mirror stores in
  IndexedDB a copy of each watched `Entry` value (database `ad4m-mirror-entries`, store
  `entries`) and of the raw result of each watched live query (`ad4m-mirror-live`, `live`).
  Node has none. A copy is for display. It never makes a value fresh.
  - Key: `origin|#fingerprint of the token|` (`Persisted.scope`) and the mirror's own key
    (the RPC name of an entry; the perspective uuid, RPC name and canonical params of a live
    result). The origin includes the executor's path (two executors on one host share
    nothing). The key does not hold the token. The executor decides per token what a read may
    see, so only a client with the same token on the same executor reads a copy: another
    token of the same agent reads none. A new token (a new login, a rotated token) starts
    with no copies; the records of the old one stay until the bounds evict them.
  - Entry: the first read (an `await` or a subscribe) shows the copy as `stale`, then loads
    once. Only `subscribe`, `getSnapshot` and `watch` see the copy: `await` never resolves
    with it, so `await client.agent.me()`, like the `await` of every other getter of an
    entry, gives what the load answers (the keyed values are the exception: see above). A
    loss, a push, an invalidation or a reset made while the copy loads wins over the copy:
    that load shows nothing. Such a load, and one whose subscriber resets or invalidates the
    entry on seeing the copy, goes on only if an `await` waits for it: for a subscriber alone
    it sends nothing (an invalidation that reloads starts its own read). Subscribers of
    `client.perspective.all()` see the stored list as proxies; a proxy the client already
    holds when the copy arrives came from an answer of the executor, so the stored handle
    does not change it.
  - Live result: while a new subscription has no result, its views have `status: 'stale'`
    with the stored data (not after an own write that settled while the copy loaded). The
    stored data is not a result: `first` and `initial` belong to the first result, and a
    one-shot read goes to the executor. A first open that fails ends in `error`. A view whose
    projection cannot read the copy stays `loading`.
  - What is stored: a value the executor gave, while its entry has a subscriber or its live
    key has a view; also a fresh entry value at its next subscribe, and a usable live result
    at its next view. A live result is stored only while it may answer a one-shot read (not
    after an own write until an update arrives, not after a loss until the resync).
  - Bounds, in characters of JSON, for the copies and the keyed caches' records alike
    (one `Store` per database, shared by all tokens and origins). `entries`: 64 records,
    4 Mi characters in all, 1 Mi in one. `live`: 200 records, 16 Mi in all, 256 Ki in one.
    Profiles: 500 records (more than memory holds), 8 Mi in all, 1 Mi in one (as the own
    agent in `entries`). Expressions: 200 records (as memory holds), 16 Mi in all, 256 Ki
    in one. A value over the size of one record is not stored, and its older copy goes.
    Past the number of records or the total size, the records written longest ago go first,
    never a copy this client watches. A keyed record is spared by no subscriber: a watched
    key's value stays in memory, so its record serves only a later session. Records of old
    tokens and of earlier releases leave by these bounds too (one with no `ts` goes
    first). Each client lists the records once, at its first change of a store, so what
    another tab adds later counts from the next session.
  - What drops a copy: `entry.push` and `entry.invalidate` (a new copy follows only from a
    watched value). An own write (`mirror.wrote`), an own `perspective.remove` or a
    `perspective-removed` event drops the live results of the perspective (a client hears the
    event once it has opened a live query or used the list). Each list the `perspective.all`
    entry takes from the executor (a kept answer or a pushed change; not a dropped answer or
    the stored copy) drops the live results of every perspective that is not in it
    (`mirror.retain`). A refused token removes all its copies and its profile and expression
    records (also those this client never read), and the client then reads and stores
    none. `agent.logout()` does the same: `ApiClient.logout` calls `mirror.refuse()` before
    it sends `user.logout`, so the local clear does not wait for the network, and calls
    `_failAuth` after the reply (also when the call fails). A token an app discards at logout
    leaves no copy in the browser, and a reply that arrives later is not stored. Each of these touches the records of this client's token only. A loss,
    `lagged` and `closeAll()` keep the copies: only a later fresh value replaces them.
  - A record that cannot be read counts as none. An error of the store is logged
    (`Error in the mirror store:`) and costs only the copy.
- The Mirror registers an entry's events itself: the spec's `on` map (event name to
  `(event, entry) => void`) is registered once, when the Mirror creates the entry. The
  mirror registers them without dialling. `ApiClient.closeAll()` clears the handlers and
  calls `mirror.reset()`: every value is stale, the pooled live subscriptions end, and the
  handlers are registered again, so a client used after `closeAll()` reads from the executor
  and hears events (the lazy `Entry` fields of `AgentClient` stay valid: entries are kept).
  The expressions survive `closeAll()` (`staleOnReconnect: false`): only their age,
  an `interact` or a refused token expires them.
- Live queries (`core/src/mirror/live.ts`). `mirror.live` keeps one
  `LiveSubscription` per perspective + RPC + canonical params; each caller gets its own
  `LiveQuery` view (own `first`, own projection, own listeners; `dispose()` releases only that
  view). A `LiveQuery` is not a `Live` and cannot be awaited: its owner must dispose it, and
  `first` is the promise of its result. The subscription holds the executor's raw result; each view applies its own `project`
  (model hydration) to it, so views with one key and different projections share one executor
  subscription. A `project` that throws fails only its view: before the view had data its
  status is `error` and its `first` rejects; after, the view keeps its old data and logs
  'Live query result could not be read:'. A view's `first` is the current result when the view opens,
  and that result is the view's `initial` one (a view that joins an open subscription is not
  handed the current result as a change). After
  the last view is released the subscription stays open `keepAliveMs` (default 30000,
  `LiveOptions`), then is disposed; a view in the grace answers at once with no request.
  `LiveSubscription` resyncs itself on `lagged` and reconnect. The mirror marks the live
  results stale (they answer no one-shot read; this is not the `stale` status of a stored
  copy) when the socket is lost (`ApiClient._onClose`), on `lagged` and on reconnect
  (`markAllStale`): snapshots keep the last value for display, but one-shot reads go to the
  executor until the resync delivers a result.
  `PerspectiveClient.modelQuery` / `querySparql` answer from a ready live handle with the
  same key (no `after` cursor). After an own write (`mirror.wrote`) they ask the executor
  until an update changes the result, because the executor sends updates 250 ms or more
  after the write's reply. A write made while a result is on its way (a resync, an open) also
  keeps them closed past the updates already buffered behind it: those came before the write,
  so the updates replayed behind a resync's result do not count in `changes`. A loss notice
  (`stale()`) never lowers a write's barrier. A view that opens after a write whose update has
  not come does not join the pooled subscription (its result may be from before the write, so
  its `first` would be old): the mirror opens a new one, and its first result is that view's
  `initial` one; the old one ends at once if no view holds it, else when its last view is
  released (after the grace) or when the client is reset, whichever comes first. While a resync's result and its
  buffered updates are applied, the result answers nothing. A live SPARQL result is a multiset: row order can differ from a
  fresh query with no `ORDER BY`. The Waker keeps its own unshared subscription.
  The write counter lives in `Mirror.wrote(scope)` only. Its cost: a write that does not
  change a query's result sends every later one-shot of that query to the executor until
  an update changes the result. The same counter keys `mirror.oneShot`: identical
  one-shot requests (scope, RPC, canonical params, no `options`) in flight share one
  request, and a call made after a write does not join one sent before it. Nothing is kept
  after it settles.
- The hooks (`ad4m-hooks` react and vue `useMe`, `useAgent`, `usePerspectives`) subscribe to these
  `Live` views; they keep no state of their own. `usePerspectives` listens on the shared
  proxies and releases only its own handlers (never `dispose()`). `useLiveQuery` shows a
  stored result with `loading: true`, and `preserveReferences` never reuses an instance of it.
- A test that reuses one client across tests must not expect a fresh read:
  the mirror keeps the last status. Use a new client.
