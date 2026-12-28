# AGENTS.md — server-link-language

Persistent, repo-scoped memory for this project. Update this file whenever
an architectural decision, gotcha, or convention changes — it is the source
of truth reloaded on every session in this tree.

## What this is

An AD4M link language (`@coasys/ad4m-ldk`, modern `defineLanguage()`
pattern) that syncs a perspective through a self-hosted `link-server`
instance: HTTP for auth/commit/catch-up-sync/peers/ACL/E2E-key-fetch, native
WebSocket for real-time diff push and telepresence. Implements four
link-language capabilities: `perspective-commit`, `perspective-sync`,
`peers`, `telepresence`. It has no `perspective-query`: it holds no link.

Scaffolded from `ad4m-link-language-template` (pure/impure adapter
separation, esbuild + Deno bundling, Node/tsx unit tests). See `README.md`
for the full architecture writeup.

Lives in the `ad4m` monorepo at `bootstrap-languages/server-link-language/`.
`package.json`'s `@coasys/ad4m-ldk` dependency uses `workspace:*`, and the
`ad4m-ldk` resolution in `esbuild.ts`/`tsconfig.json` points to the
monorepo's own layout (`../../ad4m-ldk/...`, same convention every other
`bootstrap-languages/*` package uses) — see "Build / test / typecheck"
below.

A committed build of this language is the `local` universe's first link
language (`../local/server-link-language.js`). A change to `index.ts`,
`esbuild.ts`, `package.json` or `src/` makes CI (`deploy-scripts`) fail until
that build is made again: the steps are in `../local/README.md`.

## Build / test / typecheck

Run from this directory (turbo also drives `build`/`test` via
`@coasys/server-link-language#build` / the root `pnpm test`):

```bash
pnpm install                          # workspace install runs from the monorepo root
deno run --allow-all esbuild.ts       # -> build/bundle.js
node --experimental-vm-modules --import tsx --test tests/*.test.ts
npx tsc --noEmit
```

The tests need Node 22.20+ on 22.x or 24.7+ (`engines` in `package.json`):
`sealBatch` uses `CompressionStream("brotli")`, which older Node lacks.

`AD4M_LDK_ENTRY` env var overrides the default `../../ad4m-ldk/js/lib/index.js`
resolution (both in `esbuild.ts` and `tsconfig.json`'s `paths`) — same
override mechanism as the standalone repo, just a different default target.

## Repo layout

```
index.ts              — defineLanguage() wiring; all module state lives here (fresh per perspective instance)
esbuild.ts             — Deno build script; bundles @noble/* IN, externalizes only "ad4m:host"
src/types.ts            — AD4M types + server wire types (WireLinkExpression, WS message unions, ...)
src/adapters.ts          — pure interfaces + init/get singletons: Transport, StorageAdapter, AgentAdapter, RuntimeAdapter, WebSocketFactory, RoomConfig
src/adapters-deno.ts      — ad4m:host + native WebSocket implementations of the above (only imported from index.ts)
src/store.ts               — the cursor (sequence, revision) and the entries held for a key; no link
src/api.ts                  — typed HTTP client, one function per server endpoint
src/auth.ts                  — DID challenge-response + JWT-expiry-driven token refresh
src/ws-client.ts               — WebSocket lifecycle: typed dispatch, send queue, exponential-backoff reconnect
src/sync.ts                     — commit / the pull (render, tail) / missing; the ONE inbound path (receive → emit), held entries (retryHeld)
src/telepresence.ts              — online-agent roster + outbound signal/broadcast/status
src/encryption.ts                 — room keys sealed to DIDs via the executor, key ring, commit batches (sealBatch/openBatch)
src/room-keys.ts                   — admin rotation (seals to every ACL member) and any member's grants
tests/*.test.ts                    — node:test + tsx, one file per pure module, all use mock adapters (no real network/WS/Deno)
```

## Non-obvious conventions

- **Adapter/singleton pattern everywhere.** Every module that needs I/O
  (`api.ts`, `sync.ts`, `store.ts`, `ws-client.ts`) pulls its dependency
  from a swappable module-level singleton in `src/adapters.ts`
  (`initTransport`/`getTransport`, etc.), never imports `ad4m:host`
  directly. This is what makes every module under `tests/` runnable in
  plain Node with mocks. **Import rules:** `src/adapters-deno.ts` is the only
  file allowed to import runtime-specific APIs (`ad4m:host`, Deno globals).
  Only `index.ts` is allowed to import `adapters-deno.ts`. `index.ts` also
  imports `defineLanguage` and `hash` directly from `@coasys/ad4m-ldk` —
  these are module-surface exports (not I/O adapters), so the direct import
  does not break the swappable-adapter guarantee. Pure library
  imports (`@noble/curves`, `@noble/ciphers`, `@noble/hashes`) are fine
  anywhere — they contain no runtime coupling.
- **The language holds no link.** The executor keeps the perspective. The
  language's store (src/store.ts) holds two kinds of key: `cursor`
  (`{sequence, revision}`: the last log entry applied and the room's
  revision just after it) and `held/<sequence>` (the key version of an entry
  no key this agent holds opens yet). Its size does not grow with the room.
- **`receive` (src/sync.ts) is the one inbound path; `emit` is the only
  caller of `emitDiff`.** The AD4M executor discards
  `perspectiveSyncSync()`'s return value: `emitPerspectiveDiff` is the only
  thing that makes an inbound link queryable. A WebSocket push
  (`receivePush`), a `/sync` page entry and a `/render` page entry all go
  through `receive`; links a held entry gives later go through
  `retryHeld`. Opening a batch is async, so `receive` runs one entry at a
  time in arrival order (`inOrder`): a small push must not overtake a large
  batch before it. It checks the cursor, opens the batch, emits its links
  as the batch has them, removals included (only the links whose hash
  `added`/`removed` names: `named`), holds the entry if no key opens it and
  moves the cursor to it. Only work in that queue moves the cursor, so
  nothing moves it while a batch opens. The cursor moves after the emit,
  so an emit that throws leaves the entry to apply again.
  The executor's store is idempotent, so a link that arrives twice changes
  nothing. If you add a new inbound source, route it through `receive`.
- **An entry is applied once, in log order.** A `/sync` or WebSocket entry
  is applied only when its sequence is cursor + 1: one at or below the
  cursor is applied already (applying it again could undo a later entry),
  one further ahead waits for the pull. A push further ahead starts a pull
  (`catchUp`), which brings the entries in between. A `/render` entry is
  applied when it is past the cursor: the snapshot leaves out entries whose
  links the room no longer holds. While a render runs, a WebSocket entry
  applies nothing: the render brings what it leaves live when it is at or
  below `upto`, the tail after the render when it is above. Applied during
  the render, it could emit a link that a later entry at or below `upto`
  removes, and the render's end would move the cursor past that removal.
- **The pull (`catchUp`): a render once, then the log from the cursor.**
  A member without a cursor renders: `/render` pages pinned at the room's
  head (`upto`), each entry through `receive`, and after the last page the
  cursor is `upto` with the room's revision there. Each entry moves the
  cursor, so a render cut off after its first entry resumes from `/sync`
  like any member with a cursor: no render state is stored and there is no
  retry backoff. Then `/sync?since=<cursor>` a page at a time. When the
  room's head is below the request's `since` (the server lost entries: a
  data reset; a push that moved the cursor while the request was out is
  no loss), the pull drops the cursor, the held entries and the room key
  versions those entries named, and renders once again; a second time fails
  the pull. The new render names the versions the rebuilt room still has.
  This reset does not make the executor match the rebuilt room: links the
  room lost get no removal, and
  the executor's fallback sync sends them back to the room (`missing`
  names them). The key ring stays as it is, so a key version the server
  lost and then made again with a different key does not open the new
  entries. A server that lost its room keys needs a new room: publish the
  neighbourhood again. One pull runs at a time (`Rerun`):
  a call while one runs makes it run once more, also when the run fails,
  so every caller waits for a pull that started after its call and
  settles from it. The pull keeps none of the links it emits
  and resolves to nothing (`sync()` returns an empty diff), so a room of
  any size never sits in memory or passes through one call. The host's
  `httpFetch` deadline is a fixed
  10 s for every call. Never make delivery depend on a one-shot request
  succeeding (BUG-103, BUG-115).
- **An entry no key opens yet is held, never dropped.** `receive` stores
  `held/<sequence>` with the key version and moves the cursor past it.
  `retryHeld()` (only the pull calls it, at its end, after re-reading
  `/keys` while anything is held; a key grant and init start a pull after
  they load the ring) reads the held
  entries the ring now opens again from the log (`/sync` from the lowest
  held sequence − 1, a page at a time) and emits what each still decides
  in the room's present state, which later entries already set: its
  additions the room still holds and its removals the room still lacks
  (`POST /missing`). It emits a page's links, then releases its entries,
  with no `await` between them, so an emit that throws leaves the entries
  held. One pull runs at a time and the data reset is the pull's own step,
  so no other run and no reset touches the held entries while it reads
  them. When an answer's sequence
  is below the cursor (an entry past it was applied while `/missing`
  answered, and may change a link the answer decides), it emits nothing and
  the entries stay held for the next retry. An entry the log no longer has, or
  one no key will open, is released without links.
- **A batch the key it names does not open costs that batch only.** Its
  ciphertext or payload is malformed, and a key version is fixed by its
  rotation's commitment, so no key ever opens it: `openWireBatch` logs it and
  returns `UNOPENABLE`; `receive` moves the cursor past it and `retryHeld`
  releases it. It must never throw: a throw stops the pull at that entry.
  An entry that is not a batch commit is skipped the same way, with a log
  line.
- **Commit: nothing is stored, nothing is echoed.** `sync.commit()` posts
  the diff and does NOT emit it back to the executor: the executor
  committed those links and already holds them. It never moves the cursor:
  the room's log is the order, and the pull or a push applies our entry
  like any other, after the entries the server put before it (the pull may
  apply those while the POST is out). Reading our own links back changes
  nothing in the executor. A commit the server rate-limits (429) with a
  `retryAfterSec` waits that time (at most 30 s, under the host's 60 s call
  deadline) and is sent once more: a rejection would make the executor's
  pending-diffs queue send the next diff and park this one as refused. A
  429 without a usable `retryAfterSec` (absent, not a number, or negative;
  `retryAfterOf` in api.ts), or a second 429, rejects. With the server's
  60 s windows the executor's next call for the same diff starts at least
  30 s after the first 429, so its one wait reaches the time the server
  named.
- **`render()` is null; `missing(links)` asks the server.** The language
  holds no link, so `render()` always returns null (unknown).
  `currentRevision()` is the revision stored with the cursor, `""` before
  the first render. The executor's fallback sync asks `missing` (export
  `perspectiveSyncMissing`) in batches of 500 links and pushes every link
  it returns, so `missing` must never name a link the room removed: it asks
  `POST /missing` (at most 10000 hashes a call) and returns null before the
  first render, while an entry is held, or when an answer's `sequence` is
  not the cursor (an entry not applied yet may remove a link). A link with
  an empty predicate is missing only when both its wire forms (predicate
  absent and `""`) are.
- **`status()` reads no network.** `sync.status` (export
  `perspectiveSyncStatus`) returns `syncStatus()` from `src/sync.ts`
  (`cursor`, `heldEntries`, `waitingForKey`, and once known `roomHead` and
  `lastPullAt`) plus `socketConnected`. `waitingForKey` is 1 when an entry is
  held for a key, the ring lacks the newest room key version this module has
  seen, or a commit is waiting because the ring has no key. A commit the
  language refuses before it seals, because the ring holds no key, is that wait,
  and it ends when the ring holds a key. A key read that failed (a connection or
  auth error) is not a missing key and is not that wait. A server reset forgets the versions of the entries it drops.
  The executor waits
  1 s for it in `perspective.status`,
  so it reads only module state and the store.
- **A commit is one sealed batch.** `sealBatch` brotli-compresses the JSON
  `{additions, removals}` (the `CompressionStream` the runtime provides:
  Deno's runs at quality 6, Node's in the tests at 11, which is slower),
  then seals it once with AES-256-GCM under the newest key version. JSON
  past `MAX_BATCH_BYTES` (10 MiB of diff JSON, before compression) is not
  sealed, and `openBatch` stops decompressing there, so a brotli bomb from another
  member fails instead of filling the memory. The
  commit posts `{batch: {ciphertext, nonce, key_version}, added, removed}`:
  the link hashes (`wireLinkHash`) travel in the clear for the server's
  OR-Set, the links do not. Ciphertext and nonce are base64. The server's
  request limit (10 MiB by default) is a different limit: it counts the whole
  request body, base64 ciphertext and hash lists included. A batch can
  carry links the server already held; the hash lists name the ones this
  commit or render applies (`named`), so a link is applied only where its
  hash is listed. This language speaks only batches, so it serves rooms
  made with it; a room an older bundle wrote per link stays with that
  bundle. (Sealed key boxes are hex: that is the host contract's format,
  not the link wire format.)
- **The batch AES-GCM and `wireLinkHash` run through WebCrypto
  (`crypto.subtle`), not noble.** The executor runs language JS with
  `--max-opt=0` (interpreter only), where a JS SHA-256 or AES is some 30 to
  60 times slower; a large room's join spent most of its time there. The
  format is the same as noble's `gcm`, and the tests open WebCrypto batches
  with noble to prove it. `receive` and `retryHeld` hash each link once.
  Sealed key boxes stay on noble: they are small.
- **The executor owns the outbox; the language keeps none.** `commit`
  (index.ts) awaits the POST and throws on any failure (server down,
  refused, key ring not ready). The executor then keeps the diff in its
  pending-diffs table (`Ad4mDb::add_pending_diff`), and `pending_diffs_loop`
  retries it with backoff, oldest first, batching bursts, across executor
  restarts (rust-executor/src/perspectives/perspective_instance.rs; test
  `a_restart_sends_the_diffs_the_language_did_not_accept`). Do not add a
  queue in the language: a `commit` that returns before the server accepted
  the diff makes the executor drop its copy (53ff23f11 lost links that way
  through the old in-memory `enqueueCommitBatched` queue), and a durable
  one would send each diff twice.
- **A 401 replaces the session.** Every request of `commit`, the pull and
  `missing` runs through `withToken` (src/sync.ts): on a 401 it drops the
  cached token (`invalidateToken` → `auth.invalidateSession()`),
  re-authenticates and retries once. A WebSocket `auth-error` drops the
  token before the reconnect for the same reason.
- **The KV write cost is the host's.** `ad4m:host`'s KV
  (rust-executor/src/js_core/host.js, js_core/language_kv.rs) stores each
  key as a row of one SQLite file per language, and each write is its own
  transaction. The store is a cursor and the held entries, so each
  `receive` writes one or two small keys. Two writes in one `receive`
  (`hold`, then `setCursor`) are two transactions: a stop between them
  leaves the hold and the old cursor, and the entry applies again.
- **`sync.sync()` always pulls over HTTP**, regardless of WebSocket
  connection state. This is deliberate, not a missing optimization: the
  cursor moves only when an entry is applied, so after a live WebSocket
  pushed everything the pull gets an empty page by construction. Do not add
  an `if (wsConnected) return early` branch: it duplicates state the cursor
  already tracks and is an easy place to reintroduce a missed-diff bug.
- **Ciphertext stays at the wire boundary.** E2E encryption operates only
  there (`sealBatch`/`openBatch` in `src/encryption.ts`, called from
  `src/sync.ts`'s `commit` and `openWireBatch`). Every room is E2E: `commit`
  throws without a key ring and inbound skips an entry that is not a sealed
  batch. If you're touching decryption logic outside `sync.ts`'s
  wire-translation functions, you're probably in the wrong place.
- **Module state resets are almost free.** Per the AD4M language-interface
  spec, the runtime loads a fresh module instance per perspective (cache-
  busted import), so `let` bindings at module scope are naturally
  per-instance. `teardown()` still explicitly closes the WebSocket
  (mandatory — an unclosed client leaves a live reconnect-backoff timer
  running) and calls `resetAdapters()` / `auth.resetAuth()` for hygiene,
  but a fresh instance would start clean regardless.

## Gotchas

- **`httpFetch` return shape varies by executor version.**
  Executor builds before `2b65ebbf0` return a plain string on success
  and throw `"http_fetch METHOD URL -> STATUS: body"` for non-ok HTTP.
  Current dev (`2b65ebbf0`+) returns `{ status, body }` for all
  responses. `DenoTransport.fetch()` handles both shapes — do not
  remove the `typeof res === "string"` guard until the old executor
  version falls out of deployment.

## Known limitations / follow-ups

- **Rooms are E2E from creation — no plaintext mode.** The link server
  refuses plaintext links in every room, before any key exists; the admin's
  `init()` (or, failing that, its first commit) mints key version 1. Key
  status is `pending | ready | error` (src/room-keys.ts); only `ready`
  commits. `/keys` answers an empty list to an agent without a key; any error
  status from it, 404 included, is an error (`api.fetchRoomKeys`). The ACL
  read at `init()` sets `roomRole` (`admin | member | unknown`); only while
  it is `unknown` (that read failed) and a key is missing does
  `rotateIfAdminWithoutKey` read the ACL again (`adminRotationStep`), so an
  admin whose startup read failed still rotates and a member is not re-read
  on every commit. A role change after `init()` (an admin transfer) takes
  effect at the next `init()`. Subsequent rotations require explicit admin
  action.
  `performRotation()` (admin only) generates a fresh room key client-side,
  seals it to the DID of every ACL member, including members that never
  connected, and POSTs only sealed boxes — the server never sees plaintext.
  It does NOT fire on presence events (`onPeerJoined` is reconnect/wake, not
  ACL change — rotating there would mint a new version on every reconnect).
  `performKeyGrants()` runs on every member that holds keys (at init, after
  every sync, also one whose catch-up failed, and on `onPeerJoined`, which
  the server also sends when a member lacking a key signs in) and seals the versions it holds to ACL
  members lacking them (idempotent; the server keeps the first box per member
  and version and refuses versions the granter lacks). A member whose key
  status is `pending` (no box it holds opens: no member holding a key has
  been online since it joined, or its boxes are spoiled grants; an admin
  in that state rotates, `adminRotationStep` in src/room-keys.ts) re-reads `/keys`
  on a commit, on a `keys-granted` push, and on every sync while it holds
  links it cannot open. A version whose box does not open is left out of the
  ring (`buildKeyRing`), so one bad grant costs that version, not the room.
  A failed re-read keeps a ring already loaded (`afterFailedKeyRead`): only a
  member that never loaded one is `error`, so one failed `/keys` read never
  refuses commits or holds inbound links.
- **Signals are not encrypted.** Only links are E2E. Presence and
  telepresence signals (`src/telepresence.ts`) travel to the link server as
  sent.
- **Room keys are sealed to DIDs.** A member's X25519 key is the Montgomery
  form of the Ed25519 key in its `did:key`. The language seals itself
  (`sealToDid`, src/encryption.ts) and opens with the `agentOpenSealed(box)`
  host import (`AgentAdapter.openSealed`); it never holds an agent secret,
  and auth sends no key. `tests/sealed-box.ts` is a noble reference of the
  executor's opening for the mock agents; the test vector in
  `tests/encryption.test.ts` is pinned in
  `rust-executor/src/agent/sealed_box.rs` too: changing the format orphans
  every sealed room key.
- **E2E encryption wire format.** Client and server share the
  `EncryptedBatch` shape (`{ciphertext, nonce, key_version}`) of a batch
  commit. The server treats the batch as opaque (it checks only its shape)
  and stores only sealed `encryptedKey` boxes (the executor's sealed box:
  ephemeral X25519 ECDH + HKDF-SHA256 + AES-256-GCM). Key generation and
  sealing happen exclusively client-side. The server stores no member keys:
  the ACL is DIDs.
- **E2E integration coverage via test matrix.** The integration suite
  (`tests/js/tests/integration.test.ts`) runs the full neighbourhood test
  battery for both `[holochain]` and `[server-link]` link-language
  configurations. Since E2E activates automatically for every room, the
  `[server-link]` leg exercises the full init → key generation → encrypt →
  sync → decrypt → grant pipeline through two real AD4M executors.

## Testing approach

Every `src/*.ts` module except `index.ts` and `adapters-deno.ts` is pure
(no `ad4m:host`, no real network, no real WebSocket) and has a corresponding
`tests/*.test.ts` using hand-rolled mock adapters. `tests/fake-link-server.ts`
holds the shared ones: `MockStorage`, `MockTransport` (routes; a later route
wins) and `FakeLinkServer`, an in-memory server with the link server's log
rules (dense log, OR-Set of hashes, XOR revision, `/render`, `/sync`,
`/missing`, `/commit`); `sync.test.ts` and `store.test.ts` use them.
`tests/integration.test.ts` runs the language against the real link server
(`link-server/src`) in-process. `tests/encryption.test.ts` runs the
real `@noble/*` primitives end-to-end (no mocking crypto) so a broken wire
format or swapped key genuinely fails the round trip.
