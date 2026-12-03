# AGENTS.md — server-link-language

Persistent, repo-scoped memory for this project. Update this file whenever
an architectural decision, gotcha, or convention changes — it is the source
of truth reloaded on every session in this tree.

## What this is

An AD4M link language (`@coasys/ad4m-ldk`, modern `defineLanguage()`
pattern) that syncs a perspective through a self-hosted `link-server`
instance: HTTP for auth/commit/catch-up-sync/peers/ACL/E2E-key-fetch, native
WebSocket for real-time diff push and telepresence. Implements all five
link-language capabilities: `perspective-commit`, `perspective-sync`,
`perspective-query`, `peers`, `telepresence`.

Scaffolded from `ad4m-link-language-template` (pure/impure adapter
separation, esbuild + Deno bundling, Node/tsx unit tests). See `README.md`
for the full architecture writeup.

Lives in the `ad4m` monorepo at `bootstrap-languages/server-link-language/`.
`package.json`'s `@coasys/ad4m-ldk` dependency uses `workspace:*`, and the
`ad4m-ldk` resolution in `esbuild.ts`/`tsconfig.json` points to the
monorepo's own layout (`../../ad4m-ldk/...`, same convention every other
`bootstrap-languages/*` package uses) — see "Build / test / typecheck"
below.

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
src/store.ts               — local link store (indexed) + sync cursor (revision, sequence)
src/api.ts                  — typed HTTP client, one function per server endpoint
src/auth.ts                  — DID challenge-response + JWT-expiry-driven token refresh
src/ws-client.ts               — WebSocket lifecycle: typed dispatch, send queue, exponential-backoff reconnect
src/sync.ts                     — commit / catch-up / bootstrap; the ONE inbound path (applyInboundCommit → openedOrHeld → applyAndEmit), held links (retryHeld)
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
- **`applyAndEmit` (src/sync.ts) is the only place that calls `emitDiff`.**
  The AD4M executor discards `perspectiveSyncSync()`'s return value —
  `emitPerspectiveDiff` is the only thing that makes an inbound link
  queryable. HTTP catch-up (`catchUp()` → `applyInboundCommit`), the
  WebSocket `"diff"` handler (wired in `index.ts`), the startup snapshot
  (`bootstrap()`) and `retryHeld()` all go through `openedOrHeld` and
  `applyAndEmit`. Opening a batch is async, so this work runs one item at a
  time in arrival order (`inOrder`): a small push must not overtake a large
  batch before it. It emits the change to the store (additions it lacked,
  removals of links it held), so every link that enters the store is
  emitted once and repeats emit nothing. If you add a new inbound-diff
  source, route it through these — do not call `store.applyDiff` + emit
  separately.
- **A link no key opens yet is held, never dropped.** `openedOrHeld` stores
  the batch under `held-batch/<sequence>` and each hash it names under
  `held/<link_hash>` with its op and that sequence; a later op on the same
  link replaces it (an accepted local `commit` too: it releases the held ops
  of older batches on its links), and a batch no held link names any more is
  dropped. `retryHeld()` opens what the key ring opens, then releases each
  record still held and applies its op with no `await` between them, so the host never
  stores one without the other: `setupKeyRing` calls it
  after every successful load, `catchUp` at the end of every cycle (re-reading
  `/keys` first while anything is held). Because nothing is lost the cursor
  may move past held links; there is no recovery re-bootstrap, key-ring-size
  trigger or refresh cooldown. Never make delivery depend on a one-shot
  request succeeding (BUG-103: a single `/render` timeout after a key grant
  lost a member's history).
- **A fresh member's render is retried until its last page.** Only a fresh
  member renders: cursor 0 and no render stored. A member whose cursor is
  above 0 never renders again; it tails `/sync` from its cursor, which brings
  every change because the link server keeps the whole diff log. The stored
  `render/progress` is the "render needed" state; there is no in-memory flag.
  `init` calls `needRender()` before authenticating: at cursor 0 it stores
  the first page's cursor unless a previous run left a render unfinished, so
  a render that never ran (authentication failed first) is retried too. While it is
  stored, `catchUp` ends with `retryRenderIfDue()`, the same shape as the
  `/keys` re-read above. It resumes the render in the background (one at a
  time, `_rendering`, which `bootstrap` joins; catch-up does not wait for
  it), after a 10 s backoff that doubles per failure up to 5 min and resets
  on the last page; `bootstrap` itself ignores the backoff. This is not the
  deleted key-ring re-bootstrap: it runs only while a render is stored, and
  stops at the last page. Without it a fresh member whose first render
  failed would never load the room (BUG-115). One exception: a store that
  does not hash to the room's revision renders again (below). The host's
  `httpFetch` fails a call after a 10 s stall or past its budget (10 s plus
  64 KiB/s of the bytes moved), and the language
  cannot raise it for `/render`.
- **A batch the key it names does not open costs that batch only.** Its
  ciphertext or payload is malformed, and a key version is fixed by its
  rotation's commitment, so no key ever opens it: `openWireBatch` logs it and
  returns `UNOPENABLE`, inbound skips it and `retryHeld` releases its links.
  It must never throw: a throw aborts the rest of a catch-up page whose
  cursor has already moved, and the held links `retryHeld` released before
  it. An entry that is not a batch commit (a per-link diff) is skipped the
  same way, with a log line.
- **Commit: the store follows the server, nothing is echoed.**
  `sync.commit()` writes a diff to the language's store only after the
  server accepted the POST, so a failed commit leaves no local-only links.
  It does NOT emit the diff back to the executor: the executor committed
  those links and already holds them (the echo made it re-persist,
  re-index and re-publish every link). When the server's answer puts the
  commit at exactly cursor + 1 the cursor moves past it, so catch-up does
  not fetch our own links back; otherwise another agent's diff is in
  between and the cursor stays. A commit that changed nothing on the
  server (a resend) gets a reply with no sequence and leaves the cursor.
- **The first-load snapshot is paged and resumable.** `bootstrap()` stores
  `render/progress` before the first `/render` page and after each one.
  While a render is stored, `catchUp()` does not tail `/sync`: the snapshot
  replaces the log up to its `upto`. `applyInboundCommit` applies nothing then either: a WebSocket
  push before the first page is inside the snapshot, one after it is in the
  tail. The render's last page is followed by the tail from `upto`, inside
  the same single flight. Nothing is removed after the last page: a fresh
  store holds only the pages and its own commits, which the server has, in
  the snapshot or the tail. A resumed render keeps its `upto`, so the tail
  needs the log after it, which the server keeps.
- **`render()` and `missing(links)` answer only a store that is the room.** The link server's
  revision is the XOR of the active links' `link_hash`, and a member computes
  each `link_hash` (`wireLinkHash`). So a store with its held ops applied
  (`linksRevision`, src/store.ts) must hash to the revision stored with the
  cursor. `render()` and `missing()` return null (unknown) while a render is stored or when
  the store does not hash to it: the executor's fallback sync pushes every
  shared link the language lacks, so a short store made it push most of the
  room again (12,303 of 12,803 links on staging, 2026-11-10).
  The store keeps that XOR as it changes (`links-xor`: `putLink` of a link it
  lacked, `removeLink` of one it held; a store without the key computes it
  once from `allLinks()`), and the held ops in memory. With no link held, the
  check lists no keys. While any link is held, `linksRevision` reads the wire
  hashes of all stored links from `allLinks()` once and keeps them until the
  held set is empty again. The executor asks `missing` (export
  `perspectiveSyncMissing`) in batches of 500 links instead of reading
  `render()`; it answers the links of the batch the store lacks with one
  `hasLink` lookup each, or two for a link whose predicate is empty or absent:
  such a link matches the same link stored with the other form. `currentRevision()` stays the stored revision, never null:
  the executor reads a null revision as "nothing committed yet".
  `healIfShort`: once per start, after a catch-up that reached the room's
  head, a store that does not hash to the room's revision stores a render
  (the same paged, resumable one) and loads the room again. Builds before
  #1641 left such stores: every WebSocket push moved the cursor to its own
  sequence, so a member whose `/render` had failed held only the pushes and
  its own commits at a cursor near the head, and since #1644 a cursor above
  0 never rendered again. The render only adds, so a link the store holds
  and the room does not (or one no key opens) keeps it unknown until the
  next start's heal.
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
- **A 401 replaces the session.** `commit`, `bootstrap` and `catchUp` run
  their request through `withToken` (src/sync.ts): on a 401 it drops the
  cached token (`invalidateToken` → `auth.invalidateSession()`),
  re-authenticates and retries once. A WebSocket `auth-error` drops the
  token before the reconnect for the same reason.
- **The KV write cost is the host's.** `ad4m:host`'s KV
  (rust-executor/src/js_core/host.js) keeps the store in memory and
  rewrites its file once at the end of the turn that changed it, so the
  store's one key per link is cheap within one synchronous `applyDiff`.
  Keep store writes for a diff in one turn (no `await` between them).
- **`sync.sync()` always does an HTTP catch-up**, regardless of WebSocket
  connection state. This is deliberate, not a missing optimization: because
  `since` only advances after a diff is actually applied, a live WebSocket
  that already pushed everything makes the catch-up a no-op (empty
  `diffs[]`) by construction. Do not add an `if (wsConnected) return early`
  branch — it duplicates state that's already correctly tracked by the
  sequence cursor and is an easy place to reintroduce a missed-diff bug.
- **Local store is always plaintext.** E2E encryption operates only at the
  wire boundary (`sealBatch`/`openBatch` in `src/encryption.ts`, called from
  `src/sync.ts`'s `commit` and `openWireBatch`). Every room is E2E: `commit`
  throws without a key ring and inbound skips an entry that is not a sealed
  batch. `render()`/`queryLinks()`
  never deal with ciphertext — if you're touching decryption logic outside
  `sync.ts`'s wire-translation functions, you're probably in the wrong
  place.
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
`tests/*.test.ts` using hand-rolled mock adapters (`MockStorage`,
`MockTransport`, `MockAgent` — defined locally per test file, not shared,
matching the template's convention). `tests/encryption.test.ts` runs the
real `@noble/*` primitives end-to-end (no mocking crypto) so a broken wire
format or swapped key genuinely fails the round trip.
