# Server Link Language

An [AD4M](https://ad4m.dev) link language that syncs a perspective through a
self-hosted [**link-server**](../../link-server/README.md)
instance — HTTP for auth, commit, and catch-up sync; a native WebSocket for
real-time diff push, presence, and telepresence. It implements
`perspective-commit`, `perspective-sync`, `peers` and `telepresence`. It holds
no link: the executor keeps the perspective, and the language keeps only its
place in the room's log (so it has no `perspective-query`). Every room's links are end-to-end encrypted from creation:
they leave the agent only as ciphertext, and there is no plaintext mode.
Presence and telepresence signals are not encrypted (`src/telepresence.ts`):
the link server relays them as sent.

Built on the modern [ALDK](https://github.com/coasys/ad4m/tree/dev/ad4m-ldk)
(`@coasys/ad4m-ldk`) pattern — see
[`ad4m-link-language-template`](https://github.com/coasys/ad4m-link-language-template)
for the skeleton this project extends.

![Setup & Join Guide](guide.svg)

## Prerequisites

- **[Deno](https://deno.land/)** (v1.32+) — the executor runtime and the build script
- **[Node.js](https://nodejs.org/)** (v22.20+ on 22.x or v24.7+, for brotli in `CompressionStream`) + npm/pnpm — dev dependencies and tests
- **`@coasys/ad4m-ldk`** cloned at a sibling path (`../ad4m/ad4m-ldk/js/`), or set `AD4M_LDK_ENTRY` to the compiled `lib/index.js`

## Quick start

```bash
NODE_ENV=development pnpm install     # or npm install
deno run --allow-all esbuild.ts       # -> build/bundle.js
node --experimental-vm-modules --import tsx --test tests/*.test.ts
npx tsc --noEmit
```

## Usage

### For neighbourhood creators

#### 1. Run a server

Deploy a [**link-server**](../../link-server/README.md) instance on your own hardware. One command gets you started:

```bash
npx @coasys/link-server --port 3457 --data ./my-data
```

See the [link-server README](../../link-server/README.md) for Docker setup, access control, and encryption options.

#### 2. Publish the language template (one time)

Register the language code on the AD4M network. This only needs to happen once — after that, everyone reuses the same template address.

```bash
ad4m languages publish ./build/bundle.js \
  --name server-link-language \
  --description "Link language syncing through a self-hosted link-server" \
  --possible-template-params SERVER_URL,UID
```

This returns a **template address** (content hash). Save it — you need it in the next step.

If someone else already published the template, skip this step and use their template address.

#### 3. Create an instance pointing at your server

Fill in the template with your server's URL and a unique identifier:

```bash
ad4m languages apply-template-and-publish <template-address> \
  '{"SERVER_URL": "https://your-server.example.com:3457", "UID": "'$(uuidgen)'"}'
```

`UID` guarantees a unique language address and server-side room. Each `UID` maps to exactly one room on the server — the language hash depends only on `SERVER_URL` and `UID`, so no other template parameter can cause address collisions.

This returns an **instantiated language address** — the template code with your server details baked in.

#### 4. Create a neighbourhood

```bash
ad4m perspectives create                              # → perspective UUID
ad4m neighbourhoods create <perspective-UUID> <instantiated-language-address>
```

This returns a **neighbourhood URL** (`neighbourhood://Qm...`). Share it with anyone you want to invite.

Your agent — the first one to connect — automatically becomes the room's admin on the server.

### For users joining a neighbourhood

One command:

```bash
ad4m neighbourhoods join neighbourhood://Qm...
```

Everything else happens automatically:

- The language code downloads (with the server URL and room ID already filled in)
- Your agent authenticates with the server using your DID
- All existing links pull down to your perspective
- A live connection opens for real-time updates

No server address to type, no account to create, no configuration needed. The neighbourhood URL contains everything.

Once joined, the neighbourhood works like any other. Links you create sync to the server and push to every connected agent in real time. Links from other agents appear as they arrive. If your connection drops, the language reconnects and catches up on anything it missed.

## The server this language talks to

[`link-server`](../../link-server/README.md) — a
self-hosted HTTP+WebSocket server. One "room" = one AD4M neighbourhood.

### HTTP

| Method & path | Purpose |
|---|---|
| `POST /rooms/:roomId/auth` | DID challenge-response. Step 1: `{did}` → `{challenge}`. Step 2: `{did, challenge, signature}` → `{token}`; the call that creates the room makes the caller its admin |
| `POST /rooms/:roomId/commit` | Push one sealed batch `{batch: {ciphertext, nonce, key_version}, added, removed}`, the link hashes in the clear → `{sequence, revision}`, or `{}` when the commit changed nothing |
| `GET /rooms/:roomId/sync?since=<sequence>` | One page of the log entries after `sequence`: about 1 MB and at most 5000 link hashes (`added` plus `removed`), except that an entry larger than either limit goes alone on its page → `{entries[] ({sequence, batch, added, removed, revision}), sequence (the head), next}` |
| `GET /rooms/:roomId/render?after=<sequence>[&upto=<sequence>]` | One page (the same limits as `/sync`) of the room's live links at the time of the request, from the entries in `(after, upto]` (`upto` is the head when absent): the entries that still add a live link, each with only those hashes in `added` and `removed: []` → `{entries[], upto, revision (at upto), next}` |
| `POST /rooms/:roomId/missing` | `{hashes}` (at most 10000) → `{missing (the hashes the room does not hold), sequence (the head)}` |
| `GET /rooms/:roomId/peers` | Connected agent DIDs → `{peers: string[]}` |
| `GET /rooms/:roomId/revision` | `{revision, sequence}` |
| `GET /rooms/:roomId/acl` | `{admin, members: [{did}]}` |
| `GET /rooms/:roomId/keys` | This agent's sealed room key versions → `{keys: [{encryptedKey, version, commitment}]}`. An empty list means this agent waits for one; an error status, 404 included, is an error |
| `POST /rooms/:roomId/keys/rotate` | Room admin: `{keys, commitment}`, a new version sealed to every ACL member and the commitment to its key (`roomKeyCommitment`) |
| `DELETE /rooms/:roomId/keys/:version` | Any member: drops its own box for a version whose key does not match the commitment, so a holder grants it again |
| `GET /rooms/:roomId/keys/missing` | Any member: `{membersNeedingHistoricalKeys: [{did, missingVersions}]}` |
| `POST /rooms/:roomId/keys/grant` | Any member: `{targetDid, keys: [{version, encryptedKey}]}`, only versions the caller holds |

### WebSocket — `/rooms/:roomId/ws`

Server → client: `diff`, `telepresence-signal`, `telepresence-broadcast`,
`online-agents`, `peer-joined`, `peer-left`, `status-changed`,
`key-needed {did}` (a member signed in without every room key version: the
language grants it the keys; not presence), `keys-granted {versions}` (to the grantee's sockets after a stored grant: the
language refreshes its key ring and catches up), `auth-error`.
Client → server: `telepresence-signal`, `telepresence-broadcast`,
`set-online-status`.

This language uses the **native `WebSocket` global** — no socket.io. The
executor's language sandbox runs a full `deno_runtime` worker (not a bare
`deno_core` isolate), so `WebSocket`/`fetch`/`crypto` are present; see
`src/adapters-deno.ts` `DenoWebSocketFactory`.

## Architecture

### Pure / impure separation

- **Pure** (`src/types.ts`, `src/store.ts`, `src/adapters.ts`, `src/api.ts`,
  `src/auth.ts`, `src/sync.ts`, `src/ws-client.ts`, `src/telepresence.ts`,
  `src/encryption.ts`, `src/room-keys.ts`) — no `ad4m:host` imports. Everything talks to the
  outside world through the `Transport` / `StorageAdapter` / `AgentAdapter`
  / `RuntimeAdapter` / `WebSocketFactory` interfaces in `src/adapters.ts`,
  swapped for mocks in tests.
- **Impure** (`src/adapters-deno.ts`) — wraps `ad4m:host` imports and the
  native `WebSocket` global. Only imported from `index.ts` during `init()`.

### Module map

| Module | Responsibility |
|---|---|
| `src/store.ts` | The cursor (the last log entry applied and the room's revision after it) + the entries held for a key; no link |
| `src/api.ts` | Typed HTTP client for every server endpoint |
| `src/auth.ts` | DID challenge-response flow + token expiry tracking/refresh |
| `src/ws-client.ts` | WebSocket lifecycle: connect, typed message dispatch, send queue, exponential-backoff reconnect |
| `src/sync.ts` | Commit (not emitted back: the pull reads it from the log like any entry) / the pull (a fresh member's render, then the log from the cursor) / `missing`; the single inbound path |
| `src/telepresence.ts` | Online-agent roster + outbound signal/broadcast/status |
| `src/encryption.ts` | Room keys sealed to DIDs (through the executor), key ring, commit batches (brotli, then AES-256-GCM) |
| `src/room-keys.ts` | Room admin's rotation and any member's grants of the versions it holds |
| `index.ts` | Wires it all together behind `defineLanguage()` |

### The `emitPerspectiveDiff` rule

The AD4M executor **discards the return value of `perspectiveSyncSync()`**.
The only way an inbound link becomes queryable is calling
`emitPerspectiveDiff(diff)`. Every inbound entry in this language (HTTP
`/sync` entries, WebSocket `"diff"` pushes and `/render` snapshot entries
alike) goes through one function in `src/sync.ts`, `receive`, and `emit` is
the only place that calls it. `receive` runs one entry at a time in arrival
order, since opening a batch is async. It applies an entry once: a `/sync`
or pushed entry when its sequence is the cursor + 1, a `/render` entry when
it is past the cursor. While a render runs, a pushed entry applies nothing:
the render or the `/sync` tail after it brings that entry. In one step it moves the cursor to the entry and
emits the entry's links as the batch has them, removals included. The
executor's store is idempotent, so a link delivered twice changes nothing.
A push further ahead than cursor + 1 starts a pull, which brings the
entries in between. See the module doc comment there before adding a
second inbound path.

### Links that arrive before their key

A member can receive entries encrypted with a room key version it does not
hold yet: it joined before a member holding the key granted it. Such an
entry is **held** (`held/<sequence>` → its key version), never dropped, and
the cursor moves past it. `retryHeld` runs at the end of every pull (init
and a `keys-granted` push start one after loading the key ring); while
entries are held, each pull re-reads `/keys` first. It reads the held
entries the ring now opens again from the log, from the lowest held
sequence, and emits only what each still decides: an addition the room
still holds and a removal the room still lacks (`POST /missing`). The later
entries were applied meanwhile, so a link added and then removed before the
key arrived is never emitted. When an answer's sequence is below the cursor
(an entry past it was applied while `/missing` answered), the held entries
wait for the next retry. One pull runs at a time, and a data reset is a step
of the pull, so nothing else releases or replaces a held entry while the
retry reads it. A batch the key it names does not open
(malformed ciphertext or payload) is logged and skipped, inbound or held: no
key ever opens it, and it costs that one entry only.

### Sync strategy

- `init()` runs the pull (`catchUp`). A member without a cursor first loads
  the room's current state as paged `/render` answers (link-server README,
  "Paged snapshot, then tail"), far cheaper than replaying the whole log.
  The first page pins `upto`, a sequence bound, not a fixed snapshot: each
  page reads the links live at the time of its request, from the entries
  at or below `upto`. A link that an entry after `upto` removes can be
  missing from a later page; the `/sync` tail from `upto` applies every
  change after `upto`. Each entry moves the cursor, and after the last
  page the cursor is `upto`. A member with a cursor tails
  `/sync?since=<cursor>` a page at a time, which brings every change since
  (the server keeps the whole log). A render cut off part way is resumed by
  the next pull from `/sync`, like any member with a cursor: nothing else
  is stored for it. A room whose head is below the `since` of a `/sync`
  (the server lost its data) gets the cursor dropped and one render again.
  That render does not remove from the executor the links the server lost,
  and the executor's fallback sync sends them back to the room. The key
  ring stays as it is: when the server lost its room keys, the entries of
  the rebuilt room do not open. Such a room needs a new start: publish the
  neighbourhood again.
- `commit()` posts the batch and leaves the cursor: the room's log is the
  order, so the pull or a push applies our own entry after the entries the
  server put before it, like any other. The executor already holds our
  links, so reading them back changes nothing.
- The language's storage is the cursor (about 100 bytes, whatever the
  room's size) and one small record per held entry: a member that waits
  for a key holds one record for each entry it cannot open yet.
- `render()` returns null (unknown) and `currentRevision()` the revision at
  the cursor. The executor's fallback sync asks `missing(links)`, which asks
  the server (`POST /missing`) and returns null unless the answer is of the
  state the executor holds: a cursor, nothing held, and the server's head at
  the cursor.
- The WebSocket pushes live diffs. On every (re)connect, `ws-client.ts`'s
  `onOpen` handler also triggers an HTTP catch-up (`GET /sync?since=<cursor>`,
  about 1 MB a page)
  as a belt-and-braces gap-fill for whatever happened while offline.
- `sync.sync()` (called by the runtime on its own timer) always performs the
  same pull. This is deliberately unconditional rather than
  branching on "is the WebSocket connected": because the cursor only advances
  when an entry is applied (or held), a WebSocket that already delivered
  everything live simply gets back an empty `entries[]` — there's no separate
  "skip" branch to get wrong.

### End-to-end encryption

See the doc comment at the top of `src/encryption.ts` for the full design;
summary:

- **Room keys are sealed to DIDs.** A member's X25519 key is the Montgomery
  form of the Ed25519 key in its `did:key`, so it follows from the DID; the
  language never sees an agent secret. It seals itself (`sealToDid`) and
  opens with the executor's `agentOpenSealed` host import, which opens only
  boxes sealed to the agent the language runs for
  (`docs-src/host-contract.md` "Sealed boxes": ephemeral X25519 ECDH,
  HKDF-SHA256, AES-256-GCM, hex `{ephemeralPublicKey, nonce, ciphertext}`).
  Auth carries no key.
- **Distribution.** The room admin seals each new version to every ACL
  member, including members that never connected. Any member holding a
  version grants it to an ACL member lacking it (`src/room-keys.ts`); the
  server accepts a grant only of versions the granter holds.
- **Link confidentiality.** A commit is one batch: `sealBatch` brotli-compresses
  the JSON `{additions, removals}` of whole links (`author`, `timestamp`,
  `proof`, `data`) and seals it once with AES-256-GCM (fresh nonce per
  batch); `openBatch` reverses it. Neither handles a batch whose JSON passes
  `MAX_BATCH_BYTES` (10 MiB of diff JSON, before compression): `sealBatch` throws,
  and `openBatch` stops decompressing there, so a small brotli bomb fails
  instead of filling the memory. The server sees only
  `{batch: {ciphertext, nonce, key_version}, added, removed}`, the hash lists
  holding each link's `link_hash`, a SHA-256 of its canonical plaintext
  fields, for OR-Set matching. The server's request limit (10 MiB by
  default) counts this whole body, base64 ciphertext and hash lists included.
  This language reads only batches, so it
  serves rooms made with it. The language stores no link, encrypted or not.
- **No plaintext mode.** A link leaves only encrypted: without a room key it
  can open (none granted yet, a network error, a corrupt envelope) the agent
  is `pending` or `error` and `commit()` throws, so the executor keeps the
  diff and retries; `commit` throws without a key ring. Inbound, an entry
  that is not a sealed batch is skipped with a log line.
- **Rate limit.** A commit the server rate-limits (429) with a
  `retryAfterSec` in the body (a number, 0 or more) waits that time (at
  most 30 s, under the host's 60 s call deadline) and is sent once more. A
  429 without a usable `retryAfterSec` (absent, not a number, or negative),
  or a second failure, throws.

The `encryptedKey` wire framing (JSON `SealedBox`) is the executor's sealed
box; `link-server` only checks its shape.

## Template variables

```typescript
//!@ad4m-template-variable
const SERVER_URL = "<to-be-filled>";  // e.g. "https://my-server.example.com"

//!@ad4m-template-variable
const UID = "<to-be-filled>";         // unique identifier (UUID), used as server-side room ID
```

Filled in by the executor at publish time. Until then, `init()` runs in an
inert mode (logs and returns without attempting any network I/O).

`UID` serves as the server-side room identifier in all API paths
(`/rooms/:uid/...`). The language hash depends only on `SERVER_URL` and
`UID` — no other parameter can cause address collisions. The human-readable
neighbourhood name lives in the language meta (`name` field), not in the
source code.

Every room is E2E from creation: the link server refuses plaintext links in
every room, before any key exists. The agent that creates the room (its
admin: it is the first to sign in) mints key version 1 in its `init()`,
before its first commit; the commit path rotates too, if `init()` could not,
and reads the ACL again first only if the read at `init()` failed. Members receive keys from any member
holding them (grants run on `peer-joined` and `key-needed`, at init and after every sync); a
member without a key commits nothing until it has one, re-checks `/keys` on
every commit and on every sync while it holds entries it cannot open, and a
`keys-granted` push re-checks at once. There is no plaintext mode.

## Publishing

```json
{
    "languagePath": "./build/bundle.js",
    "languageMeta": {
        "name": "server-link-language",
        "description": "AD4M link language syncing through a self-hosted link-server",
        "possibleTemplateParams": ["SERVER_URL", "UID"],
        "sourceCodeLink": "https://github.com/coasys/ad4m/tree/dev/bootstrap-languages/server-link-language"
    }
}
```

A new bundle is a new template address. Existing neighbourhoods keep the
bundle they were published with.

## License

[Cryptographic Autonomy License v1.0 (CAL-1.0)](LICENSE)
