# AGENTS.md — link-server

Self-hostable link language server for AD4M. Fastify + ws + better-sqlite3, single process, single SQLite file per deployment. No external services (no Redis, no Postgres) — this is meant to run on a community's own small hardware.

## Build / run / test

```bash
pnpm --filter @coasys/identity-wasm build   # first for `npm test` and for a server with --membrane-store-keys: they load identity-wasm/pkg at start (`tsc` and a server without keys do not)
npm install        # NODE_ENV must not be "production", or npm skips devDependencies
                    # (typescript, tsx) and both `npm run build` and `npm test` break.
npm run build       # tsc -> dist/, then chmod +x dist/index.js
npm test            # node --import tsx --test tests/*.test.ts (node:test, no mocks of the server)
npm run dev          # tsx src/index.ts directly, no build step
node dist/index.js --port 3456 --data ./my-data
```

If `npm install` reports "N packages have install scripts not yet covered by allowScripts" (better-sqlite3's native build, esbuild's postinstall), run `npm approve-scripts <pkg>` for each and re-run install. This writes an `allowScripts` block into `package.json` — that's expected and should stay committed.

Images: a push to the branch `staging` or `main` that touches `link-server/` or the identity store's sources makes `.github/workflows/services.yml` run `npm ci`, the build and the tests on Node 22 and push `ghcr.io/coasys/link-server:<commit sha>`. Deploy by the digest.

Deploys: the same run calls
`deploy/services/deploy.sh` on the environment's host over SSH (a push to `staging` deploys staging at once,
a push to `main` deploys production after the `production` environment's reviewers approve); the host's env file sets
`PORT`, `AUTO_ADMIT`, the operator variables; `/health` is the gate. Host setup and rollback by
hand: `deploy/services/README.md`. `docker-compose.yml` stays for a community's own host. The image builds from the repo root (`docker build -f link-server/Dockerfile .`): its `wasm` stage builds `identity-wasm/pkg` from `ad4m-identity-core`, and its `test` stage runs `npm test` (the workflow runs that stage first). The server and the package sit at `/app/link-server` and `/app/identity-wasm/pkg`, as in the repo.

## Architecture

Composition root is `src/server.ts` (`buildServer(opts)`), wired in this dependency order (no cycles):

```
types.ts        shared types + pure hash/canonicalization helpers, no deps
db.ts           better-sqlite3 wrapper, schema, all queries incl. commit (the OR-Set merge transaction)
auth.ts         did:key <-> raw ed25519 pubkey (base58btc hand-rolled, no bs58 dep), sign/verify, challenge store, JWT session manager
encryption.ts   the SealedBox type (the AD4M executor's sealed box); tests/sealed-box.ts seals and opens it as clients do
rate-limit.ts   sliding-window limiter of requests or bytes per key, fully standalone
telepresence.ts online/offline + grace-period timers; DOES NOT import ws.ts (returns state, caller broadcasts) to avoid a cycle
ws.ts           WebSocket connection registry + telepresence message routing; imports auth.ts + telepresence.ts
routes.ts       all HTTP handlers; imports everything above
log-tail.ts     in-memory ring buffer of recent log lines (both apps' pino output, teed from stdout) for the operator's live log view
operator.ts     optional loopback-only operator app (admission UI + /api, incl. the /api/logs SSE stream); shares db/auth/ws with routes.ts, page in operator-page.ts
server.ts       composition root: builds db/auth/telepresence/ws, registers routes, builds the operator app when asked
index.ts        CLI arg parsing, calls buildServer + app.listen
```

`RouteContext` (defined in `routes.ts`) is the one bag of wired dependencies passed into `registerRoutes`. If you add a new module that needs to reach into storage or auth, wire it through `server.ts` and add it to that context rather than reaching for a singleton/global.

### Data model

- **Batch commits only.** A commit is a `BatchCommit`: one `EncryptedBatch` (`{ciphertext, nonce, key_version}`) and the `added`/`removed` link hashes (64 hex each) in the clear. `parseBatchCommit` refuses anything else (400), so a per-link diff or a plaintext link never enters the log.
- **Schema.** `links (room_id, hash BLOB(32), sequence)`, primary key `(room_id, hash)`, `WITHOUT ROWID`, index `(room_id, sequence)`: the live OR-Set, each hash with the sequence of the commit that added it; it holds no link. `diffs (room_id, sequence, revision BLOB(32), author_did, timestamp, key_version, nonce TEXT, added BLOB, removed BLOB, ciphertext TEXT)`, unique `(room_id, sequence)`: the log, append-only, never mutated and never pruned. `added`/`removed` hold the hashes the commit changed, packed 32 bytes each; `revision` is the room's revision just after the commit; `nonce` and `ciphertext` are the base64 the client sent, because better-sqlite3 reads a TEXT value several times faster than a BLOB and the log reads (`hex()` in SQL for the BLOB columns) dominate `/render` and `/sync`; `ciphertext` is the last column, so a read of the columns before it does not load it. Sequences are dense per room (1, 2, 3, ...).
- **`db.commit` is the one write.** In one transaction it inserts each added hash not live yet and not removed by the same commit (the removal wins), deletes each removed hash that is live, XORs each hash it changed into the revision, and appends a log entry with only those hashes. A commit that changes nothing (a resend, or adds and removes that cancel out) appends nothing: the route replies `{}` and broadcasts nothing, and a client must not move its cursor on it. A partly new commit logs and broadcasts only the part that changed (`{type: "diff", entry}` on the WebSocket, the same entry shape as `/sync`).
- **Revision is a content hash, not a sequence number**: the XOR of every live link hash (an empty room is `EMPTY_REVISION`, 64 zeros), stored with each log entry, so `revisionAt(sequence)` is one read. A commit costs O(1) per link whatever the room's size. Two rooms with the same live links converge to the same revision no matter what order or how many commits got them there; this is load-bearing for tests that assert convergence.
- **Reads.** `/sync?since=N` pages the log after N (`entriesSince`) and answers the head's sequence. `/render?after=A&upto=U` pages the entries in `(A, U]` that still add a live link (`liveEntries`): for each, `added` names only its hashes still live (a live hash's `sequence` is that entry) and `removed` is empty. It reads the sequences the live set names in `(A, U]` first (index `(room_id, sequence)`), then only those log rows, so an entry whose links were all removed is never read and a long removed history costs a render nothing. `upto` is the head when the first page omits it; the client sends it back so every page reads the same entries, `(A, U]`, and `revision` is the room's revision at `upto`. Each page reads the live set at the time of its request, so a link removed after `upto` while the pages are read is missing from the later pages; the client's tail from `upto` applies that removal. `POST /missing {hashes}` (at most `MAX_MISSING_HASHES`, 10000) answers the hashes that are not live and the head's sequence, so a client can tell whether the answer is of the state it has applied. The log is never pruned: a member whose cursor is behind dropped rows would silently lose those entries (BUG-118). Any future compaction must come with an answer that tells a client its cursor is too old, and a client that renders on it.
- **Pages.** The server sizes `/render` and `/sync` pages (`routes.ts`): about `PAGE_BYTES` (1 MB) of entries and at most `MAX_PAGE_ITEMS` (5000) link hashes, `added` plus `removed`. An entry larger than either limit goes alone, never split. `next` is the last sequence of a full page (the next page's `since` or `after`), null on the last. There is no unpaged answer. `pnpm run bench` measures a large room.
- **Compression.** `@fastify/compress` compresses JSON answers above 1 kB for a client sending `Accept-Encoding`; request decompression is off so a compressed upload cannot grow past `bodyLimit`.
- **Removal is by hash, and the server checks no link signature.** `removed` lists hashes, and the server takes them as given: any member that knows a hash can remove that link, and hashes are in the clear in `/render` and `/sync`. The server cannot decrypt a link, so it cannot verify its author: each `LinkExpression` keeps its signature inside the encrypted batch, and only a client with the room key can read it. AES-GCM makes a changed batch fail to open. What the server does check is the JWT and the room ACL.

### Auth

- **Critical signing convention:** The AD4M executor's `agentSignStringHex` signs `SHA-256(message.as_bytes())`, NOT the raw message bytes. The auth route hashes the challenge with SHA-256 before verifying the ed25519 signature. If you add any new endpoint that verifies a DID-signed payload, use `hashMessageForVerify()` (exported from `auth.ts`) before calling `verifyHex()`.
- DID pubkey extraction follows the `did:key` ed25519 convention exactly: strip `did:key:z`, base58btc-decode, drop the 2-byte multicodec prefix (`0xed, 0x01`), left with the raw 32-byte pubkey. No external DID resolution — the key is self-contained in the string.
- JWTs are real (jose, HS256, secret persisted in `server_identity` under `key_type='jwt-secret'`) **and** backed by a `sessions` row. Both must be valid. This lets ACL removal revoke access immediately (delete the session row) rather than waiting for JWT expiry — removing a DID from a room's ACL returns `401 session expired or revoked` on their very next request, not a lazy `403` on next ACL check.
- ACL membership is re-checked on *every* authenticated request (not just at login), so revocation is immediate everywhere, not just on new logins.

### `GET /rooms/:roomId/peers`

The spec text was internally ambiguous — the endpoint table calls it "authenticated DIDs for this room" while the telepresence section ties `/peers` to the online-agent list. This implementation returns **currently-online agents** (from `telepresence.getOnlineAgents`), matching the more detailed telepresence section. The full ACL member list (online or not) is `GET /rooms/:roomId/acl`.

### E2E encryption trust model — opaque link data

**The server treats link data as opaque.** It never decrypts a batch's `ciphertext`; it only checks that a commit has exactly `{batch: {ciphertext, nonce, key_version}, added, removed}` with 64-hex hashes, and stores the ciphertext and nonce as the base64 it received. The server's role in E2E is limited to key *storage and distribution*: it stores sealed (encrypted) room key envelopes and serves them to the appropriate members. All key generation, sealing, and encryption/decryption of actual link content happens client-side (in the server-link-language).

There's no "enable E2E" endpoint and no per-room E2E state. **Every room is E2E from creation**: the commit route refuses a plaintext link (400) in every room, before any key exists, and `GET /keys` answers `200 {keys: []}` to a member without a key (never 404). The admin's first `POST /rooms/:roomId/keys/rotate` stores key version 1; every subsequent call rotates to a new version. Rotation is admin-only. The admin's language client generates the AES-256-GCM room key locally, seals it to the DID of every ACL member, connected or not (ephemeral-X25519 ECDH + HKDF-SHA256 + AES-GCM, see `tests/sealed-box.ts`), and POSTs only the sealed boxes. The server validates that each DID exists in the ACL and that each box has the expected shape, then stores the sealed copies. **The server never sees the plaintext room key.** A DID added to the ACL *after* a rotation appears in `membersNeedingHistoricalKeys` (`GET /keys/missing`, any member); any member holding a version may `POST /keys/grant` it to that DID. The grant route refuses (403) a version the caller does not hold and validates every entry before storing any; `addRoomKeyIfMissing` keeps the first box per member and version.

**`key-needed` on sign-in.** `/auth` broadcasts `{type: "key-needed", did}` (excluding the joiner) when the signing-in DID lacks a version of the room's key, so an online member grants it even if the joiner's WebSocket never connects. It fires on every sign-in while the key is missing. It is not presence: only the WebSocket sends `peer-joined`, so a sign-in does not make the DID an online peer. Bundles that do not know `key-needed` ignore it (the WS client's `default` case).

**Member keys are DIDs**: a member's X25519 key is the Montgomery form of the Ed25519 key in its `did:key`, so clients compute it from the DID and the server stores none. `/auth` takes `{did, challenge, signature}` only; the ACL response is `[{did}]`.

**WebSocket keepalive**: connections use a 30-second ping/pong heartbeat. Sockets that miss a pong get terminated. This prevents stale connections from accumulating on the server.

### Operator listener

`--operator-port` + `--operator-token-file` start a second Fastify app (`operator.ts`) on loopback. It lets the server operator list rooms and add/remove DIDs without the room admin's DID key. It is a separate app, not a route prefix, so the public port can never serve it. Any change to who can reach it must keep these properties, each covered by `tests/operator.test.ts`:
- The token comes from a mode-600 file only (never argv/URL), and the request log never sees headers.
- Every `/api` call carries the signed-in login (`X-Forwarded-User`, set by the proxy; trusted only because the listener is loopback). Every ACL change is stored in `acl_changes` with that login. The `/acl` route stores the admin DID.
- Every POST carries an allowed `Origin` (or `Referer`), as a CSRF guard for the cookie sign-in.
- Removal goes through `removeMember()` in `routes.ts` (ACL row, sessions and sockets together). The page script builds DOM with `textContent` only, because room ids and DIDs are client-chosen strings (log lines carry them too).
- Membrane (`tests/membrane.test.ts`, `src/membrane.ts`): with `membraneStoreKeys` (`--membrane-store-keys`, `MEMBRANE_STORE_KEYS`) the second step of `POST /rooms/:roomId/auth` needs a valid `X-Coasys-Membrane` header to create a room or to join by auto-admit; a listed member needs none. `src/membrane.ts` loads `@coasys/identity-wasm` (`../../identity-wasm/pkg`, the Rust code of `ad4m-identity-core/src/membrane.rs`, the same as the gateway and relay-login run) and maps its error to `MembraneError`. The vectors (`ad4m-identity-core/vectors/membrane.json`) are tested in Rust and in `identity-wasm`; `tests/membrane.test.ts` pins only that the route uses the verifier and answers its reasons. The route keeps the raw body (`keepBody`, at most 16 KiB) because the request signature covers its hash. A room keeps no identity: `rooms.admin_did` names the device, and the identity store maps it to its `did:scid`. There are no quotas by identity.
- Admission (`tests/admission.test.ts`): allowlist unless `autoAdmit`. The mode is logged at startup and returned by `/api/whoami`; the page shows it. The server keeps no queue of refused joins: the operator admits a DID the person sends them.
- `GET /api/logs` (`tests/log-stream.test.ts`) streams `LogTail` as Server-Sent Events and hijacks the reply, so the `onSend` hook does not run for it: it sets its own headers. Its open streams are ended in a `preClose` hook, or `close()` would wait on them. Events carry no id: every (re)connect gets the whole buffer and the page clears its list on `open`, keeping at most as many rows as `LogTail` holds (1000), so a row goes when its line leaves the buffer. Both apps log through one tee destination (`server.ts`); tests pass `logger: true` with a `logDestination` sink to keep stdout quiet.

## Known gotchas

- **better-sqlite3 must be `^13`, not the `^11` a stale brief might specify.** `^11.x`'s native addon uses V8 APIs (`Object::GetPrototype`, `PropertyCallbackInfo::This`, `Context::GetIsolate`) removed in the V8 shipped with newer Node majors — it fails to compile with an opaque `node-gyp`/`make` error, not a clear version-mismatch message. `^13` ships bundled prebuilds for common platforms (linux-x64/arm64, darwin, win32) and needs no native toolchain on those.
- **Dockerfile still installs `build-essential`/`python3`** in the build stage as a fallback in case a deploy target's platform/libc isn't covered by better-sqlite3's bundled prebuilds (e.g. unusual arches). The final runtime image doesn't carry these — the build stage's `node_modules` (already pruned to `--omit=dev`) is copied forward, not reinstalled.
- **WebSocket test pitfall**: the server sends `online-agents` synchronously as part of completing the upgrade. If a test attaches its `message` listener *after* `await`-ing the socket's `open` event, that first message can already have fired and be lost — attach listeners immediately after `new WebSocket(...)`, before awaiting open. See `tests/helpers.ts`'s `collectMessages` usage in `tests/ws.test.ts`.
- `tests/helpers.ts`'s `waitFor()` accepts a predicate that itself returns a `Promise<boolean>` — always `await` it internally. Passing an async predicate to a naive `while (!predicate())` loop is a classic bug: a Promise is always truthy, so the loop exits on the first check without ever awaiting the real result.

## Testing conventions

Every test file boots a real server (`tests/helpers.ts` `startTestServer`) on `127.0.0.1:0` (random free port) with a fresh temp-dir SQLite file, and drives it over real HTTP/WebSocket via `fetch`/`ws`. Nothing about the server is mocked. `startTestServer` defaults `telepresenceGraceMs` to 300ms (so offline-transition tests don't need multi-second sleeps) — override via its `opts` when a test needs the real production defaults.
