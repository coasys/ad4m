# @coasys/link-server

A self-hostable link language server for [AD4M](https://github.com/coasys/ad4m). Communities run this on their own hardware; AD4M agents authenticate with their DID and sync link data through it. Think Matrix homeserver, but purpose-built for AD4M link sync instead of chat.

**Companion package:** [`server-link-language`](../bootstrap-languages/server-link-language/README.md) — the AD4M link language that talks to this server.

![Setup & Join Guide](guide.svg)

## Quickstart

```bash
cd link-server
docker compose up -d
```

Or from a checkout of this repository (see [Development](#development)):

```bash
node dist/index.js --port 3456 --data ./my-data
```

The server generates its own JWT signing secret on first run (`<data-dir>/data.sqlite`) and creates rooms on demand — there's no separate provisioning step.

## Run with Docker

Build and start the server. The image builds from the repo root (compose does that): it compiles the membrane check, the Rust code of `ad4m-identity-core`, to WASM, so the first build takes a few minutes and needs the whole checkout. Without compose: `docker build -f link-server/Dockerfile -t link-server .` from the repo root.

```bash
cd link-server
docker compose up -d
```

The server listens on port 3456 and stores data in a named Docker volume (`link-server-data`). Override settings with environment variables:

```bash
PORT=4000 AUTO_ADMIT=true docker compose up -d
```

| Variable | Default | What it does |
|---|---|---|
| `PORT` | `3456` | Listen port (host and container) |
| `AUTO_ADMIT` | `false` | Admit every authenticating agent automatically |

The Dockerfile includes a `HEALTHCHECK` that polls `GET /health` every 30 seconds. Use `docker inspect` or `docker compose ps` to confirm the container reports healthy.

To stop:

```bash
docker compose down        # stop the container (data persists in the volume)
docker compose down -v     # stop and delete the data volume
```

## Usage

### Configuration

Control the server through environment variables or CLI flags:

| Environment variable | CLI flag | Default | What it does |
|---|---|---|---|
| `PORT` | `--port` | `3456` | Listen port |
| `DATA_DIR` | `--data` | `./data` | Storage directory (SQLite database) |
| `AUTO_ADMIT` | `--auto-admit` | `false` | Admit every agent automatically when they authenticate |
| `MEMBRANE_STORE_KEYS` (comma-separated) | `--membrane-store-keys` | none | Multikeys of an identity store. When set, creating a room and joining by auto-admit need a [membrane](#membrane). Unset: no membrane, as before |
| `BODY_LIMIT` | `--body-limit` | `10485760` | Maximum HTTP request body size in bytes (10 MiB) |
| `OPERATOR_PORT` | `--operator-port` | off | Also serve the [admission UI](#admission-ui-operator-listener) and its API on this port (1-65535; the proxy needs a fixed port) |
| `OPERATOR_HOST` | `--operator-host` | `127.0.0.1` | Address of the operator listener; must be loopback |
| `OPERATOR_TOKEN_FILE` | `--operator-token-file` | none | File (mode 600) holding the operator API token; required with `--operator-port` |
| `OPERATOR_ORIGINS` (comma-separated) | `--operator-origin` (repeatable) | none | Origin the admission page is served from; POSTs from anywhere else are refused. Required with `--operator-port` |
| `OPERATOR_LABEL` | `--operator-label` | none | Instance name shown on the admission page (`staging`, `prod`) |

### Rooms

No room creation step needed. When the first agent authenticates against a room ID, the server creates that room and promotes the agent to **admin**. Every subsequent agent must pass the room's access control before they can read or write.

### Admission mode

The server runs in one of two modes. It logs the mode at startup (`admission mode: …`), and the operator page shows it at the top.

| Mode | Set by | A DID that is not in the room's ACL |
|---|---|---|
| **allowlist** (default) | nothing; `AUTO_ADMIT` unset or false | is refused (`403`) until someone admits it. The language keeps retrying, so the person sees "joining space" until then. |
| **auto** | `AUTO_ADMIT=true` or `--auto-admit` | is added to the ACL when it proves its key, and joins at once. |

In both modes, the first DID to authenticate against a new room creates it and becomes its admin.

### Membrane

A server of a Coasys universe runs with `--membrane-store-keys <the universe's identity store keys>` (`identityStore.keys` of its seed). Then the second step of `POST /rooms/:roomId/auth` (the one with the signed challenge) must carry the header `X-Coasys-Membrane` when it would create the room, or add the DID to the ACL by auto-admit. The header holds a pass that one of the keys signed for an identity the store admitted, and a request signature by the device key the pass names. The request names this server's `Host` header, `POST`, the path and the hash of the body, and it expires within 120 seconds. A reverse proxy must pass the `Host` header on. A DID that the ACL lists signs in without the header. The server makes no network call to check it. The room keeps only the device DID as its admin; the identity store maps that key to its `did:scid`.

Without a valid header the answer is `401 {"error":"membrane-required","reason":"<reason>"}`: `missing`, `malformed`, `pass-expired`, `pass-too-long`, `request-expired`, `request-too-long`, `audience`, `method`, `path`, `body`, `pass-signature` or `request-signature`. The server makes no room and no ACL entry then. Without `--membrane-store-keys` a self-hosted server runs with no membrane.

### Approving DIDs (allowlist mode)

1. The person who wants to join reads their DID in their app (`did:key:z6Mk…`) and sends it to the operator or the room admin.
2. The operator opens the room on the operator page, pastes the DID into **Admit DID** and submits. Without the page, the operator calls `POST /api/rooms/:roomId/acl` on the operator listener, or the room admin admits it through `/acl` (below).
3. The person's next retry joins.

### Managing access

Without `AUTO_ADMIT`, only the admin can access the room. The admin adds or removes members through the `/acl` endpoint:

```bash
# Add a member
curl -X POST https://your-server:3456/rooms/YOUR_ROOM/acl \
  -H "Authorization: Bearer $ADMIN_TOKEN" \
  -H "Content-Type: application/json" \
  -d '{"action": "add", "did": "did:key:z6Mk..."}'

# Remove a member
curl -X POST https://your-server:3456/rooms/YOUR_ROOM/acl \
  -H "Authorization: Bearer $ADMIN_TOKEN" \
  -H "Content-Type: application/json" \
  -d '{"action": "remove", "did": "did:key:z6Mk..."}'

# List all members
curl https://your-server:3456/rooms/YOUR_ROOM/acl \
  -H "Authorization: Bearer $ADMIN_TOKEN"
```

For open communities, start the server with `AUTO_ADMIT=true` and skip member management entirely.

Removing a DID ends its access at once: its sessions are revoked and its open WebSockets are closed (code `4005`).

### Admission UI (operator listener)

The `/acl` endpoint needs a JWT of the room admin's DID, and only the executor holding that agent's key can get one. The neighbourhood's creator is often on a laptop, so whoever runs the server can turn on a second listener with a small web page and API to list rooms and admit or remove DIDs:

```bash
umask 077; openssl rand -hex 32 > /srv/link-server/operator-token     # mode 600, never on argv
link-server --host 127.0.0.1 --port 13102 --data /srv/link-server/data \
  --operator-port 13104 --operator-token-file /srv/link-server/operator-token \
  --operator-origin https://admin.example.org --operator-label prod
```

One listener serves one instance. Run staging and prod as separate servers with separate operator ports, mounted at separate paths, so a page never switches between instances.

- The listener binds to loopback only and refuses any other address. It is a separate Fastify app, so the public port never serves it.
- Every `/api/*` call needs `Authorization: Bearer <operator token>`, compared in constant time. The token is read from a file that only its owner may read. It never goes on argv or into a URL, and the request log has no headers in it.
- Every `/api/*` call also needs `X-Forwarded-User`, the signed-in login (GitHub login syntax). The proxy sets it from the sign-in subrequest. The header is trusted only because the listener is loopback-only and reached through that proxy, and the proxy must overwrite any value a client sends.
- CSRF: the sign-in is a cookie, so every `POST` needs an `Origin` from `--operator-origin`. When a browser sends no `Origin`, a `Referer` on that origin is accepted instead. A request with neither is refused, as is one marked `Sec-Fetch-Site: cross-site`. `POST` also needs `Content-Type: application/json`.
- **Who admitted whom:** every admit and remove is stored in the `acl_changes` table with the login (`source: "operator"`) and logged as `operator acl change`. Changes the room admin makes through `POST /rooms/:id/acl` are stored too, with the admin DID (`source: "room-admin"`). `GET /api/rooms/:id` returns the last 100 as `history`, and each member's `addedBy` (the latest add over the whole history). A repeated add or a removal of a non-member changes nothing and is not recorded.
- The operator only manages rooms that exist (rooms are still created by their first agent). The operator cannot remove the room admin.
- **Live logs:** the page shows the server's log as it is written (both listeners), with a level filter. `GET /api/logs` streams it as Server-Sent Events: the last 1000 lines first, then each new one. A reconnect gets the last 1000 lines again and the page starts its list over. If the sign-in has expired, the panel stops updating: reload the page. The lines are kept in memory only, at most 8 streams are open at once, and a stream sends `X-Accel-Buffering: no` and a comment line every 15 s, so nginx neither buffers it nor closes it as idle. The lines are what the server already writes to stdout: no headers, so no tokens.

**Trust model.** This gives the operator no power it does not already have: the server owns the ACL (and the SQLite file). But it makes ACL changes by the operator a supported path. Every member's server-link-language grants the room keys it holds to every ACL member that lacks them, so **a DID the operator admits can read the room's encrypted history** once any member holding the keys has been online. Only run this listener where the server's operator is trusted with membership. Removing a member does not rotate the room key: the removed DID keeps the keys it had, but the ACL check stops it from fetching anything new.

**Wiring it behind a sign-in.** Put a reverse proxy in front that signs the human in and injects the token, so the browser never holds it. With nginx and [oauth2-proxy](https://oauth2-proxy.github.io/oauth2-proxy/) (GitHub provider, `github_users` allowlist = the operators), on a host of its own:

```nginx
server {
    listen 443 ssl;
    server_name link-admin.example.org;
    # ssl_certificate ... ;
    add_header X-Robots-Tag "noindex, nofollow" always;
    client_max_body_size 16k;

    location /oauth2/ {
        proxy_pass http://127.0.0.1:4181;       # oauth2-proxy for this host
        proxy_set_header Host $host;
        proxy_set_header X-Real-IP $remote_addr;
        proxy_set_header X-Forwarded-Proto $scheme;
        proxy_set_header X-Auth-Request-Redirect "";
    }
    location = /oauth2/auth {
        internal;
        proxy_pass http://127.0.0.1:4181;
        proxy_pass_request_body off;
        proxy_set_header Content-Length "";
        proxy_set_header Host $host;
        proxy_set_header X-Real-IP $remote_addr;
        proxy_set_header X-Forwarded-Proto $scheme;
        proxy_set_header X-Forwarded-Uri $request_uri;
    }
    location @sign_in { return 302 /oauth2/start?rd=$request_uri; }

    location / {
        auth_request /oauth2/auth;
        error_page 401 = @sign_in;
        auth_request_set $op_user $upstream_http_x_auth_request_user;
        auth_request_set $op_cookie $upstream_http_set_cookie;
        add_header Set-Cookie $op_cookie;
        add_header X-Robots-Tag "noindex, nofollow" always;

        proxy_pass http://127.0.0.1:13104;
        # One line, root-only file (mode 600):  proxy_set_header Authorization "Bearer <operator token>";
        # proxy_set_header replaces whatever Authorization the client sent.
        include /etc/nginx/snippets/link-admin-token.conf;
        proxy_set_header Host $host;
        proxy_set_header X-Forwarded-User $op_user;   # set here, never passed through
        proxy_set_header Cookie "";                   # the sign-in cookie stays at the proxy
        proxy_set_header X-Real-IP $remote_addr;
    }
}
```

```toml
# oauth2-proxy.cfg (client secret and cookie secret in files, not here)
provider = "github"
client_id = "<GitHub OAuth app for link-admin.example.org>"
client_secret_file = "/path/to/client-secret"        # mode 600
cookie_secret_file = "/path/to/cookie-secret"        # mode 600
redirect_url = "https://link-admin.example.org/oauth2/callback"
github_users = ["alice", "bob"]
email_domains = ["*"]
http_address = "127.0.0.1:4181"
reverse_proxy = true
upstreams = ["static://202"]
set_xauthrequest = true
cookie_name = "_link_admin_oauth2"
cookie_secure = true
cookie_samesite = "lax"
```

The page uses relative URLs, so it also works mounted under a path on a host that already has an oauth2-proxy sign-in, one path per instance: `location /link-admin/staging/ { ... proxy_pass http://127.0.0.1:13105/; }`. Start that instance with `--operator-origin https://<that host>`.

### Connecting AD4M agents to this server

The server handles storage and sync — it does not speak AD4M on its own. The companion [**server-link-language**](../bootstrap-languages/server-link-language/README.md) bridges the gap: AD4M agents load that language, which then connects to this server, authenticates, and syncs links automatically. See that package for instructions on publishing the language and creating neighbourhoods.

### End-to-end encryption

Every room's links are end-to-end encrypted from creation: the server refuses plaintext links in every room, before any key exists. The admin's language rotates in key version 1 before its first commit, and members wait for a key before they commit anything. Presence and telepresence signals are relayed as sent, not encrypted.

E2E encryption uses **true client-side key generation**: the admin's language client generates each room key locally, seals it to the DID of every ACL member (the X25519 form of the DID's Ed25519 key; ephemeral X25519 ECDH + HKDF-SHA256 + AES-256-GCM, the AD4M executor's sealed box), and uploads only the sealed boxes. The server never sees the plaintext key and stores no member keys: the ACL is DIDs.

```bash
# Mint the first room key, or rotate it (admin only).
# The client generates the key, seals it to each ACL member's DID,
# and POSTs only sealed boxes:
curl -X POST https://your-server:3456/rooms/YOUR_ROOM/keys/rotate \
  -H "Authorization: Bearer $ADMIN_TOKEN" \
  -H "Content-Type: application/json" \
  -d '{"keys": [{"did": "did:key:z6Mk...", "encryptedKey": {"ephemeralPublicKey": "...", "nonce": "...", "ciphertext": "..."}}], "commitment": "<sha256 hex>"}'
```

A rotation seals the new version to every ACL member, including members that never connected; each reads it the next time it connects or refreshes its key ring. Every room rejects plaintext commits, so a client without keys cannot write until it receives them.

A member added after a rotation gets the versions it lacks from any member holding them: every member's language reads `GET /keys/missing` and seals the versions it holds to the members lacking them (`POST /keys/grant`, see `src/room-keys.ts` in server-link-language). The server accepts a grant only of versions the granter holds, and keeps the first box stored per member and version.

The server cannot see inside a box, so a member could grant a key that opens but is not the room's. Each rotation therefore carries a `commitment` (SHA-256 of `ad4m:room-key-commitment:v1` and the key), returned with every box from `GET /keys`. A member keeps an opened key only if it matches; otherwise it drops its own box (`DELETE /keys/:version`), the version shows as missing again, and a member holding it grants it.

## How it works

- **Rooms** are independent link-sync spaces, identified by an opaque `roomId` the client chooses. The first agent to authenticate against a room becomes its admin.
- **Auth** is DID challenge-response: an agent proves control of its `did:key` ed25519 key by signing a server-issued nonce, and receives a JWT scoped to `(did, roomId)`.
- **ACL** gates every room endpoint. Only the admin can add/remove DIDs.
- **Links** are stored as an append-only log of sealed batch commits plus a table of the live link hashes (an OR-Set), each with the sequence of the commit that added it. The server holds no link in the clear and no link apart from its commit's batch. The log is never pruned: it is what `/sync?since=N` answers from, and a member whose cursor is N gets every entry after N. Compacting the log would need an answer that tells a client its cursor is too old, so that client renders again; the server has none. Each commit adds one row, so a deployment's disk grows with its rooms' history: size the volume for it, since a write fails once SQLite cannot grow its file. The **revision** is the XOR of the live link hashes, stored with each log entry: order-independent, so two servers with the same live links converge to the same revision regardless of how they got there.
- **WebSocket** push delivers committed diffs and telepresence events in real time.
- **E2E encryption** is on from creation in every room: a commit's whole `LinkExpression`s (author, timestamp, proof, and data) become one opaque ciphertext blob. The server sees only `{ciphertext, nonce, key_version}` (base64) plus the client-computed link hashes it adds and removes, for the OR-Set, stores and sends them as the client wrote them, and refuses any other commit.

See [`AGENTS.md`](./AGENTS.md) for architecture, file layout, and implementation decisions made where the spec was ambiguous.

## API

All endpoints except `/rooms/:roomId/auth` require `Authorization: Bearer <jwt>`.

```text
POST /rooms/:roomId/auth      { did } -> { challenge }
                               { did, challenge, signature } -> { token, expiresAt }
POST /rooms/:roomId/commit    { batch: { ciphertext, nonce, key_version }, added: string[], removed: string[] } -> { sequence, revision }
                               (added and removed are link hashes, 64 lowercase hex; 400 for any other shape)
                               (-> {} when the commit changes nothing)
GET  /rooms/:roomId/sync      ?since=<sequence> -> { entries: Entry[], sequence (the head), next }
GET  /rooms/:roomId/render    ?after=<sequence>[&upto=<sequence>] -> { entries: Entry[], upto, revision (at upto), next }
POST /rooms/:roomId/missing   { hashes: string[] (at most 10000) } -> { missing: string[], sequence (the head) }
                               (Entry = { sequence, batch, added, removed, revision }: a commit as logged, with the
                                room's revision just after it)
GET  /rooms/:roomId/revision  -> { revision, sequence }
GET  /rooms/:roomId/peers     -> { peers: string[] }               (currently online agents)
POST /rooms/:roomId/acl       { action: "add"|"remove", did } (admin only)
GET  /rooms/:roomId/acl       -> { admin, members: [{did}] }
GET  /rooms/:roomId/keys       -> { keys: [{encryptedKey, version, commitment}] }   (empty before the caller holds a key)
DELETE /rooms/:roomId/keys/:version -> { deleted }      (the caller's own box only)
GET  /rooms/:roomId/keys/missing  -> { membersNeedingHistoricalKeys: [{did, missingVersions}] }
POST /rooms/:roomId/keys/grant    { targetDid, keys: [{version, encryptedKey}] } -> { granted }
                                   (any member; 403 for a version the caller does not hold)
POST /rooms/:roomId/keys/rotate { keys, commitment } (admin only) -> { version, recipients, membersNeedingHistoricalKeys }
GET  /rooms/:roomId/ws              (WebSocket upgrade — first message must be {type:"auth",token:"<jwt>"})
```

Every endpoint above answers CORS for any origin (`Access-Control-Allow-Origin: *`, `Retry-After` exposed), so a language that runs in a browser can call it. Auth is the bearer token, never a cookie. The operator listener below does not answer CORS.

Operator listener (only with `--operator-port`; all `/api/*` need the operator token):

```
GET  /                          admission page (+ /admin.js, /admin.css; CSP default-src 'self', no inline styles or scripts)
GET  /api/whoami                -> { operator, instance, admission: "allowlist" | "auto" }   (X-Forwarded-User, --operator-label)
GET  /api/rooms                 -> { rooms: [{ id, admin, createdAt, memberCount }] }
GET  /api/rooms/:roomId         -> { id, admin, createdAt,
                                     members: [{ did, addedAt, online, addedBy: { actor, source, at } | null }],
                                     history: [{ did, action, actor, source, at }] }   (newest first, last 100)
POST /api/rooms/:roomId/acl     { action: "add"|"remove", did } -> same as GET /api/rooms/:roomId
GET  /api/logs                  -> text/event-stream; the last 1000 lines, then each new one; each event:
                                     data = { level, time, msg, ...pino fields } (a non-JSON line: { msg })
                                     (404 when logging is off, 429 past 8 open streams)
```

JSON answers over 1 kB are compressed (br or gzip) when the request sends `Accept-Encoding`, and sent plain when it does not. `/render` and `/sync` always answer one page of about 1 MB of entries and at most 5000 link hashes (`added` plus `removed`); the server sizes pages. An entry larger than either limit is sent alone in its own page and never split. See the next section.

### Commits are sealed batches

One commit is one sealed blob, `batch` = AES-256-GCM over the compressed JSON `{additions, removals}`, plus the link hashes it adds (`added`) and removes (`removed`) in the clear. The server stores the blob once, in the log at the commit's sequence, and a live-set row per added hash with no data.

A commit that changes nothing (every added hash already live or removed by the same commit, every removed hash absent) is not logged and not broadcast; its reply is `{}`. A partly new commit logs and broadcasts only what changes: the batch with only its new hashes. The WebSocket push is `{type: "diff", entry}`, the same entry `/sync` returns.

An agent that signs in while it lacks a version of the room's key is announced to the room's online members as `key-needed {did}`, so a member holding the key grants it even when the joiner never opens a WebSocket. `key-needed` is not presence: only a WebSocket connection sends `peer-joined`.

### Paged snapshot, then tail

A large room's full link set does not fit one request: 30 000 encrypted links are 28 MB of JSON, more than a client's 10 s fetch deadline receives on a slow link, and the server serialises it on its one event loop while every other member waits. So a client loads a room in two bounded phases. This is the pattern for any HTTP link language that syncs through this server:

1. **Snapshot, pinned at a sequence.** `GET /render?after=0` returns the first page and `upto`, the room's latest sequence at that moment. Each later `GET /render?after=<next>&upto=<upto>` returns the next page under the same `upto`. `upto` is a sequence bound, not a fixed snapshot: each page reads the links live at the time of its request. The pages are the log entries up to `upto` that still add a live link, in sequence order, each naming in `added` only its hashes still live and nothing in `removed`; an entry whose links were all removed is left out. `next` is the last sequence of the page, `null` on the last page. `revision` is the room's revision at `upto`.
2. **Tail the log from `upto`.** `GET /sync?since=<upto>` returns the entries after `since` that fit a page; `next` is the `since` of the following page, `null` on the last. `sequence` is the room's head.

The snapshot is for a client's first load only. A client that has applied anything holds a cursor (a sequence), and on every later start it tails `/sync` from that cursor instead: the log after it carries every add and remove. That relies on the server keeping the whole log.

Why this is correct under concurrent writes: a link added after `upto` gets a later sequence, so it never appears in a snapshot page; a link removed while the pages are read drops out of the pages not yet read. Every add and remove after `upto` is in the log, so the tail brings each change the pages missed, and applying a removal of a link the client never got is a no-op.

What a client does:

- On its first load (no cursor), apply and emit each entry of each page as it arrives, and move its cursor to the entry's sequence. Apply no WebSocket push while the pages are read: the pages or the tail bring that entry, and a push applied before the cursor moves to `upto` can add a link whose removal at or below `upto` the client then skips. A load cut off part way resumes from `/sync?since=<cursor>`: every entry after the cursor is in the log.
- After the last page, set its cursor to `upto`.
- Then tail `/sync?since=<cursor>` page by page, applying an entry only when its sequence is the cursor + 1 and moving the cursor to it. A WebSocket push further ahead means pushes were missed: pull `/sync` first.
- To tell which of its links the room no longer holds, ask `POST /missing` with their hashes. The answer's `sequence` says which state it is of: it matches the client's state only when it equals the client's cursor.

`pnpm run bench` measures a 30 000-link room (`LINKS=` to change it): bytes and time for every page of `/render` and `/sync`, and for the largest and slowest one, with and without compression, and the bytes the database stores per link at one link per commit (`BATCH=` to change it) and at 1000. With `PERF_RESULTS_DIR` set it writes the totals and the largest and slowest page as `link-server-bench.json`, which the nightly `link-scale` job records.

### WebSocket messages

Server -> client: `diff`, `telepresence-signal`, `telepresence-broadcast`, `online-agents`, `peer-joined`, `peer-left`, `status-changed`, `key-needed {did}` (a member signed in without every room key version), `keys-granted {versions}` (to the grantee's sockets after a stored grant), `auth-error`.
Client -> server: `auth { token }` (first message only), `telepresence-signal { toDid, payload }`, `telepresence-broadcast { payload }`, `set-online-status { status }`.

### Rate limits

100 req/min per IP on `/auth`, 300 req/min per JWT on room endpoints (`/commit` included), 2000 req/min per JWT on `/missing`, and 32 MiB of request bodies per minute per JWT on `/commit`. The commit budget counts the body bytes the server receives, with or without `Content-Length`, not commits: a publish of 100 000 links sends about 19 MB of commit bodies and does not wait, while one member cannot write more than 32 MiB a minute into a room. A single commit up to the 10 MiB body limit always fits an empty window. After a refused commit, the JWT's later commits are refused too until the refused one fits, so a smaller commit never passes ahead of a larger one. Sliding window, in-memory. `429` responses carry `Retry-After` in seconds and `retryAfterSec` in the body.

## Development

```bash
pnpm --filter @coasys/identity-wasm build   # once, for `npm test` and for a server with membrane store keys (needs Rust, the wasm32 target and the wasm-bindgen CLI of Cargo.lock); a server without keys never loads it
npm install       # NODE_ENV must not be "production" or devDependencies won't install
npm test          # node's built-in test runner, tests/*.test.ts
npm run build     # tsc -> dist/
npm run dev       # tsx src/index.ts, no build step
```

Tests boot a real server per test (random port, temp SQLite file) and drive it over real HTTP/WebSocket — there are no mocks of the server itself.

## Known limitations

### E2E encryption — trust model and remaining gaps

Key generation happens exclusively client-side — the admin generates each
room key locally, seals it to members' DIDs, and uploads only sealed boxes.
The server never touches plaintext key material, and it holds no member key it
could swap: a member's X25519 key follows from its DID.

**Remaining gaps:**

- **The ACL is the server's.** An operator who adds a DID to the ACL gets the
  room keys sealed to it by the next member online (see the trust model
  above).
- **A member can spoil a grant.** The server cannot check the key inside a
  box. A member that grants a box holding a wrong key for a version stores the
  first box for that member and version. The recipient's language finds that
  the key does not match the version's `commitment`, leaves the version out of
  its key ring and drops its own box (`DELETE /rooms/:roomId/keys/:version`).
  The version then shows as missing again, and a member holding it grants it
  again. Until then the recipient cannot open the links of that version. Only
  a member of the room can do this, and only for versions it holds. A member
  that grants a wrong box again after each drop can win that race every time;
  removing it from the ACL stops it in allowlist mode. With `AUTO_ADMIT` the
  server admits it again at its next sign-in.

### E2E encryption — other future requirements

- **Admin succession / key revocation:** if the room admin's key gets
  compromised, no mechanism exists to rotate admin authority or revoke a
  leaked agent key retroactively. A compromised admin can seal new room keys
  for arbitrary recipients. Future work: admin transfer endpoint, key
  revocation list, and forward-secrecy ratchet for room keys.
- **Perfect forward secrecy:** room keys are long-lived. Compromising a room
  key exposes all past ciphertext sealed under it. A ratchet or epoch-based
  key rotation would bound the exposure window.
