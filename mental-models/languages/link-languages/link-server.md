# Link server

The **link server** is a self-hosted Node.js process, separate from the executor, that stores the links of **link-server rooms** for the [server link language](server-link-language.md). It runs on Fastify, `ws` and `better-sqlite3`, with one SQLite file. Every commit is one sealed batch, kept whole in the room's log (`diffs`) with the link hashes it adds and removes; the room's live links are a set of hashes, each naming the log entry that added it (`links`). Agents authenticate with their `did:key` and get a JWT backed by a session row.

**Why:** A community can run it on small hardware with no other services. The revision is the XOR of the active link hashes, so two rooms with the same links have the same revision. The server never decrypts link data, and it accepts only sealed batches, so every room is end-to-end encrypted from creation.

**Parent:** [Link languages](README.md)

<details><summary>How it works</summary>

| Route | Does |
|---|---|
| `POST /rooms/:id/auth` | step 1: challenge; step 2: verify the Ed25519 signature over `sha256(challenge)`, issue a JWT |
| `POST /rooms/:id/commit` | apply a batch's additions and removals in one transaction; log the batch and push it to WebSocket peers with only the hashes that changed, and answer its sequence and revision; nothing (`{}`) for a commit that changed nothing |
| `GET /rooms/:id/sync`, `/render`, `/revision` | one page of log entries after `since`, with the head sequence; one page of the entries in `(after, upto]` that still add a live link, naming only those hashes, pinned at `upto` by the first page; the head's revision |
| `POST /rooms/:id/missing` | which of at most 10000 link hashes the room does not hold, with the head sequence |
| `GET /rooms/:id/peers` | online agents |
| `GET` / `POST /rooms/:id/acl` | room members and admin |
| `/rooms/:id/keys`, `/keys/rotate`, `/keys/missing`, `/keys/grant`, `DELETE /keys/:version` | room keys as sealed boxes, one per member and version: the admin rotates; any member grants only versions it holds, the first box stored wins, and the grantee's sockets get `keys-granted`; a member drops its own box |
| `POST /rooms/:id/admin/transfer` | hand over the admin role |

1. The first DID that authenticates to an unknown room id creates the room and becomes its admin.
2. Other DIDs need an ACL entry (or `--auto-admit`). With `--membrane-store-keys`, creating a room and joining by auto-admit also need a membrane: the header `X-Coasys-Membrane` of the second `auth` step, a pass of the [identity store](../../agents/identity/person-identity/admission.md) for an identity it admitted and a request signature by its device key (`401 membrane-required`; the room keeps only the device DID as its admin). A listed member needs none. Removing a DID from the ACL deletes its sessions and closes its sockets.
3. A commit carries one sealed batch and the hashes it adds and removes; the client computes each hash. The server checks no link signature: it removes a link by its hash for any admitted member. A commit that adds and removes the same hash removes it. Each JWT may send 32 MiB of commit bodies a minute (by the bytes received, not by commits); a commit past that budget gets `429` with `retryAfterSec`, and so does every later commit of that JWT until the refused one fits, so commits keep their order.
4. A DID that authenticates while it lacks a version of the room key is announced to the room as `key-needed`, so an online member grants the key. `key-needed` is not presence: only a WebSocket connection gives `peer-joined`.
5. `/render` and `/sync` always answer one page, sized by the server: about 1 MB and at most 5000 items, an entry counted with all its hashes, a larger entry alone (a `limit` parameter is ignored); `next` names the following page, `null` on the last. JSON answers over 1 kB are compressed (br or gzip) when the request sends `Accept-Encoding`.
6. `--operator-port` with `--operator-token-file` and at least one `--operator-origin` (or `OPERATOR_ORIGINS`; without one the process exits at start) starts a second, loopback-only app for the **link-server operator** (list rooms, change ACLs, audit log, the admission mode, live server logs). `GET /api/logs` streams the last 1000 log lines of both apps (`LogTail`), then each new one, as Server-Sent Events. The link-server operator is the person who runs the server; in the rest of ADAM, "operator" is the executor's administrator.

</details>

<details><summary>Where in the code</summary>

- [link-server/AGENTS.md](../../../link-server/AGENTS.md), [link-server/README.md](../../../link-server/README.md): design and invariants.
- [link-server/src/server.ts](../../../link-server/src/server.ts): `buildServer`, wiring.
- [link-server/src/routes.ts](../../../link-server/src/routes.ts): HTTP routes, `removeMember`, the render cursor.
- [link-server/src/db.ts](../../../link-server/src/db.ts): schema, `commit`, `liveEntries`, `entriesSince`, `missing`.
- [link-server/src/membrane.ts](../../../link-server/src/membrane.ts): the membrane check: it runs `ad4m-identity-core`'s `membrane.rs` as `@coasys/identity-wasm`.
- [link-server/src/auth.ts](../../../link-server/src/auth.ts): `did:key` decoding, challenges, `hashMessageForVerify`, JWT sessions.
- [link-server/src/encryption.ts](../../../link-server/src/encryption.ts), [ws.ts](../../../link-server/src/ws.ts), [telepresence.ts](../../../link-server/src/telepresence.ts), [operator.ts](../../../link-server/src/operator.ts), [operator-page.ts](../../../link-server/src/operator-page.ts).
- [link-server/src/rate-limit.ts](../../../link-server/src/rate-limit.ts): `SlidingWindowLimiter`, requests or bytes per key and window.
- [link-server/src/log-tail.ts](../../../link-server/src/log-tail.ts): `LogTail`, the in-memory buffer of recent log lines; `teeDestination`.
- [link-server/tests/](../../../link-server/tests): every test boots a real server.

</details>