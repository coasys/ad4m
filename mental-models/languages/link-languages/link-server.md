# Link server

The **link server** is a self-hosted Node.js process, separate from the executor, that stores the links of **link-server rooms** for the [server link language](server-link-language.md). It runs on Fastify, `ws` and `better-sqlite3`, with one SQLite file. A room's active links are a set keyed by link hash; every commit also goes into a diff log, which the server keeps whole. Agents authenticate with their `did:key` and get a JWT backed by a session row.

**Why:** A community can run it on small hardware with no other services. The revision is the XOR of the active link hashes, so two rooms with the same links have the same revision. The server never decrypts link data, and it accepts only encrypted links or sealed batches, so every room is end-to-end encrypted from creation.

**Parent:** [Link languages](README.md)

<details><summary>How it works</summary>

| Route | Does |
|---|---|
| `POST /rooms/:id/auth` | step 1: challenge; step 2: verify the Ed25519 signature over `sha256(challenge)`, issue a JWT |
| `POST /rooms/:id/commit` | apply additions and removals in one transaction; log and push to WebSocket peers only what changed, nothing for a commit that changed nothing |
| `GET /rooms/:id/sync`, `/render`, `/revision` | one page of diffs since a sequence number, each with its sequence; one page of the active links and batches, pinned at sequence `upto` by the first page; current revision |
| `GET /rooms/:id/peers` | online agents |
| `GET` / `POST /rooms/:id/acl` | room members and admin |
| `/rooms/:id/keys`, `/keys/rotate`, `/keys/missing`, `/keys/grant`, `DELETE /keys/:version` | room keys as sealed boxes, one per member and version: the admin rotates; any member grants only versions it holds, the first box stored wins, and the grantee's sockets get `keys-granted`; a member drops its own box |
| `POST /rooms/:id/admin/transfer` | hand over the admin role |

1. The first DID that authenticates to an unknown room id creates the room and becomes its admin.
2. Other DIDs need an ACL entry (or `--auto-admit`). Removing a DID from the ACL deletes its sessions and closes its sockets.
3. A commit is per link or a batch. A per-link commit carries encrypted `LinkExpression`s; a removal resends the original, so its hash equals the addition's. The route refuses a link whose data is not exactly `{ciphertext, nonce}` or that has no `link_hash`; that client-supplied `link_hash` is the link's hash. The server checks no link signature: it removes a link by its hash for any admitted member. A commit that adds and removes the same hash removes it. A batch commit carries one sealed blob and the hashes it adds and removes; the server stores the blob once in the diff log and serves it from `/render` with its still-active hashes.
4. A DID that authenticates while it lacks a version of the room key is announced to the room as `key-needed`, so an online member grants the key. `key-needed` is not presence: only a WebSocket connection gives `peer-joined`.
5. `/render` and `/sync` always answer one page, sized by the server: about 1 MB and at most 5000 items, a batch counted with all its active hashes, a larger diff or batch alone (a `limit` parameter is ignored); `next` names the following page, `null` on the last. JSON answers over 1 kB are compressed (br or gzip) when the request sends `Accept-Encoding`.
6. `--operator-port` with `--operator-token-file` and at least one `--operator-origin` (or `OPERATOR_ORIGINS`; without one the process exits at start) starts a second, loopback-only app for the **link-server operator** (list rooms, change ACLs, audit log, the admission mode, live server logs). `GET /api/logs` streams the last 1000 log lines of both apps (`LogTail`), then each new one, as Server-Sent Events. The link-server operator is the person who runs the server; in the rest of ADAM, "operator" is the executor's administrator.

</details>

<details><summary>Where in the code</summary>

- [link-server/AGENTS.md](../../../link-server/AGENTS.md), [link-server/README.md](../../../link-server/README.md): design and invariants.
- [link-server/src/server.ts](../../../link-server/src/server.ts): `buildServer`, wiring.
- [link-server/src/routes.ts](../../../link-server/src/routes.ts): HTTP routes, `removeMember`, the render cursor.
- [link-server/src/db.ts](../../../link-server/src/db.ts): schema, `applyDiffAndAppend`, `activeLinksAfter`, `diffsSince`.
- [link-server/src/auth.ts](../../../link-server/src/auth.ts): `did:key` decoding, challenges, `hashMessageForVerify`, JWT sessions.
- [link-server/src/encryption.ts](../../../link-server/src/encryption.ts), [ws.ts](../../../link-server/src/ws.ts), [telepresence.ts](../../../link-server/src/telepresence.ts), [operator.ts](../../../link-server/src/operator.ts), [operator-page.ts](../../../link-server/src/operator-page.ts).
- [link-server/src/log-tail.ts](../../../link-server/src/log-tail.ts): `LogTail`, the in-memory buffer of recent log lines; `teeDestination`.
- [link-server/tests/](../../../link-server/tests): every test boots a real server.

</details>