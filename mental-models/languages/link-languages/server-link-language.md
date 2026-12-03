# Server link language

The **server link language** (`@coasys/server-link-language`) syncs a neighbourhood's links through one [link server](link-server.md), with end-to-end (E2E) encryption under a **room key**. Each neighbourhood is a **link-server room**, named by the template variable `UID`. The server URL is the template variable `SERVER_URL`. The language uses HTTP for auth, commit and catch-up, and a WebSocket for live diffs and telepresence.

**Why:** A small server that a community runs itself gives fast, predictable sync and telepresence. The server refuses plaintext links in every room from creation, so the link-server operator cannot read any link. The other server-backed link language, `centralized-p-diff-sync`, talks to one fixed host and does not encrypt.

**Parent:** [Link languages](README.md)

<details><summary>How it works</summary>

1. `init()`: if `UID` is still the placeholder, the language stays inert (`SERVER_URL` defaults to `https://link.ad4m.dev`). Otherwise it authenticates: `POST /rooms/:id/auth` for a challenge, signs it with `agentSignStringHex`, sends the signature, and gets a JWT.
   A link server admits only DIDs on the link-server room's ACL, unless it runs with `--auto-admit`. The executor and the SDK have no call to add a DID to an ACL: the room's admin uses the link-server operator's page or the HTTP ACL route ([Link server](link-server.md)). The integration tests run the server with auto-admit.
2. E2E setup (`setupKeyRing`): the link-server room's admin creates the first AES-256-GCM room key and seals it to the DID of every ACL member (`sealToDid`, a sealed box). Members fetch their sealed boxes with `/keys` and open them with the host call `agentOpenSealed`; the opened versions form the key ring. A commit waits until the key ring is `ready`. The admin's language rotates keys by itself (`performRotation`) while it holds no room key it can open (`adminRotates`, `adminRotationStep`): at `init()` and before a commit (`rotateKeys` in `src/api.ts` is the HTTP call). Any member holding a key version seals it to ACL members lacking it (`performKeyGrants`): at `init()`, after each sync, and on a `peer-joined` or `key-needed` push. A member re-reads `/keys` on a commit while its key ring is `pending` or `error`, on a `keys-granted` push, and on every pull while it holds entries. A failed read keeps a key ring already loaded (`afterFailedKeyRead`).
3. The language holds no links: the executor's perspective holds them. Its store keeps only the **cursor** (the sequence and revision of the last log entry it applied) and the held entries (`held/<sequence>`, the key version each waits for).
4. `perspectiveCommit` (`commit` in `src/sync.ts`): seal the diff as one batch (`sealBatch`: brotli, then AES-256-GCM under the newest key version) and `POST /commit` it once with the link hashes it adds and removes in the clear. Nothing is stored or emitted back. When the reply's sequence is the cursor + 1, the cursor moves to it, so the pull does not read the commit back. A reply with no sequence (the server already had it all) changes nothing. A rate-limited commit (429) waits the time the server asks for, at most 30 s, and goes once more. A failed commit throws, and the executor keeps the diff in its queue.
5. Inbound (`receive`): every log entry, from `/sync`, a WebSocket `diff` push or `/render`, goes through this one function, one at a time in arrival order (`inOrder`). A `/sync` or push entry applies only when it is the cursor + 1; a `/render` entry applies when it is past the cursor. Each applied entry emits the links its hash lists name, then moves the cursor. The pull keeps none of them. A push further ahead starts a pull (`receivePush`).
6. The pull (`catchUp`, one at a time; run by `init()`, `perspectiveSyncSync`, a WebSocket open, a key grant and a gap in the pushes): with no cursor, it reads the paged `/render` snapshot pinned at `upto` (`renderRoom`), then sets the cursor to `upto`. Then it reads `GET /sync?since=<cursor>` page by page (`tail`). A room whose head is below the cursor (a server reset) drops the cursor and renders once.
7. Held entries: an entry no key opens yet moves the cursor and is held. After every key ring load and every pull, `retryHeld` re-reads the held entries the ring now opens from `/sync`, from the lowest, asks `POST /missing` which of their link hashes the room lacks, and emits only what is still in effect: additions the room holds, removals it lacks. When an entry is applied while `/missing` answers, the held entries wait for the next retry. An entry its named key does not open is skipped, and costs only that entry.
8. `render()` returns null and `currentRevision()` the revision at the cursor. `perspective-sync.missing` asks `/missing` and answers only when no entry is held and the reply's sequence is the cursor.
9. Telepresence: online roster, signals and broadcasts over the WebSocket.
10. Sync status (`emitSyncStateChange`): `Synced` after a commit, a pull and a WebSocket open; `LinkLanguageInstalledButNotSynced` after a failed `perspectiveSyncSync` and on a WebSocket close. `perspectiveSyncSync` (`performSync`) never throws, and runs the key grants (`performKeyGrants`) whether its pull succeeded or not.

Every commit on the wire is one sealed batch, with ciphertext and nonce in base64; an inbound entry that is not a batch is skipped.

</details>

<details><summary>Where in the code</summary>

- [bootstrap-languages/server-link-language/AGENTS.md](../../../bootstrap-languages/server-link-language/AGENTS.md), [README.md](../../../bootstrap-languages/server-link-language/README.md): design notes.
- [bootstrap-languages/server-link-language/index.ts](../../../bootstrap-languages/server-link-language/index.ts): `defineLanguage`, template variables, module state, `setupKeyRing`.
- [src/sync.ts](../../../bootstrap-languages/server-link-language/src/sync.ts): `commit`, `receive`, `receivePush`, `catchUp`, `renderRoom`, `tail`, `performSync`, `retryHeld`, `missing`.
- [src/encryption.ts](../../../bootstrap-languages/server-link-language/src/encryption.ts): `sealToDid`, `buildKeyRing`, `sealBatch`, `openBatch`.
- [src/room-keys.ts](../../../bootstrap-languages/server-link-language/src/room-keys.ts): `adminRotates`, `adminRotationStep`, `afterFailedKeyRead`, rotation and grants.
- [src/store.ts](../../../bootstrap-languages/server-link-language/src/store.ts): the cursor and the held entries (`held/<sequence>`).
- [rust-executor/src/agent/sealed_box.rs](../../../rust-executor/src/agent/sealed_box.rs): `open_sealed_for_context`, behind the language's `agentOpenSealed` host import ([bootstrap-languages/server-link-language/src/adapters-deno.ts](../../../bootstrap-languages/server-link-language/src/adapters-deno.ts), the op `agent_open_sealed` in [rust-executor/src/js_core/agent_extension.rs](../../../rust-executor/src/js_core/agent_extension.rs)).
- [src/api.ts](../../../bootstrap-languages/server-link-language/src/api.ts): `rotateKeys`.
- [tests/js/utils/linkServer.ts](../../../tests/js/utils/linkServer.ts): the link server the integration tests start, with auto-admit.
- [src/auth.ts](../../../bootstrap-languages/server-link-language/src/auth.ts), [src/ws-client.ts](../../../bootstrap-languages/server-link-language/src/ws-client.ts), [src/telepresence.ts](../../../bootstrap-languages/server-link-language/src/telepresence.ts), [src/adapters-deno.ts](../../../bootstrap-languages/server-link-language/src/adapters-deno.ts).

</details>