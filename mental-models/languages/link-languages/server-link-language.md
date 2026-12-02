# Server link language

The **server link language** (`@coasys/server-link-language`) syncs a neighbourhood's links through one [link server](link-server.md), with end-to-end (E2E) encryption under a **room key**. Each neighbourhood is a **link-server room**, named by the template variable `UID`. The server URL is the template variable `SERVER_URL`. The language uses HTTP for auth, commit and catch-up, and a WebSocket for live diffs and telepresence.

**Why:** A small server that a community runs itself gives fast, predictable sync and telepresence. The server refuses plaintext links in every room from creation, so the link-server operator cannot read any link. The other server-backed link language, `centralized-p-diff-sync`, talks to one fixed host and does not encrypt.

**Parent:** [Link languages](README.md)

<details><summary>How it works</summary>

1. `init()`: if `UID` is still the placeholder, the language stays inert (`SERVER_URL` defaults to `https://link.ad4m.dev`). Otherwise it authenticates: `POST /rooms/:id/auth` for a challenge, signs it with `agentSignStringHex`, sends the signature, and gets a JWT.
   A link server admits only DIDs on the link-server room's ACL, unless it runs with `--auto-admit`. The executor and the SDK have no call to add a DID to an ACL: the room's admin uses the link-server operator's page or the HTTP ACL route ([Link server](link-server.md)). The integration tests run the server with auto-admit.
2. E2E setup (`setupKeyRing`): the link-server room's admin creates the first AES-256-GCM room key and seals it to the DID of every ACL member (`sealToDid`, a sealed box). Members fetch their sealed boxes with `/keys` and open them with the host call `agentOpenSealed`; the opened versions form the key ring. A commit waits until the key ring is `ready`. The admin's language rotates keys by itself (`performRotation`) while it holds no room key it can open (`adminRotates`, `adminRotationStep`): at `init()` and before a commit (`rotateKeys` in `src/api.ts` is the HTTP call). Any member holding a key version seals it to ACL members lacking it (`performKeyGrants`): at `init()`, after each sync, and on a `peer-joined` or `key-needed` push. A member re-reads `/keys` on a commit while its key ring is `pending` or `error`, on a `keys-granted` push, and on every catch-up while it has held links. A failed read keeps a key ring already loaded (`afterFailedKeyRead`).
3. `perspectiveCommit`: seal the diff as one batch (`sealBatch`: brotli, then AES-256-GCM under the newest key version) and `POST /commit` it once with the link hashes it adds and removes in the clear (`commit` in `src/sync.ts`). A reply with no sequence (the server already had it all) leaves the cursor. A reply with a sequence releases the held ops of older batches on the commit's links, so a held op does not undo the commit. The local store changes only after the server accepts the diff. Nothing is emitted back. A failed commit throws, and the executor keeps the diff in its queue.
4. Catch-up (`catchUp`, run by `perspectiveSyncSync` and on every WebSocket open) reads `GET /sync?since=<cursor>` page by page. The WebSocket also pushes `diff` messages; a push moves the cursor only when it is the next diff, and a push at or below the cursor is ignored.
5. Startup (`bootstrap`): a member whose cursor is above 0 only catches up; once per start, a catch-up to the room's head whose store does not hash to the room's revision renders again (`healIfShort`). A fresh member (cursor 0) renders: it stores `render/progress` before it authenticates (`needRender`), reads the paged `/render` snapshot, applies and emits each page and stores progress after it, then catches up from the snapshot's `upto`. While a render is stored, pushes are ignored and catch-up does not tail: it resumes the render (`retryRenderIfDue`), 10 s after a failed page, the wait doubling per further failure up to 5 min.
6. Catch-up pages, pushes and render pages all go through `applyInboundCommit` or the render, then `openedOrHeld` and `applyAndEmit`, one at a time in arrival order (`inOrder`); `applyAndEmit` emits only what changes the language's store. Of an opened batch, only the links its hash lists name are applied. A batch no key opens yet is kept with its links as held links; `retryHeld` opens it after every key ring load and every catch-up. A batch that its named key does not open is skipped, and costs only that batch.
7. Telepresence: online roster, signals and broadcasts over the WebSocket.
8. Sync status (`emitSyncStateChange`): `Synced` after a commit, a catch-up with no render stored, and a WebSocket open; `LinkLanguageInstalledButNotSynced` while a render is stored, after a failed `perspectiveSyncSync`, and on a WebSocket close. `perspectiveSyncSync` (`performSync`) never throws, and runs the key grants (`performKeyGrants`) whether its catch-up succeeded or not.

The local store in the language is always plaintext. Every commit on the wire is one sealed batch, with ciphertext and nonce in base64; an inbound entry that is not a batch (a per-link diff of an older bundle's room) is skipped.

</details>

<details><summary>Where in the code</summary>

- [bootstrap-languages/server-link-language/AGENTS.md](../../../bootstrap-languages/server-link-language/AGENTS.md), [README.md](../../../bootstrap-languages/server-link-language/README.md): design notes.
- [bootstrap-languages/server-link-language/index.ts](../../../bootstrap-languages/server-link-language/index.ts): `defineLanguage`, template variables, module state, `setupKeyRing`.
- [src/sync.ts](../../../bootstrap-languages/server-link-language/src/sync.ts): commit, `catchUp`, `performSync`, `bootstrap`, `needRender`, `healIfShort`, `retryRenderIfDue`, `applyInboundCommit`, `openedOrHeld`, `applyAndEmit`, `retryHeld`.
- [src/encryption.ts](../../../bootstrap-languages/server-link-language/src/encryption.ts): `sealToDid`, `buildKeyRing`, `sealBatch`, `openBatch`.
- [src/room-keys.ts](../../../bootstrap-languages/server-link-language/src/room-keys.ts): `adminRotates`, `adminRotationStep`, `afterFailedKeyRead`, rotation and grants.
- [src/store.ts](../../../bootstrap-languages/server-link-language/src/store.ts): the local store, the sync cursor, held links (`held/<link_hash>`, `held-batch/<sequence>`), render progress (`render/progress`).
- [rust-executor/src/agent/sealed_box.rs](../../../rust-executor/src/agent/sealed_box.rs): `open_sealed_for_context`, behind the language's `agentOpenSealed` host import ([bootstrap-languages/server-link-language/src/adapters-deno.ts](../../../bootstrap-languages/server-link-language/src/adapters-deno.ts), the op `agent_open_sealed` in [rust-executor/src/js_core/agent_extension.rs](../../../rust-executor/src/js_core/agent_extension.rs)).
- [src/api.ts](../../../bootstrap-languages/server-link-language/src/api.ts): `rotateKeys`.
- [tests/js/utils/linkServer.ts](../../../tests/js/utils/linkServer.ts): the link server the integration tests start, with auto-admit.
- [src/auth.ts](../../../bootstrap-languages/server-link-language/src/auth.ts), [src/ws-client.ts](../../../bootstrap-languages/server-link-language/src/ws-client.ts), [src/telepresence.ts](../../../bootstrap-languages/server-link-language/src/telepresence.ts), [src/adapters-deno.ts](../../../bootstrap-languages/server-link-language/src/adapters-deno.ts).

</details>