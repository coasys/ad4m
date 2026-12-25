// The local link language test (S13b): two web executors (one Worker each)
// load the same server-link-language bundle beside their Wasm cores and sync
// links through a self-hosted link-server — no language install by address.
//
//   bash scripts/web-executor/build.sh         # once: web-executor/pkg/node
//   (cd core && pnpm run build)                # once: core/lib
//   pnpm --filter @coasys/link-server build     # once: dist/ (after pnpm install)
//   node tests/web-executor/language-sync.test.mjs
//
// Red-first evidence: on the base every case after `setup` fails at
// `host.call` ("the call op failed" / unknown op) — the Worker has no
// local-language surface — never at bundle load.
//
// The cases (order matters — they share the two running executors):
//   * A publishes the room (attach creator → load → init → key rotation);
//     its pre-attach link goes out under `share_links_mutex` — the publish
//     push that signs mid-commit (checkpoint 10).
//   * B joins (attach → load); A's key grant reaches it on a sync/postSync
//     pass and its held render opens.
//   * A→B, B→A, and a removal each propagate inside 5 s on the WS push.
//     A→B is the checkpoint-13 round trip itself: `perspective.addLink` →
//     Rust `commit()` → the host queue → the bundle's `perspectiveCommit`
//     (TS) → the server → B's emit → Rust ingest → `perspective.get`.
//   * A second room on a second language address syncs and leaks nothing
//     into the first room's perspectives.
//   * An instrumented language whose commit forces a real token renewal —
//     challenge, agentSignStringHex, verify — while the executor holds the
//     commit, then emits a routed, signed diff: signing inside a held commit
//     (item 10) and an emit from inside the JS commit, observed ingested
//     (item 11).
//   * The same instrumented language committed through the pending-diffs
//     background loop — under `share_links_mutex`, not the immediate
//     `commit_order` path — forced by a creator attach whose render-less
//     bundle queues its publish push (item 10's lock case).
//   * `localLanguage.unload` makes the address unloadable in that Worker:
//     a reload would reuse the first load's cached ESM module, so it is
//     refused, and teardown (where `linkLanguage.detach` is refused).

import { fileURLToPath } from 'node:url';
import path from 'node:path';

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(here, '../..');
const fail = (msg) => { throw new Error(msg); };
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

const waitFor = async (what, check, timeoutMs = 5000, pollMs = 100) => {
  const deadline = Date.now() + timeoutMs;
  let last;
  for (;;) {
    try {
      last = await check();
      if (last) return last;
    } catch (e) {
      last = e;
    }
    if (Date.now() > deadline) {
      const detail = last instanceof Error ? last.message : JSON.stringify(last);
      fail(`${what} did not happen in ${timeoutMs} ms (last: ${detail})`);
    }
    await sleep(pollMs);
  }
};

const withTimeout = (what, timeoutMs, promise) =>
  Promise.race([
    promise,
    new Promise((_, reject) =>
      setTimeout(() => reject(new Error(`${what} did not finish in ${timeoutMs} ms`)), timeoutMs)),
  ]);

const URL_ = 'http://web-executor.invalid';
const ROOM1 = { language: 'ad4m-web-sll-room-1', roomId: 'sync-test-room-1' };
const ROOM2 = { language: 'ad4m-web-sll-room-2', roomId: 'sync-test-room-2' };
const link = (n) => ({
  source: 'test://s13b/source',
  predicate: 'test://s13b/predicate',
  target: `test://s13b/target-${n}`,
});
const hasTarget = async (persp, target) =>
  (await persp.get({ source: 'test://s13b/source' })).some((l) => l.data.target === target);

// The sign-emit case's checks: the emitted link's target carries the agent's
// signature over the fresh challenge (agentSignStringHex ran inside the held
// commit), and the link's own proof verifies under the emitted author — the
// same recipe `hash_data_and_timestamp` verified on ingest.
const verifyEmittedLink = async (emitted, signerDid) => {
  const { didToPublicKey, hashMessageForVerify, verifyHex } =
    await import(path.join(root, 'link-server/dist/auth.js'));
  const challenge = emitted.data.source.split('/').pop();
  const signature = emitted.data.target.split('/').pop();
  if (!await verifyHex(didToPublicKey(signerDid), hashMessageForVerify(challenge), signature)) {
    fail('the mid-commit challenge signature does not verify');
  }
  const proofOk = await verifyHex(
    didToPublicKey(emitted.author),
    hashMessageForVerify(JSON.stringify(emitted.data) + emitted.timestamp),
    emitted.proof.signature,
  );
  if (!proofOk) fail('the emitted link proof does not verify');
};

let Ad4mClient, spawnLinkServer, buildServerLinkBundle, buildSignEmitBundle, startWebExecutor;
let linkServer, bundles, a, b, ad4mA, ad4mB, perspA, perspB, perspA2, perspB2, perspSign, didA;

async function setUp() {
  ({ Ad4mClient } = await import(path.join(root, 'core/lib/index.js')));
  ({ spawnLinkServer } = await import('./link-server-spawn.mjs'));
  ({ buildServerLinkBundle, buildSignEmitBundle } = await import('./server-link-bundle.mjs'));
  ({ startWebExecutor } = await import(path.join(root, 'web-executor/js/node.ts')));

  linkServer = await spawnLinkServer();
  bundles = {
    [ROOM1.language]: await buildServerLinkBundle({
      serverUrl: linkServer.url, roomId: ROOM1.roomId, hostKey: ROOM1.language,
    }),
    [ROOM2.language]: await buildServerLinkBundle({
      serverUrl: linkServer.url, roomId: ROOM2.roomId, hostKey: ROOM2.language,
    }),
  };

  a = await startWebExecutor({ logLevel: process.env.SYNC_TEST_LOG || 'error' });
  b = await startWebExecutor({ logLevel: process.env.SYNC_TEST_LOG || 'error' });
  ad4mA = new Ad4mClient(URL_, '', { webSocketImpl: a.WorkerSocket });
  ad4mB = new Ad4mClient(URL_, '', { webSocketImpl: b.WorkerSocket });
  didA = (await ad4mA.agent.generate('sync-a-pass')).did
    ?? (await ad4mA.agent.status()).did;
  const didB = (await ad4mB.agent.generate('sync-b-pass')).did
    ?? (await ad4mB.agent.status()).did;
  if (!didA?.startsWith('did:key:') || !didB?.startsWith('did:key:')) {
    fail(`agent dids: ${didA}, ${didB}`);
  }
}

const load = (host, room) =>
  host.call('localLanguage.load', { address: room.language, bundleUrl: bundles[room.language].bundleUrl });
const unload = (host, room) =>
  host.call('localLanguage.unload', { address: room.language });
const attach = (host, perspectiveUuid, room, creator) =>
  host.call('linkLanguage.attach', { perspectiveUuid, languageAddress: room.language, creator });
const detach = (host, perspectiveUuid) =>
  host.call('linkLanguage.detach', { perspectiveUuid });

const cases = [
  ['publish room 1 on A', async () => {
    perspA = await ad4mA.perspective.add('sync-a-room-1');
    // A link made before the neighbourhood exists: the publish push
    // (`share_links_after_publish`) sends it once the language attaches,
    // signing mid-commit under `share_links_mutex` — checkpoint 10. A failed
    // commit would still reach the room through the pending queue, which
    // holds the same mutex.
    await perspA.add(link('before-attach'));
    // Attach before load: `update_perspective_with` writes the routing cache
    // the bundle's emits deliver on, so a diff emitted during `init` reaches
    // the perspective.
    await attach(a, perspA.uuid, ROOM1, true);
    await load(a, ROOM1);
    // The attach loop wakes on the neighbourhood write, loads the registered
    // language, and `init` runs: auth (creates the room, A is its admin),
    // key rotation v1, bootstrap render, WS connect. The first sync marks
    // the perspective synced.
    const handle = await waitFor(
      'attach + first sync on A',
      async () => {
        const found = (await ad4mA.perspective.all()).find((p) => p.uuid === perspA.uuid);
        return found?.state === 'SYNCED' ? found : null;
      },
      30000,
    );
    return `state ${handle.state}, url ${handle.sharedUrl}`;
  }],
  ['join room 1 on B', async () => {
    perspB = await ad4mB.perspective.add('sync-b-room-1');
    await attach(b, perspB.uuid, ROOM1, false);
    await load(b, ROOM1);
    const handle = await waitFor(
      'attach + first sync on B',
      async () => {
        const found = (await ad4mB.perspective.all()).find((p) => p.uuid === perspB.uuid);
        return found?.state === 'SYNCED' ? found : null;
      },
      30000,
    );
    return `state ${handle.state}`;
  }],
  ['pre-attach link reaches B', async () => {
    // The publish push (or the pending queue) sends A's pre-attach commit;
    // B's language holds it until A's key grant opens the ring — the grant
    // lands on A's `performKeyGrants` after a sync or B's peer-joined.
    await waitFor('pre-attach link on B', () => hasTarget(perspB, 'test://s13b/target-before-attach'), 60000);
    return 'on B';
  }],
  ['A→B within 5 s', async () => {
    // The checkpoint-13 round trip: the addLink RPC → Rust commit() → the
    // language queue → the bundle's perspectiveCommit (TS) → link-server →
    // B's WS push → emit → Rust ingest → perspective.get on B.
    await perspA.add(link('a-to-b'));
    await waitFor('A→B link', () => hasTarget(perspB, 'test://s13b/target-a-to-b'), 5000);
    return 'on B';
  }],
  ['B→A within 5 s', async () => {
    await perspB.add(link('b-to-a'));
    await waitFor('B→A link', () => hasTarget(perspA, 'test://s13b/target-b-to-a'), 5000);
    return 'on A';
  }],
  ['removal reaches A within 5 s', async () => {
    const mine = (await perspB.get({ source: 'test://s13b/source' }))
      .find((l) => l.data.target === 'test://s13b/target-b-to-a');
    if (!mine) fail('B lost its own link');
    await perspB.removeLinks([mine]);
    await waitFor(
      'removal on A',
      async () => (!(await hasTarget(perspA, 'test://s13b/target-b-to-a'))) || null,
      5000,
    );
    return 'gone on A';
  }],
  ['second room on a second address', async () => {
    perspA2 = await ad4mA.perspective.add('sync-a-room-2');
    perspB2 = await ad4mB.perspective.add('sync-b-room-2');
    await attach(a, perspA2.uuid, ROOM2, true);
    await load(a, ROOM2);
    await attach(b, perspB2.uuid, ROOM2, false);
    await load(b, ROOM2);
    await waitFor('room 2 synced on B', async () => {
      const found = (await ad4mB.perspective.all()).find((p) => p.uuid === perspB2.uuid);
      return found?.state === 'SYNCED' ? found : null;
    }, 30000);
    await perspA2.add(link('room-2-only'));
    await waitFor('room 2 link on B', () => hasTarget(perspB2, 'test://s13b/target-room-2-only'), 30000);
    // Isolation: the room 2 link is routed by language address — room 1's
    // perspectives must not have it.
    if (await hasTarget(perspA, 'test://s13b/target-room-2-only')) fail('room 2 link leaked into A room 1');
    if (await hasTarget(perspB, 'test://s13b/target-room-2-only')) fail('room 2 link leaked into B room 1');
    return 'synced, no leak into room 1';
  }],
  ['signing inside a held commit, and the emit from inside it', async () => {
    // Items 10 and 11 on an instrumented language: its perspectiveCommit
    // re-auths against the link server — a real renewal, challenge + sign +
    // verify — while the executor's commit() holds its locks and the language
    // queue, then emits a routed diff carrying the challenge and both
    // signatures inside one agent-signed link.
    const signRoom = { language: 'ad4m-web-sign-emit', roomId: 'sign-emit-room' };
    const signBundle = await buildSignEmitBundle({
      serverUrl: linkServer.url, roomId: signRoom.roomId, hostKey: signRoom.language,
    });
    perspSign = await ad4mA.perspective.add('sync-a-sign-emit');
    await attach(a, perspSign.uuid, signRoom, false);
    await a.call('localLanguage.load', { address: signRoom.language, bundleUrl: signBundle.bundleUrl });
    // The instrumented language has no perspective-sync export, so the sync
    // loop marks the perspective synced once the slot is set — the language
    // is committed through from here on.
    await waitFor('sign-emit attach on A', async () => {
      const found = (await ad4mA.perspective.all()).find((p) => p.uuid === perspSign.uuid);
      return found?.state === 'SYNCED' ? found : null;
    }, 30000);
    // The commit itself is bounded: a signing deadlock inside it would hold
    // the RPC forever (the report's worry — it does not happen).
    await withTimeout('the held commit', 30000, perspSign.add(link('in-commit-signing')));
    // Item 11: the diff emitted inside the JS commit routed by language
    // address into this perspective and was ingested — observed here.
    const emitted = await waitFor('the in-commit emit', async () =>
      (await perspSign.get({ predicate: 'test://emit/in-commit' }))[0] ?? null, 30000);
    // Item 10: the emitted link's target carries the agent's signature over
    // the fresh challenge — produced by agentSignStringHex while the commit
    // held the language's queue. The link's own proof is a second signing.
    await verifyEmittedLink(emitted, didA);
    return 'renewal signed and emitted inside the held commit, both verified';
  }],
  ['signing inside the pending commit, under share_links_mutex', async () => {
    // Item 10's lock case: the same instrumented bundle, but the commit
    // reaches it through the pending-diffs background loop — which holds
    // `share_links_mutex` across `link_language.commit` — not the immediate
    // `commit_order` path the case above exercises. A creator attach on a
    // perspective that already holds a shared link forces it: the publish
    // push finds no `render` on this bundle, so it queues the unsent shared
    // links as one pending diff, and the pending loop's debounced
    // `commit_pending_diffs` sends it under `share_links_mutex`. The row is
    // written by the publish path itself from the store — no spawned
    // commit, nothing timed but the deadline.
    const room = { language: 'ad4m-web-sign-emit-pending', roomId: 'sign-emit-pending-room' };
    const bundle = await buildSignEmitBundle({
      serverUrl: linkServer.url, roomId: room.roomId, hostKey: room.language,
    });
    const persp = await ad4mA.perspective.add('sync-a-sign-emit-pending');
    await persp.add(link('pending-sign'));
    // Load before attach, unlike room 1: a creator attach before the load
    // makes the link-language loop's first check fail its (unavailable on
    // the web executor) install attempt, which marks the perspective
    // LinkLanguageFailedToInstall — the later attach then sees no
    // NeighbourhoodCreationInitiated and the publish push never runs. With
    // the address already registered, the first check attaches at once.
    await a.call('localLanguage.load', { address: room.language, bundleUrl: bundle.bundleUrl });
    await attach(a, persp.uuid, room, true);
    // The timeout bounds the background commit — not any RPC, all of which
    // already answered: the attach loop's attach → the publish push's
    // queue → the pending loop's debounce (1 s idle) → the sign-emit
    // perspectiveCommit (renewal + sign + emit under share_links_mutex) →
    // the routed emit's ingest.
    const emitted = await withTimeout('the pending sign-emit commit', 45000,
      waitFor('the pending in-commit emit', async () =>
        (await persp.get({ predicate: 'test://emit/in-commit' }))[0] ?? null, 30000));
    await verifyEmittedLink(emitted, didA);
    await a.call('localLanguage.unload', { address: room.language });
    return 'signed inside the pending commit under share_links_mutex, both verified';
  }],
  ['unload room 2 on B: a reload in the same Worker is refused', async () => {
    await unload(b, ROOM2);
    // The ESM cache is per specifier and the bundle's host key is baked:
    // `import()` of the same bundle would return the FIRST load's module,
    // whose in-flight calls would resolve B's freshly registered host — an
    // old HTTP response writing the new KV. The loader refuses instead;
    // a reload means a new Worker.
    const reloaded = await load(b, ROOM2).then(() => 'loaded', (e) => `error: ${e.message}`);
    if (!/reload the Worker/i.test(reloaded)) {
      throw new Error(`an in-Worker reload was not refused: ${reloaded}`);
    }
    return 'refused';
  }],
  ['teardown', async () => {
    // B's room 2 language already unloaded (and can never load again there).
    const drop = (host, room) =>
      unload(host, room).catch((e) => {
        if (!/no local language loaded/.test(e.message)) throw e;
      });
    for (const room of [ROOM1, ROOM2]) {
      await unload(a, room);
      await drop(b, room);
    }
    await unload(a, { language: 'ad4m-web-sign-emit' });
    await drop(a, { language: 'ad4m-web-sign-emit-pending' });
    // Detach is refused in the web executor: a link language ends only when
    // its perspective is torn down.
    const refused = await detach(a, perspA.uuid).then(() => null, (e) => e.message);
    if (!/tear the perspective down/.test(refused ?? '')) {
      fail(`detach was not refused: ${refused ?? 'it detached'}`);
    }
    return 'unloaded; detach refused';
  }],
];

let passed = 0;
let setUpError = null;
try { await setUp(); } catch (e) { setUpError = e; }
for (const [name, run] of cases) {
  if (setUpError) {
    console.log(`${name}: FAIL set-up: ${setUpError.message.split('\n')[0]}`);
    continue;
  }
  try {
    console.log(`${name}: ${await run()} ok`);
    passed++;
  } catch (e) {
    console.log(`${name}: FAIL ${e.message}`);
  }
}
console.log(`${passed} passed${passed === cases.length ? '' : `, ${cases.length - passed} failed`}`);
await a?.terminate();
await b?.terminate();
await linkServer?.close();
process.exit(passed === cases.length ? 0 : 1);
