// The reload regression test: a neighbourhood perspective persisted on one
// boot must re-attach its link language on the next — no page-side
// `linkLanguage.attach` or `localLanguage.load` runs again, the restore is
// `open_at_start` → `ensure_link_language` → install-by-address → attach.
//
// Live bug this proves: after a page reload an existing neighbourhood
// perspective (server link language, joined before) shows state `Synced` and
// all its links, but every link-language call answers RPC 500
// "Perspective … has no link language installed. State is: Synced" —
// telepresence, others() and commits all dead.
//
// The setup is language-install.test.mjs's: two web executors (one Worker
// each) boot with an explicit seed whose `languageLanguageBundle` is the
// local language-language pointed at a shared on-disk store. B gets a real
// `files:` store so its database, agent file and the cached language bundle
// survive the restart (the page reload the bug lives on).
//
//   bash scripts/web-executor/build.sh         # once: web-executor/pkg/node
//   (cd core && pnpm run build)                # once: core/lib
//   (cd link-server && npm run build)          # once: dist/
//   node tests/web-executor/attach-reload.test.mjs
//
// The cases (order matters — they share the store and the link server):
//   * A publishes a neighbourhood on the server link language.
//   * B joins it (`files:` store), reaches SYNCED and answers others().
//   * B restarts on the same store: the agent comes back locked, the
//     perspective comes back Synced — and the link language must re-attach
//     from the cached bundle (install-by-address), with no page attach.
//   * others()/onlineAgents()/setOnlineStatus answer — no RPC 500.

import { createHash } from 'node:crypto';
import { mkdtempSync, readFileSync, writeFileSync, rmSync } from 'node:fs';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { tmpdir } from 'node:os';
import { createRequire } from 'node:module';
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

const URL_ = 'http://web-executor.invalid';
const BASE58_ALPHABET = '123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz';

const base58Encode = (bytes) => {
  const digits = [0];
  for (const byte of bytes) {
    let carry = byte;
    for (let j = 0; j < digits.length; j++) {
      carry += digits[j] << 8;
      digits[j] = carry % 58;
      carry = (carry / 58) | 0;
    }
    while (carry > 0) {
      digits.push(carry % 58);
      carry = (carry / 58) | 0;
    }
  }
  let result = '';
  for (const byte of bytes) {
    if (byte !== 0) break;
    result += BASE58_ALPHABET[0];
  }
  for (let i = digits.length - 1; i >= 0; i--) result += BASE58_ALPHABET[digits[i]];
  return result;
};

// The legacy-format content address (`languageHash` in language-install.test.mjs):
// a joined neighbourhood's `linkLanguage` names the bundle's hash in this form.
const languageHash = (content) => {
  const sha256 = createHash('sha256').update(content, 'utf8').digest();
  const multihash = Buffer.concat([Buffer.from([0x12, 0x20]), sha256]);
  const cidBytes = Buffer.concat([Buffer.from([0x01, 0x00]), multihash]);
  return 'Qm' + 'z' + base58Encode(cidBytes);
};

const canonicalJson = (value) => JSON.stringify(sortKeys(value));
const sortKeys = (value) => {
  if (Array.isArray(value)) return value.map(sortKeys);
  if (value !== null && typeof value === 'object') {
    return Object.fromEntries(
      Object.keys(value).sort().map((key) => [key, sortKeys(value[key])]),
    );
  }
  return value;
};

const makeSigner = async () => {
  const require = createRequire(path.join(root, 'link-server/package.json'));
  const ed = require('@noble/ed25519');
  const { publicKeyToDid, signHex } = await import(
    pathToFileURL(path.join(root, 'link-server/dist/auth.js')).href
  );
  const privateKey = ed.utils.randomPrivateKey();
  const publicKey = await ed.getPublicKeyAsync(privateKey);
  const did = publicKeyToDid(publicKey);
  return {
    did,
    sign: async (data) => {
      const timestamp = new Date().toISOString();
      const message = createHash('sha256').update(canonicalJson(data)).update(timestamp).digest();
      return {
        author: did,
        timestamp,
        data,
        proof: { key: `${did}#signing`, signature: await signHex(privateKey, message) },
      };
    },
  };
};

const languageMetaData = (address, author, name) => ({
  address,
  author,
  description: `test language ${name}`,
  name,
  possibleTemplateParams: ['name', 'uid'],
  templated: false,
});

let Ad4mClient, Perspective, spawnLinkServer, buildServerLinkBundle, startWebExecutor;
let store, linkServer, publisher;
let a, b, ad4mA, ad4mB, perspA, perspB, nhUrl, linkAddress;
let dirB, seed;
const rmDirs = [];

const room = { languageRoom: 'attach-reload-room' };

async function setUp() {
  ({ Ad4mClient, Perspective } = await import(path.join(root, 'core/lib/index.js')));
  ({ spawnLinkServer } = await import('./link-server-spawn.mjs'));
  ({ buildServerLinkBundle } = await import('./server-link-bundle.mjs'));
  ({ startWebExecutor } = await import(path.join(root, 'web-executor/js/node.ts')));

  linkServer = await spawnLinkServer();
  publisher = await makeSigner();

  const localDir = path.join(root, 'bootstrap-languages/local');
  const sources = {
    languageLanguage: readFileSync(path.join(localDir, 'language-language.js'), 'utf8'),
    agentLanguage: readFileSync(path.join(localDir, 'agent-language.js'), 'utf8'),
    neighbourhoodLanguage: readFileSync(path.join(localDir, 'neighbourhood-language.js'), 'utf8'),
    perspectiveLanguage: readFileSync(path.join(localDir, 'perspective-language.js'), 'utf8'),
  };
  const addresses = Object.fromEntries(
    Object.entries(sources).map(([role, source]) => [role, languageHash(source)]),
  );

  const { source: linkSource } = await buildServerLinkBundle({
    serverUrl: linkServer.url,
    roomId: room.languageRoom,
    keepHostExternal: true,
  });
  linkAddress = languageHash(linkSource);

  const dir = mkdtempSync(path.join(tmpdir(), 'ad4m-attach-store-'));
  rmDirs.push(dir);
  store = {
    dir,
    putBundle: (address, source) => writeFileSync(path.join(dir, `bundle-${address}.js`), source),
    putMeta: (address, expression) =>
      writeFileSync(path.join(dir, `meta-${address}.json`), JSON.stringify(expression)),
  };
  for (const role of ['agentLanguage', 'neighbourhoodLanguage', 'perspectiveLanguage']) {
    store.putBundle(addresses[role], sources[role]);
    store.putMeta(addresses[role], await publisher.sign(
      languageMetaData(addresses[role], publisher.did, `local-${role}`),
    ));
  }
  store.putBundle(linkAddress, linkSource);
  store.putMeta(linkAddress, await publisher.sign(
    languageMetaData(linkAddress, publisher.did, 'server-link-attach-reload'),
  ));

  const neighbourhoodStoreDir = mkdtempSync(path.join(tmpdir(), 'ad4m-attach-nh-'));
  rmDirs.push(neighbourhoodStoreDir);

  seed = {
    languageLanguageBundle: sources.languageLanguage,
    agentLanguage: addresses.agentLanguage,
    neighbourhoodLanguage: addresses.neighbourhoodLanguage,
    perspectiveLanguage: addresses.perspectiveLanguage,
    directMessageLanguage: '',
    trustedAgents: [publisher.did],
    knownLinkLanguages: [],
    languageSettings: {
      [addresses.languageLanguage]: { storagePath: store.dir },
      [addresses.neighbourhoodLanguage]: { storagePath: neighbourhoodStoreDir },
    },
  };

  dirB = mkdtempSync(path.join(tmpdir(), 'ad4m-attach-b-'));
  rmDirs.push(dirB);

  a = await startWebExecutor({ config: { seed }, logLevel: process.env.ATTACH_TEST_LOG || 'error' });
  b = await startWebExecutor({
    config: { seed },
    files: dirB,
    logLevel: process.env.ATTACH_TEST_LOG || 'error',
  });
  ad4mA = new Ad4mClient(URL_, '', { webSocketImpl: a.WorkerSocket });
  ad4mB = new Ad4mClient(URL_, '', { webSocketImpl: b.WorkerSocket });
  const didA = (await ad4mA.agent.generate('attach-a-pass')).did
    ?? (await ad4mA.agent.status()).did;
  const didB = (await ad4mB.agent.generate('attach-b-pass')).did
    ?? (await ad4mB.agent.status()).did;
  if (!didA?.startsWith('did:key:') || !didB?.startsWith('did:key:')) {
    fail(`agent dids: ${didA}, ${didB}`);
  }
}

const handleOf = async (ad4m, uuid) =>
  (await ad4m.perspective.all()).find((p) => p.uuid === uuid);
const waitSynced = (ad4m, uuid, what, timeoutMs = 30000) =>
  waitFor(what, async () => ((await handleOf(ad4m, uuid))?.state === 'SYNCED')
    ? await handleOf(ad4m, uuid) : null, timeoutMs);

const cases = [
  ['A publishes the neighbourhood and syncs', async () => {
    perspA = await ad4mA.perspective.add('attach-a-room');
    await perspA.add({ source: 'test://ar/s', predicate: 'test://ar/p', target: 'test://ar/before' });
    nhUrl = await ad4mA.neighbourhood.publishFromPerspective(
      perspA.uuid, linkAddress, new Perspective(),
    );
    if (!nhUrl?.startsWith('neighbourhood://')) fail(`publish answered ${nhUrl}`);
    const handle = await waitSynced(ad4mA, perspA.uuid, 'publish sync on A');
    return `state ${handle.state}, url ${handle.sharedUrl}`;
  }],
  ['B joins, syncs, and answers others() (baseline)', async () => {
    perspB = await ad4mB.neighbourhood.joinFromUrl(nhUrl);
    const handle = await waitSynced(ad4mB, perspB.uuid, 'join sync on B');
    if (handle.neighbourhood?.data?.linkLanguage !== linkAddress) {
      fail(`joined handle's linkLanguage: ${JSON.stringify(handle.neighbourhood)}`);
    }
    const others = await ad4mB.neighbourhood.otherAgents(perspB.uuid);
    if (!Array.isArray(others)) fail(`others(): ${JSON.stringify(others)}`);
    await b.terminate();
    return `synced, others() = ${others.length} agent(s)`;
  }],
  ['restart B: agent back locked, perspective Synced with its neighbourhood', async () => {
    b = await startWebExecutor({
      config: { seed },
      files: dirB,
      logLevel: process.env.ATTACH_TEST_LOG || 'error',
    });
    ad4mB = new Ad4mClient(URL_, '', { webSocketImpl: b.WorkerSocket });
    const status = await ad4mB.agent.status();
    if (!status.isInitialized || status.isUnlocked) {
      fail(`agent after restart: ${JSON.stringify(status)}`);
    }
    const handle = await handleOf(ad4mB, perspB.uuid);
    if (!handle) fail('the joined perspective did not come back');
    if (handle.state !== 'SYNCED') fail(`state after restart: ${handle.state}`);
    // The bug's signature: the stored neighbourhood reaches the handle — a
    // restore that dropped it would leave link_language unset forever while
    // state stays Synced.
    if (handle.neighbourhood?.data?.linkLanguage !== linkAddress) {
      fail(`restored neighbourhood: ${JSON.stringify(handle.neighbourhood)}`);
    }
    // The agent reloads locked; a page unlocks it before the calls below. The
    // unlock also settles the language's `init`, which retries "main key not
    // found" until the agent unlocks — against the link server's rate limit.
    const unlock = await ad4mB.agent.unlock('attach-b-pass', false);
    if (!unlock.isUnlocked) fail('agent did not unlock');
    return `state ${handle.state}, linkLanguage ${linkAddress.slice(0, 18)}…`;
  }],
  ['after restart: link-language calls answer (no RPC 500)', async () => {
    // The first link-language call also bounds the re-attach: the bundle is
    // cached, so `ensure_link_language` loads it without the store.
    const call = async (fn) =>
      ad4mB.neighbourhood[fn](perspB.uuid)
        .then((v) => ({ ok: v }))
        .catch((e) => ({ err: e.message }));
    const others = await waitFor(
      'others() after restart',
      async () => {
        const r = await call('otherAgents');
        // Still attaching, or a transient (the link server rate-limits): keep
        // polling until the deadline.
        return r.err ? null : r.ok;
      },
      30000,
    );
    if (!Array.isArray(others)) fail(`others(): ${JSON.stringify(others)}`);
    const online = await waitFor('onlineAgents() after restart', async () => {
      const r = await call('onlineAgents');
      return r.err ? null : r.ok;
    }, 30000);
    if (!Array.isArray(online)) fail(`onlineAgents(): ${JSON.stringify(online)}`);
    return `others() = ${others.length}, onlineAgents() = ${online.length}`;
  }],
  ['after restart: setOnlineStatus signs and publishes presence', async () => {
    // A write through the re-attached link language (the agent unlocked above).
    const okCall = await ad4mB.neighbourhood
      .setOnlineStatus(perspB.uuid, new Perspective())
      .then((v) => ({ ok: v }))
      .catch((e) => ({ err: e.message }));
    if (okCall.err) fail(`setOnlineStatus failed: ${okCall.err}`);
    return 'setOnlineStatus ok';
  }],
  ['corrupt the stored neighbourhood column, then restart', async () => {
    // The live bug's shape: a Synced neighbourhood perspective whose
    // `neighbourhood` column does not come back (NULL or unparseable — the DB
    // read drops it silently). `shared_url` survives, links survive — and
    // every link-language call must still answer, not park on 500.
    await b.terminate();
    const { DatabaseSync } = await import('node:sqlite');
    const dbFile = path.join(dirB, encodeURIComponent('/ad4m-web/ad4m_db.sqlite'));
    const db = new DatabaseSync(dbFile);
    // A plausible old-build row: valid JSON, a required field (`proof`) absent.
    const corrupt = JSON.stringify({
      author: 'did:key:z6Mkoldbuild',
      data: { linkLanguage: linkAddress, meta: { links: [] } },
      timestamp: '2026-01-01T00:00:00Z',
    });
    const changed = db
      .prepare('UPDATE perspective_handle SET neighbourhood = ? WHERE uuid = ?')
      .run(corrupt, perspB.uuid);
    db.close();
    if (changed.changes !== 1) fail(`corrupting neighbourhood row: ${changed.changes} changes`);
    b = await startWebExecutor({
      config: { seed },
      files: dirB,
      logLevel: process.env.ATTACH_TEST_LOG || 'error',
    });
    ad4mB = new Ad4mClient(URL_, '', { webSocketImpl: b.WorkerSocket });
    const unlock = await ad4mB.agent.unlock('attach-b-pass', false);
    if (!unlock.isUnlocked) fail('agent did not unlock');
    const handle0 = await handleOf(ad4mB, perspB.uuid);
    if (!handle0) fail('the joined perspective did not come back');
    // A correct attach passes through installed-but-not-synced (and may retry
    // initialization), so wait, bounded, for the eventual SYNCED state.
    const handle = await waitSynced(ad4mB, perspB.uuid, 'sync after corrupt restore', 60000);
    if (handle.sharedUrl !== nhUrl) fail(`sharedUrl after corrupt restore: ${handle.sharedUrl}`);
    return `state ${handle.state}, neighbourhood column dropped on read`;
  }],
  ['corrupt neighbourhood: handle heals from shared_url and calls answer', async () => {
    // `ensure_link_language` must refetch the neighbourhood expression named by
    // `shared_url` (the join's neighbourhood://<expr>), write it back, attach
    // the link language — instead of parking on a wake that never comes.
    const healed = await waitFor(
      'neighbourhood recovery',
      async () => {
        const h = await handleOf(ad4mB, perspB.uuid);
        return h?.neighbourhood?.data?.linkLanguage === linkAddress ? h : null;
      },
      30000,
    );
    const others = await waitFor(
      'others() after neighbourhood recovery',
      async () => {
        const r = await ad4mB.neighbourhood
          .otherAgents(perspB.uuid)
          .then((v) => ({ ok: v }))
          .catch((e) => ({ err: e.message }));
        // Still attaching, or a transient (the link server rate-limits the
        // locked agent's presence retries): keep polling until the deadline.
        return r.err ? null : r.ok;
      },
      30000,
    );
    if (!Array.isArray(others)) fail(`others(): ${JSON.stringify(others)}`);
    return `neighbourhood refetched (linkLanguage ${linkAddress.slice(0, 18)}…), others() = ${others.length}`;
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
for (const dir of rmDirs) rmSync(dir, { recursive: true, force: true });
process.exit(passed === cases.length ? 0 : 1);
