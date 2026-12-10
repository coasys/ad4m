// The joined space's sharedUrl (the Call button's `datasetUri() !== null`):
// a neighbourhood's handle must carry its sharedUrl — on the join RPC's own
// answer, in `perspective.all` after the join, and again after the Worker
// restarts and the boot restore rebuilds the perspective from its stored
// row. Two web executors share the language and neighbourhood stores like
// language-install.test.mjs; `b` runs on an on-disk `files` store so the
// restart case reloads real state.
//
//   bash scripts/web-executor/build.sh         # once: web-executor/pkg/node
//   (cd core && pnpm run build)                # once: core/lib
//   (cd ad4m-ldk/js && pnpm run build)         # once: lib/
//   (cd link-server && npm install && npm run build)  # once: dist/
//   node tests/web-executor/shared-url.test.mjs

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

const waitFor = async (what, check, timeoutMs = 30000, pollMs = 100) => {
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
const PASSPHRASE = 'shared-url-pass';

// ── The content address ── (as language-install.test.mjs)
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

const languageHash = (content) => {
  const sha256 = createHash('sha256').update(content, 'utf8').digest();
  const multihash = Buffer.concat([Buffer.from([0x12, 0x20]), sha256]);
  const cidBytes = Buffer.concat([Buffer.from([0x01, 0x00]), multihash]);
  return 'Qm' + 'z' + base58Encode(cidBytes);
};

// ── The meta signature ── (as language-install.test.mjs)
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

const makeStore = () => {
  const dir = mkdtempSync(path.join(tmpdir(), 'ad4m-url-store-'));
  return {
    dir,
    putBundle: (address, source) =>
      writeFileSync(path.join(dir, `bundle-${address}.js`), source),
    putMeta: (address, expression) =>
      writeFileSync(path.join(dir, `meta-${address}.json`), JSON.stringify(expression)),
  };
};

let Ad4mClient, Perspective, spawnLinkServer, buildServerLinkBundle, startWebExecutor;
let linkServer, publisher, store, neighbourhoodStoreDir;
let a, b, ad4mA, ad4mB, perspA, url, filesB, seed, linkAddress;
const rmDirs = [];

const room = { languageRoom: 'shared-url-room' };

const startB = async () => {
  b = await startWebExecutor({
    files: filesB,
    config: { seed },
    quiet: true,
    logLevel: process.env.URL_TEST_LOG || 'error',
  });
  ad4mB = new Ad4mClient(URL_, '', { webSocketImpl: b.WorkerSocket });
};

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

  store = makeStore();
  rmDirs.push(store.dir);
  for (const role of ['agentLanguage', 'neighbourhoodLanguage', 'perspectiveLanguage']) {
    store.putBundle(addresses[role], sources[role]);
    store.putMeta(addresses[role], await publisher.sign(
      languageMetaData(addresses[role], publisher.did, `local-${role}`),
    ));
  }
  store.putBundle(linkAddress, linkSource);
  store.putMeta(linkAddress, await publisher.sign(
    languageMetaData(linkAddress, publisher.did, 'server-link-url-test'),
  ));

  neighbourhoodStoreDir = mkdtempSync(path.join(tmpdir(), 'ad4m-url-nh-'));
  rmDirs.push(neighbourhoodStoreDir);
  filesB = mkdtempSync(path.join(tmpdir(), 'ad4m-url-b-files-'));
  rmDirs.push(filesB);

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

  a = await startWebExecutor({
    config: { seed },
    quiet: true,
    logLevel: process.env.URL_TEST_LOG || 'error',
  });
  ad4mA = new Ad4mClient(URL_, '', { webSocketImpl: a.WorkerSocket });
  await startB();
  const didA = (await ad4mA.agent.generate(PASSPHRASE + '-a')).did
    ?? (await ad4mA.agent.status()).did;
  const didB = (await ad4mB.agent.generate(PASSPHRASE)).did
    ?? (await ad4mB.agent.status()).did;
  if (!didA?.startsWith('did:key:') || !didB?.startsWith('did:key:')) {
    fail(`agent dids: ${didA}, ${didB}`);
  }
}

const handleOf = async (ad4m, uuid) =>
  (await ad4m.perspective.all()).find((p) => p.uuid === uuid);
const handleWithUrl = (ad4m, uuid, expected) =>
  waitFor(`handle ${uuid.slice(0, 8)}… to carry its sharedUrl`, async () => {
    const handle = await handleOf(ad4m, uuid);
    return handle?.sharedUrl === expected ? handle : null;
  });

const cases = [
  ['publish on A: the handle carries the sharedUrl', async () => {
    perspA = await ad4mA.perspective.add('url-room');
    url = await ad4mA.neighbourhood.publishFromPerspective(
      perspA.uuid, linkAddress, new Perspective(),
    );
    if (!url?.startsWith('neighbourhood://')) fail(`publish answered ${url}`);
    await handleWithUrl(ad4mA, perspA.uuid, url);
    return url;
  }],
  ['join on B: the answer and the listed handle carry the sharedUrl', async () => {
    const joined = await ad4mB.neighbourhood.joinFromUrl(url);
    if (joined.sharedUrl !== url) {
      fail(`join answered sharedUrl ${joined.sharedUrl}`);
    }
    const handle = await handleWithUrl(ad4mB, joined.uuid, url);
    perspB_uuid = joined.uuid;
    return `uuid ${joined.uuid.slice(0, 8)}…, state ${handle.state}`;
  }],
  ['a Worker restart keeps the joined handle\'s sharedUrl', async () => {
    await b.call('files.flush');
    const uuid = perspB_uuid;
    await b.terminate();
    b = null;
    await startB();
    const status = await ad4mB.agent.status();
    if (!status.isInitialized) fail(`B's agent not restored: ${JSON.stringify(status)}`);
    if (!status.isUnlocked) {
      const unlocked = await ad4mB.agent.unlock(PASSPHRASE, false);
      if (!unlocked.isUnlocked) fail(`unlock: ${JSON.stringify(unlocked)}`);
    }
    const handle = await handleWithUrl(ad4mB, uuid, url);
    return `state ${handle.state}, sharedUrl ${handle.sharedUrl}`;
  }],
  ['teardown', async () => {
    await a?.terminate();
    await b?.terminate();
    await linkServer?.close();
    for (const dir of rmDirs) rmSync(dir, { recursive: true, force: true });
    return 'gone';
  }],
];

let perspB_uuid;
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
