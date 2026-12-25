// language.applyTemplate on the web executor (W4): a browser tab templates
// a source-only link language and publishes it to the language store, the
// way native's `language.applyTemplate` does minus the Holochain DNA step.
// Two web executors (one Worker each) share a stub language-language store
// on disk (`meta-<address>.json` + `bundle-<address>.js`, the layout
// bootstrap-languages/local uses) and the repo's link-server.
//
//   bash scripts/web-executor/build.sh         # once: web-executor/pkg/node
//   (cd core && pnpm run build)                # once: core/lib
//   (cd link-server && npm run build)          # once: dist/
//   node tests/web-executor/language-apply-template.test.mjs
//
// Red-first evidence: on the base every case after the template read fails
// — `language.applyTemplate` answers method-not-found on wasm32.
//
// The cases:
//   * A templates the server-link template with a UID: the answer is the
//     hash of the templated source, and the store holds a meta signed by A
//     (template source + applied params) and the bundle.
//   * The same template data again answers the same address (the content
//     address) and does not fail on the already-loaded bundle.
//   * B installs the published language by address through `language.get`:
//     A is not a trusted agent, so this is the templated path — B re-templates
//     the trusted source and must reach the same hash.
//   * Roles swapped against Part 1: A (the tab that templated) publishes the
//     neighbourhood on its own link language, B joins, links flow both ways.
//   * Refusals: a template with a Holochain DNA (`var happ = `), a template
//     variable left unfilled, an unknown template address, bad template JSON.
//   * One fetch: the store serves a source-only bundle on the first read and
//     a DNA bundle on the second (a FIFO in place of the bundle file). The
//     DNA check and the templating must use the same bytes: the template is
//     read once, and the published bundle carries no `var happ = `.

import { createHash } from 'node:crypto';
import { execFileSync } from 'node:child_process';
import { open as openFile } from 'node:fs/promises';
import { mkdtempSync, readFileSync, writeFileSync, rmSync, existsSync, readdirSync } from 'node:fs';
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

// ── The content address ──
//
// `content_hash` (rust-executor/src/content_hash.rs): CIDv1 (raw codec 0x55)
// of a sha2-256 multihash over the bundle's bytes, base32-lower multibase —
// the `bafkrei` form every new address takes. The frozen legacy form is a
// CIDv1 (codec 0x00) of the same multihash, base58btc under a "Qm" prefix
// (`Qmz…`): the language language's channel address is pinned to it
// (`language_language_address`), so `languageSettings` names it under the
// legacy hash whatever `content_hash` produces. A language's address is the
// hash of its source: fetched bytes verify themselves.

const BASE32_ALPHABET = 'abcdefghijklmnopqrstuvwxyz234567';

const base32Encode = (bytes) => {
  let out = '', bits = 0, value = 0;
  for (const byte of bytes) {
    value = (value << 8) | byte;
    bits += 8;
    while (bits >= 5) {
      out += BASE32_ALPHABET[(value >>> (bits - 5)) & 31];
      bits -= 5;
    }
  }
  if (bits > 0) out += BASE32_ALPHABET[(value << (5 - bits)) & 31];
  return out;
};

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
  const cidBytes = Buffer.concat([Buffer.from([0x01, 0x55]), multihash]);
  return 'b' + base32Encode(cidBytes);
};

const legacyLanguageHash = (content) => {
  const sha256 = createHash('sha256').update(content, 'utf8').digest();
  const multihash = Buffer.concat([Buffer.from([0x12, 0x20]), sha256]);
  const cidBytes = Buffer.concat([Buffer.from([0x01, 0x00]), multihash]);
  return 'Qm' + 'z' + base58Encode(cidBytes);
};

// ── The meta signature ──
//
// `agent::create_signed_expression`: the signature is ed25519 over
// SHA-256(serialized data + timestamp), and the proof verifies against the
// author's did:key. `serialized data` is serde_json's: keys in file order.
// Every meta this test writes has its `data` built in sorted-key order,
// so the stored JSON, the signature input and the executor's
// re-serialization are all the same bytes.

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

// A did:key signer, built on the link-server's own @noble/ed25519 and the
// did:key codec of its dist/auth.js (`did:key:z` + base58btc(0xed01 ‖
// pubkey) — the same key format agent::PatchedKeyPair verifies).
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

// The `data` of a language meta expression, in the sorted key order the
// signature and the executor's re-serialization share.
const languageMetaData = (address, author, name) => ({
  address,
  author,
  description: `test language ${name}`,
  name,
  possibleTemplateParams: ['name', 'uid'],
  templated: false,
});

// ── The shared language store ──
//
// A directory of `bundle-<address>.js` and `meta-<address>.json` files —
// what the local language-language reads when its settings carry
// `storagePath`. `seedLanguage` adds one address; the meta signs it.
const makeStore = () => {
  const dir = mkdtempSync(path.join(tmpdir(), 'ad4m-lang-store-'));
  return {
    dir,
    putBundle: (address, source) =>
      writeFileSync(path.join(dir, `bundle-${address}.js`), source),
    putMeta: (address, expression) =>
      writeFileSync(path.join(dir, `meta-${address}.json`), JSON.stringify(expression)),
  };
};


const UID_PLACEHOLDER = '__W4_UID_PLACEHOLDER__';
const MARKER = '//!@ad4m-template-variable';

// esbuild moves `//!` comments to the end of a bundle, so the built
// server-link source carries no markers. Put the UID marker back by hand:
// the template the store serves has `UID` unfilled, as a published
// template does.
const asTemplate = (built) => {
  const line = built.split('\n').findIndex((l) => l.includes(UID_PLACEHOLDER));
  if (line < 0) fail('UID placeholder not in the built server-link source');
  const lines = built.split('\n');
  const decl = /(var|const|let)\s+([a-zA-Z0-9_-]+)\s*=/.exec(lines[line]);
  if (!decl) fail(`UID line is not a declaration: ${lines[line]}`);
  lines.splice(line, 1, MARKER, `${decl[1]} ${decl[2]} = "<to-be-filled>";`);
  return lines.join('\n');
};

const DNA_TEMPLATE_SOURCE = [
  MARKER,
  'var UID = "<to-be-filled>"',
  'var happ = "aGFwcCBieXRlcw=="',
  'export const name = "dna-template"',
  'export async function init() {}',
  'export async function teardown() {}',
].join('\n');

const TWO_VAR_TEMPLATE_SOURCE = [
  MARKER,
  'var UID = "<to-be-filled>"',
  MARKER,
  'var ROOM_SECRET = "<to-be-filled>"',
  'export const name = "two-var-template"',
  'export async function init() {}',
  'export async function teardown() {}',
].join('\n');

const SWAP_TEMPLATE_SOURCE = [
  MARKER,
  'var UID = "<to-be-filled>"',
  'export const name = "swap-template"',
  'export async function init() {}',
  'export async function teardown() {}',
].join('\n');

// The bundle file of `address` becomes a FIFO that answers `answers` in
// order, one per read. `reads()` counts the reads that finished; `drain()`
// takes the answers no one read, so no open stays blocked at exit.
const serveInTurn = (address, answers) => {
  const file = path.join(store.dir, `bundle-${address}.js`);
  rmSync(file, { force: true });
  execFileSync('mkfifo', [file]);
  let served = 0;
  const writer = (async () => {
    for (const answer of answers) {
      const handle = await openFile(file, 'w');
      await handle.writeFile(answer);
      await handle.close();
      served++;
    }
  })().catch(() => {});
  return {
    reads: () => served,
    drain: async () => {
      while (served < answers.length) {
        const handle = await openFile(file, 'r');
        await handle.readFile();
        await handle.close();
        await sleep(20);
      }
      await writer;
    },
  };
};

let Ad4mClient, Perspective, spawnLinkServer, buildServerLinkBundle, startWebExecutor;
let store, neighbourhoodStoreDir, linkServer, publisher;
let a, b, ad4mA, ad4mB, didA, perspA, perspB;
let addresses, sources, templateSource, templated;
const rmDirs = [];

async function setUp() {
  ({ Ad4mClient, Perspective } = await import(path.join(root, 'core/lib/index.js')));
  ({ spawnLinkServer } = await import('./link-server-spawn.mjs'));
  ({ buildServerLinkBundle } = await import('./server-link-bundle.mjs'));
  ({ startWebExecutor } = await import(path.join(root, 'web-executor/js/node.ts')));

  linkServer = await spawnLinkServer();
  publisher = await makeSigner();

  const localDir = path.join(root, 'bootstrap-languages/local');
  sources = {
    languageLanguage: readFileSync(path.join(localDir, 'language-language.js'), 'utf8'),
    agentLanguage: readFileSync(path.join(localDir, 'agent-language.js'), 'utf8'),
    neighbourhoodLanguage: readFileSync(path.join(localDir, 'neighbourhood-language.js'), 'utf8'),
    perspectiveLanguage: readFileSync(path.join(localDir, 'perspective-language.js'), 'utf8'),
  };
  addresses = Object.fromEntries(
    Object.entries(sources).map(([role, source]) => [role, languageHash(source)]),
  );

  const { source: built } = await buildServerLinkBundle({
    serverUrl: linkServer.url,
    roomId: UID_PLACEHOLDER,
    keepHostExternal: true,
  });
  templateSource = asTemplate(built);

  store = makeStore();
  rmDirs.push(store.dir);
  for (const role of ['agentLanguage', 'neighbourhoodLanguage', 'perspectiveLanguage']) {
    store.putBundle(addresses[role], sources[role]);
    store.putMeta(addresses[role], await publisher.sign(
      languageMetaData(addresses[role], publisher.did, `local-${role}`),
    ));
  }
  const putTemplate = async (key, source, name) => {
    addresses[key] = languageHash(source);
    store.putBundle(addresses[key], source);
    store.putMeta(addresses[key], await publisher.sign(
      languageMetaData(addresses[key], publisher.did, name),
    ));
  };
  await putTemplate('template', templateSource, 'server-link-template');
  await putTemplate('dnaTemplate', DNA_TEMPLATE_SOURCE, 'dna-template');
  await putTemplate('twoVarTemplate', TWO_VAR_TEMPLATE_SOURCE, 'two-var-template');
  await putTemplate('swapTemplate', SWAP_TEMPLATE_SOURCE, 'swap-template');

  neighbourhoodStoreDir = mkdtempSync(path.join(tmpdir(), 'ad4m-nh-store-'));
  rmDirs.push(neighbourhoodStoreDir);

  const seed = {
    languageLanguageBundle: sources.languageLanguage,
    agentLanguage: addresses.agentLanguage,
    neighbourhoodLanguage: addresses.neighbourhoodLanguage,
    perspectiveLanguage: addresses.perspectiveLanguage,
    directMessageLanguage: '',
    trustedAgents: [publisher.did],
    knownLinkLanguages: [addresses.template],
    languageSettings: {
      // The language language's channel address is the legacy hash, whatever
      // `content_hash` gives the other languages (`language_language_address`).
      [legacyLanguageHash(sources.languageLanguage)]: { storagePath: store.dir },
      [addresses.neighbourhoodLanguage]: { storagePath: neighbourhoodStoreDir },
    },
  };

  const logLevel = process.env.APPLY_TEMPLATE_TEST_LOG || 'error';
  a = await startWebExecutor({ config: { seed }, logLevel });
  b = await startWebExecutor({ config: { seed }, logLevel });
  ad4mA = new Ad4mClient(URL_, '', { webSocketImpl: a.WorkerSocket });
  ad4mB = new Ad4mClient(URL_, '', { webSocketImpl: b.WorkerSocket });
  didA = (await ad4mA.agent.generate('apply-a-pass')).did ?? (await ad4mA.agent.status()).did;
  const didB = (await ad4mB.agent.generate('apply-b-pass')).did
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
const link = (n) => ({
  source: 'test://w4/source',
  predicate: 'test://w4/predicate',
  target: `test://w4/target-${n}`,
});
const hasTarget = async (persp, target) =>
  (await persp.get({ source: 'test://w4/source' })).some((l) => l.data.target === target);
const refusal = (promise) => promise.then(() => 'applied', (e) => `error: ${e.message}`);

const templateData = JSON.stringify({ UID: 'w4-room', name: 'w4 space link' });

const cases = [
  ['A templates the link language and publishes it to the store', async () => {
    templated = await ad4mA.languages.applyTemplateAndPublish(addresses.template, templateData);
    if (!templated?.address) fail(`answer ${JSON.stringify(templated)}`);
    if (templated.name !== 'w4 space link') fail(`name ${templated.name}`);
    // The bundle the store holds hashes to the answered address.
    const bundleFile = path.join(store.dir, `bundle-${templated.address}.js`);
    const metaFile = path.join(store.dir, `meta-${templated.address}.json`);
    if (!existsSync(bundleFile) || !existsSync(metaFile)) fail('store has no bundle/meta');
    const bundle = readFileSync(bundleFile, 'utf8');
    if (languageHash(bundle) !== templated.address) fail('stored bundle does not hash to the address');
    // The marker's declaration line now holds the room; the rest of the
    // source (its own `<to-be-filled>` checks included) is untouched.
    const lines = bundle.split('\n');
    const decl = lines[lines.indexOf(MARKER) + 1];
    if (!/^(var|let|const) \S+ = "w4-room"$/.test(decl)) fail(`UID line: ${decl}`);
    const meta = JSON.parse(readFileSync(metaFile, 'utf8'));
    if (meta.author !== didA) fail(`meta author ${meta.author}, A is ${didA}`);
    const data = typeof meta.data === 'string' ? JSON.parse(meta.data) : meta.data;
    if (data.templateSourceLanguageAddress !== addresses.template) {
      fail(`templateSourceLanguageAddress ${data.templateSourceLanguageAddress}`);
    }
    if (JSON.parse(data.templateAppliedParams).UID !== 'w4-room') {
      fail(`templateAppliedParams ${data.templateAppliedParams}`);
    }
    const handle = await ad4mA.languages.byAddress(templated.address);
    if (handle.address !== templated.address) fail(`A handle ${handle.address}`);
    return `address ${templated.address.slice(0, 12)}…, signed by A, loaded on A`;
  }],
  ['the same template data answers the same address again', async () => {
    const again = await ad4mA.languages.applyTemplateAndPublish(addresses.template, templateData);
    if (again.address !== templated.address) fail(`${again.address} != ${templated.address}`);
    return 'same address';
  }],
  ['B installs it by address through the templated-trust path', async () => {
    const handle = await ad4mB.languages.byAddress(templated.address);
    if (handle.address !== templated.address) fail(`B handle ${handle.address}`);
    return 'installed on B';
  }],
  ['A publishes a neighbourhood on it; B joins', async () => {
    perspA = await ad4mA.perspective.add('w4-a-room');
    await perspA.add(link('before-publish'));
    const url = await ad4mA.neighbourhood.publishFromPerspective(
      perspA.uuid, templated.address, new Perspective(),
    );
    if (!url?.startsWith('neighbourhood://')) fail(`publish answered ${url}`);
    await waitSynced(ad4mA, perspA.uuid, 'publish sync on A');
    const joined = await ad4mB.neighbourhood.joinFromUrl(url);
    perspB = await ad4mB.perspective.byUUID(joined.uuid);
    await waitSynced(ad4mB, joined.uuid, 'join sync on B');
    return `url ${url}`;
  }],
  ['links flow A→B and B→A', async () => {
    await waitFor('pre-publish link on B',
      () => hasTarget(perspB, 'test://w4/target-before-publish'), 60000);
    await perspA.add(link('a-to-b'));
    await waitFor('A→B link', () => hasTarget(perspB, 'test://w4/target-a-to-b'), 10000);
    await perspB.add(link('b-to-a'));
    await waitFor('B→A link', () => hasTarget(perspA, 'test://w4/target-b-to-a'), 10000);
    return 'both ways';
  }],
  ['a template with a Holochain DNA is refused', async () => {
    const answer = await refusal(ad4mA.languages.applyTemplateAndPublish(
      addresses.dnaTemplate, JSON.stringify({ UID: 'x' }),
    ));
    if (!/happ|DNA/i.test(answer)) fail(`dna answer: ${answer}`);
    return 'refused';
  }],
  ['a template variable left unfilled is refused, nothing published', async () => {
    const before = new Set(readdirStore());
    const answer = await refusal(ad4mA.languages.applyTemplateAndPublish(
      addresses.twoVarTemplate, JSON.stringify({ UID: 'x' }),
    ));
    if (!/unfilled/i.test(answer) || !/ROOM_SECRET/.test(answer)) fail(`unfilled answer: ${answer}`);
    const added = readdirStore().filter((f) => !before.has(f));
    if (added.length) fail(`store gained ${added.join(', ')}`);
    return 'refused';
  }],
  ['an unknown template address is refused', async () => {
    const answer = await refusal(ad4mA.languages.applyTemplateAndPublish(
      languageHash('// no such template'), JSON.stringify({ UID: 'x' }),
    ));
    if (!/error/.test(answer)) fail(`unknown answer: ${answer}`);
    return 'refused';
  }],
  ['template data that is not JSON is refused', async () => {
    const answer = await refusal(ad4mA.languages.applyTemplateAndPublish(
      addresses.template, '{not json',
    ));
    if (!/template_data|JSON/i.test(answer)) fail(`bad json answer: ${answer}`);
    return 'refused';
  }],
  ['the DNA check and the templating use one fetch of the source', async () => {
    const dnaBundle = [MARKER, 'var UID = "<to-be-filled>"', 'var happ = "aGFwcCBieXRlcw=="',
      'export const name = "swap-template"', 'export async function init() {}',
      'export async function teardown() {}'].join('\n');
    const fifo = serveInTurn(addresses.swapTemplate, [SWAP_TEMPLATE_SOURCE, dnaBundle]);
    try {
      let applied = null;
      let error = null;
      try {
        applied = await ad4mA.languages.applyTemplateAndPublish(
          addresses.swapTemplate, JSON.stringify({ UID: 'swap' }),
        );
      } catch (e) {
        error = e.message;
      }
      await sleep(100);
      if (fifo.reads() !== 1) {
        fail(`template source read ${fifo.reads()} times; answer: ${error ?? applied?.address}`);
      }
      if (error) fail(`a source-only first read was refused: ${error}`);
      const published = readFileSync(path.join(store.dir, `bundle-${applied.address}.js`), 'utf8');
      if (published.includes('var happ = ')) fail('the published bundle carries the DNA');
      if (!published.includes('var UID = "swap"')) fail('the published bundle is not templated');
      return 'one read';
    } finally {
      await fifo.drain();
    }
  }],
];

const readdirStore = () => readdirSync(store.dir);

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
