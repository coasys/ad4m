// The install-by-address and neighbourhood publish/join test (S13): two web
// executors (one Worker each) boot with an explicit seed whose
// `languageLanguageBundle` is the local language-language pointed at a
// shared on-disk store (`meta-<address>.json` + `bundle-<address>.js`,
// the same layout bootstrap-languages/local uses). `language.get` on an
// address the store holds fetches the signed meta and the bundle through
// the language language, verifies them, and evaluates the bundle in the
// Worker — no bundle file on the page, no `localLanguage.load`.
// `neighbourhood.publish` on A then stores a neighbourhood expression in
// the shared neighbourhood store, and `neighbourhood.join` on B reads it,
// installs its link language by address, and links sync both ways through
// the repo's link-server.
//
//   bash scripts/web-executor/build.sh         # once: web-executor/pkg/node
//   (cd core && pnpm run build)                # once: core/lib
//   pnpm --filter @coasys/link-server build     # once: dist/ (after pnpm install)
//   node tests/web-executor/language-install.test.mjs
//
// Red-first evidence: on the base every case after `setup` fails —
// `language.get` answers method-not-found (the wasm handler map registers
// no `language.*`) and `neighbourhood.publish`/`neighbourhood.join` the
// same; nothing reaches the store or the loader.
//
// The cases (order matters — they share the two running executors):
//   * `language.get` on the published link language's address installs it
//     on A (trusted meta, hash-pinned source) — the install request.
//   * Two concurrent `language.get`s deduplicate into one install.
//   * `neighbourhood.publish` on A writes the neighbourhood expression;
//     `neighbourhood.join` on B resolves it from the shared store and
//     installs the link language by address itself.
//   * A→B and B→A links propagate inside 5 s over the server link.
//   * Refusals: hash mismatch, no source, a meta whose proof does not
//     verify, an unknown address, a meta signed by an agent the seed does
//     not trust.
//   * A failed install is not cached: after the store gains the missing
//     bundle, the same address installs.
//   * A missing host extension (Holochain) fails the call that uses it,
//     not the load — the DROPPABLE/Nico rule.

import { createHash } from 'node:crypto';
import { mkdtempSync, mkdirSync, readFileSync, writeFileSync, rmSync, existsSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { tmpdir } from 'node:os';
import path from 'node:path';
import { languageHash, makeSigner } from './language-test-helpers.mjs';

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

// The content address (`languageHash`) and the meta signer (`makeSigner`)
// live in language-test-helpers.mjs.

// The CIDv1 format (`cidv1_content_hash`, rust-executor/src/content_hash.rs):
// raw codec 0x55, base32-lower multibase ("b" prefix), so "bafkrei…". The
// address a native node publishes under once #2108 flips `content_hash`.
const BASE32 = 'abcdefghijklmnopqrstuvwxyz234567';
const cidv1Hash = (content) => {
  const sha256 = createHash('sha256').update(content, 'utf8').digest();
  const bytes = Buffer.concat([Buffer.from([0x01, 0x55, 0x12, 0x20]), sha256]);
  let bits = 0, value = 0, out = 'b';
  for (const byte of bytes) {
    value = (value << 8) | byte; bits += 8;
    while (bits >= 5) { out += BASE32[(value >>> (bits - 5)) & 31]; bits -= 5; }
  }
  if (bits > 0) out += BASE32[(value << (5 - bits)) & 31];
  return out;
};
// Pinned by `content_hash::tests::cidv1_hello_world_is_pinned` on the Rust side.
const NATIVE_CIDV1_HELLO_WORLD = 'bafkreifzjut3te2nhyekklss27nh3k72ysco7y32koao5eei66wof36n5e';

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

// Hand-written fetched bundles for the missing-extension cases: a bundle
// that calls Holochain inside `init` (the call that runs at load) and one
// that calls it only inside `expressionGet` (a call the load never makes).
const EXTENSION_EARLY_SOURCE = [
  'import { holochainCall } from "ad4m:host"',
  'export const name = "extension-early"',
  'export async function init() { holochainCall() }',
  'export async function teardown() {}',
].join('\n');
const EXTENSION_LATE_SOURCE = [
  'import { holochainCall } from "ad4m:host"',
  'export const name = "extension-late"',
  'export async function init() {}',
  'export async function teardown() {}',
  'export async function expressionGet() { return holochainCall() }',
].join('\n');
// The seed's link language template (`knownLinkLanguages`): what
// `runtime.linkLanguageTemplates` answers with its meta.
const TEMPLATE_SOURCE = [
  'export const name = "template-probe"',
  'export async function init() {}',
  'export async function teardown() {}',
].join('\n');

const DEDUPE_SOURCE = [
  'export const name = "dedupe-probe"',
  'export async function init() {}',
  'export async function teardown() {}',
].join('\n');

// The did-gate bundle: `init` reads the agent DID — an error before
// `agent.generate` made one — and records it in its storagePath. A boot-time
// install of it can only fail; an install that runs once the agent exists
// writes the file.
const DID_GATE_SOURCE = [
  'import { agentDid, writeStorageFile } from "ad4m:host"',
  'export const name = "did-gate"',
  'export async function init() { writeStorageFile("init-did", agentDid()) }',
  'export async function teardown() {}',
].join('\n');

// The init-gate bundle: `init` marks `init-started` inside its own
// storagePath, then waits on a `gate-open` file there — a language whose
// pending-init window the test can observe from the outside. Its storage
// file calls resolve inside the seed-named `storagePath` (the scoped File
// I/O grant), and a relative name is inside it.
const GATE_SOURCE = [
  'import { readStorageFile, writeStorageFile } from "ad4m:host"',
  'export const name = "init-gate"',
  'export async function init() {',
  '  writeStorageFile("init-started", "1");',
  '  for (;;) {',
  '    try { if (readStorageFile("gate-open") === "open") return; } catch (_) {}',
  '    await new Promise((resolve) => setTimeout(resolve, 25));',
  '  }',
  '}',
  'export async function teardown() {}',
].join('\n');

// The init-retry bundle: `init` throws while `init-gate` is absent from
// its storagePath, so the first install fails after the bundle imported
// and registered. The module-level counter pins what the fix must give
// the retry: a retry that re-entered the failed attempt's ESM-cached
// module would run `init` on it a second time and throw again — only a
// fresh module installs.
const RETRY_GATE_SOURCE = [
  'import { readStorageFile } from "ad4m:host"',
  'export const name = "init-retry"',
  'let moduleInitRuns = 0;',
  'export async function init() {',
  '  moduleInitRuns += 1;',
  '  if (moduleInitRuns > 1) throw new Error("init re-ran on the cached module");',
  '  readStorageFile("init-gate");',
  '}',
  'export async function teardown() {}',
].join('\n');

// The gated link language: the same init-gate mechanism as `GATE_SOURCE`
// under its own name and storage dir, so a neighbourhood join on B can
// hold one install open while the test joins a second neighbourhood on
// the live link language beside it.
const GATE_LINK_SOURCE = [
  'import { readStorageFile, writeStorageFile } from "ad4m:host"',
  'export const name = "gate-link"',
  'export async function init() {',
  '  writeStorageFile("init-started", "1");',
  '  for (;;) {',
  '    try { if (readStorageFile("gate-open") === "open") return; } catch (_) {}',
  '    await new Promise((resolve) => setTimeout(resolve, 25));',
  '  }',
  '}',
  'export async function teardown() {}',
].join('\n');

// A Holochain link language: `init` counts its own runs in its storagePath
// (`attempts`, one "x" per run — the observable attempt counter), then calls
// `holochainRegisterDnas`, which the web shim refuses with its structured
// error (`code: "AD4M_HOST_UNSUPPORTED"`, `capability: "holochain"`). That
// reached failure — not any text in the bundle — latches the address.
const HC_SOURCE = [
  'import { holochainRegisterDnas, readStorageFile, writeStorageFile } from "ad4m:host"',
  'var happ = "the dna this language would install under a conductor";',
  'export const name = "hc-link"',
  'export async function init() {',
  '  let runs = "";',
  '  try { runs = readStorageFile("attempts"); } catch (_) {}',
  '  writeStorageFile("attempts", runs + "x");',
  '  await holochainRegisterDnas([happ]);',
  '}',
  'export async function teardown() {}',
].join('\n');

// A bundle that only mentions Holochain: the old text markers (`var happ = `
// in a comment, `holochainRegisterDnas(` in a string) and an optional
// function that would call it but that `init` never runs. It must install.
const HC_HARMLESS_SOURCE = [
  'import { holochainRegisterDnas } from "ad4m:host"',
  '// a native build would do: var happ = loadDna();',
  'const doc = "this language calls holochainRegisterDnas( only under a conductor";',
  'export const name = "hc-harmless"',
  'export async function init() {}',
  'export async function teardown() {}',
  'export async function optionalConductor() { await holochainRegisterDnas([doc]) }',
].join('\n');

let Ad4mClient, Perspective, spawnLinkServer, buildServerLinkBundle, startWebExecutor;
let store, neighbourhoodStoreDir, linkServer, publisher, stranger;
let a, b, ad4mA, ad4mB, perspA, perspB;
let addresses, sources, linkAddress, linkSource;
let initGateDir, initRetryDir, gateLinkDir, hcDir;
const rmDirs = [];

const room = { languageRoom: 'install-test-room' };

async function setUp() {
  ({ Ad4mClient, Perspective } = await import(path.join(root, 'core/lib/index.js')));
  ({ spawnLinkServer } = await import('./link-server-spawn.mjs'));
  ({ buildServerLinkBundle } = await import('./server-link-bundle.mjs'));
  ({ startWebExecutor } = await import(path.join(root, 'web-executor/js/node.ts')));

  linkServer = await spawnLinkServer();
  publisher = await makeSigner(root);
  stranger = await makeSigner(root);

  // The system languages: local bootstrap sources, loaded by address.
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

  // The link language: server-link-language with its room values templated
  // in and `ad4m:host` kept external — the fetched source the Worker's
  // loader rewrites, registers and imports.
  ({ source: linkSource } = await buildServerLinkBundle({
    serverUrl: linkServer.url,
    roomId: room.languageRoom,
    keepHostExternal: true,
  }));
  linkAddress = languageHash(linkSource);

  // The shared language store: every address either executor installs by.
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
    languageMetaData(linkAddress, publisher.did, 'server-link-install-test'),
  ));
  // The dedupe probe: a second valid address, unused by any neighbourhood.
  const dedupeAddress = languageHash(DEDUPE_SOURCE);
  store.putBundle(dedupeAddress, DEDUPE_SOURCE);
  store.putMeta(dedupeAddress, await publisher.sign(
    languageMetaData(dedupeAddress, publisher.did, 'dedupe-probe'),
  ));
  addresses.dedupe = dedupeAddress;
  addresses.template = languageHash(TEMPLATE_SOURCE);
  store.putBundle(addresses.template, TEMPLATE_SOURCE);
  store.putMeta(addresses.template, await publisher.sign(
    languageMetaData(addresses.template, publisher.did, 'template-probe'),
  ));

  // The init-gate language: installs on demand, and its init holds the
  // load open until the test writes `gate-open` into its storage dir.
  initGateDir = mkdtempSync(path.join(tmpdir(), 'ad4m-init-gate-'));
  rmDirs.push(initGateDir);
  addresses.initGate = languageHash(GATE_SOURCE);
  store.putBundle(addresses.initGate, GATE_SOURCE);
  store.putMeta(addresses.initGate, await publisher.sign(
    languageMetaData(addresses.initGate, publisher.did, 'init-gate'),
  ));

  // The init-retry language: same on-demand install; its init refuses
  // until the test writes `init-gate` into its storage dir.
  initRetryDir = mkdtempSync(path.join(tmpdir(), 'ad4m-init-retry-'));
  rmDirs.push(initRetryDir);
  addresses.initRetry = languageHash(RETRY_GATE_SOURCE);
  store.putBundle(addresses.initRetry, RETRY_GATE_SOURCE);
  store.putMeta(addresses.initRetry, await publisher.sign(
    languageMetaData(addresses.initRetry, publisher.did, 'init-retry'),
  ));

  // The gated link language: installs on demand when a neighbourhood names
  // it, its init held open by the test. Its own storage dir, so the gate is
  // independent of `initGate`'s.
  gateLinkDir = mkdtempSync(path.join(tmpdir(), 'ad4m-gate-link-'));
  rmDirs.push(gateLinkDir);
  addresses.gateLink = languageHash(GATE_LINK_SOURCE);
  store.putBundle(addresses.gateLink, GATE_LINK_SOURCE);
  store.putMeta(addresses.gateLink, await publisher.sign(
    languageMetaData(addresses.gateLink, publisher.did, 'gate-link'),
  ));

  // The Holochain link language: a verified bundle the loader refuses —
  // it can never run where no conductor exists.
  hcDir = mkdtempSync(path.join(tmpdir(), 'ad4m-hc-'));
  rmDirs.push(hcDir);
  addresses.hc = languageHash(HC_SOURCE);
  store.putBundle(addresses.hc, HC_SOURCE);
  store.putMeta(addresses.hc, await publisher.sign(
    languageMetaData(addresses.hc, publisher.did, 'hc-link'),
  ));

  // The shared neighbourhood store: publish writes `neighbourhood-<addr>.json`
  // here, the joiner reads it from here (File I/O storage mode).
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
    // Per-language settings by address: the language-language and the
    // neighbourhood language each get a shared on-disk store; the rest run
    // on the in-memory KV.
    languageSettings: {
      [addresses.languageLanguage]: { storagePath: store.dir },
      [addresses.neighbourhoodLanguage]: { storagePath: neighbourhoodStoreDir },
      [addresses.initGate]: { storagePath: initGateDir },
      [addresses.initRetry]: { storagePath: initRetryDir },
      [addresses.gateLink]: { storagePath: gateLinkDir },
      [addresses.hc]: { storagePath: hcDir },
    },
  };

  a = await startWebExecutor({ config: { seed }, logLevel: process.env.INSTALL_TEST_LOG || 'error' });
  b = await startWebExecutor({ config: { seed }, logLevel: process.env.INSTALL_TEST_LOG || 'error' });
  ad4mA = new Ad4mClient(URL_, '', { webSocketImpl: a.WorkerSocket });
  ad4mB = new Ad4mClient(URL_, '', { webSocketImpl: b.WorkerSocket });
  // agent.generate waits for the system languages: the language language
  // from the seed bundle, then the agent/neighbourhood/perspective
  // languages fetched by address through it.
  const didA = (await ad4mA.agent.generate('install-a-pass')).did
    ?? (await ad4mA.agent.status()).did;
  const didB = (await ad4mB.agent.generate('install-b-pass')).did
    ?? (await ad4mB.agent.status()).did;
  if (!didA?.startsWith('did:key:') || !didB?.startsWith('did:key:')) {
    fail(`agent dids: ${didA}, ${didB}`);
  }
}

// A neighbourhood expression written straight into the shared neighbourhood
// store — the file `neighbourhood.publish` would leave (`neighbourhood-<hash>.json`),
// without the publish's own link-language install, which for a bundle that cannot
// load here would block or fail the publish itself. What these cases exercise is
// the joiner's `ensure_link_language` and its install.
const putNeighbourhood = async (linkLanguage) => {
  const data = { linkLanguage, meta: { links: [] } };
  const address = languageHash(JSON.stringify(data));
  writeFileSync(
    path.join(neighbourhoodStoreDir, `neighbourhood-${address}.json`),
    JSON.stringify(await publisher.sign(data)),
  );
  return `neighbourhood://${address}`;
};

const handleOf = async (ad4m, uuid) =>
  (await ad4m.perspective.all()).find((p) => p.uuid === uuid);
const waitSynced = (ad4m, uuid, what, timeoutMs = 30000) =>
  waitFor(what, async () => ((await handleOf(ad4m, uuid))?.state === 'SYNCED')
    ? await handleOf(ad4m, uuid) : null, timeoutMs);

const link = (n) => ({
  source: 'test://s13/source',
  predicate: 'test://s13/predicate',
  target: `test://s13/target-${n}`,
});
const hasTarget = async (persp, target) =>
  (await persp.get({ source: 'test://s13/source' })).some((l) => l.data.target === target);

const cases = [
  ['runtime.linkLanguageTemplates answers the seed\'s templates with their metas', async () => {
    // What WE's SpaceStore reads first when it shares a space
    // (`knownLinkLanguageTemplates`). Native reads the seed's
    // knownLinkLanguages and each one's meta through the language language.
    const templates = await ad4mA.runtime.knownLinkLanguageTemplates();
    if (!Array.isArray(templates) || templates.length !== 1) {
      fail(`templates: ${JSON.stringify(templates)}`);
    }
    const [meta] = templates;
    if (meta.address !== addresses.template) fail(`address ${meta.address}`);
    if (meta.name !== 'template-probe') fail(`name ${meta.name}`);
    if (JSON.stringify(meta.possibleTemplateParams) !== '["name","uid"]') {
      fail(`params ${JSON.stringify(meta.possibleTemplateParams)}`);
    }
    return `1 template, "${meta.name}"`;
  }],
  ['language.get installs the link language by address on A', async () => {
    // The install request itself: meta + bundle fetched through the
    // language language, meta proof and author verified, the source's hash
    // checked against the address, the bundle evaluated in the Worker.
    const handle = await ad4mA.languages.byAddress(linkAddress);
    if (handle.address !== linkAddress) fail(`handle.address ${handle.address}`);
    if (!handle.name) fail(`no meta name on the handle: ${JSON.stringify(handle)}`);
    return `installed, name "${handle.name}"`;
  }],
  ['concurrent installs of one address deduplicate', async () => {
    const [one, two] = await Promise.all([
      ad4mB.languages.byAddress(addresses.dedupe),
      ad4mB.languages.byAddress(addresses.dedupe),
    ]);
    if (one.address !== addresses.dedupe || two.address !== addresses.dedupe) {
      fail(`dedupe handles: ${one.address}, ${two.address}`);
    }
    return 'both resolved';
  }],
  ['publish from A writes the neighbourhood; the perspective syncs', async () => {
    perspA = await ad4mA.perspective.add('install-a-room');
    // A link before the neighbourhood exists: the publish push
    // (share_links_after_publish) sends it once the language attaches.
    await perspA.add(link('before-publish'));
    const url = await ad4mA.neighbourhood.publishFromPerspective(
      perspA.uuid, linkAddress, new Perspective(),
    );
    if (!url?.startsWith('neighbourhood://')) fail(`publish answered ${url}`);
    const handle = await waitSynced(ad4mA, perspA.uuid, 'publish sync on A');
    if (handle.sharedUrl !== url) fail(`sharedUrl ${handle.sharedUrl}`);
    return `url ${url}, state ${handle.state}`;
  }],
  ['join from B resolves it and installs the link language', async () => {
    const url = (await handleOf(ad4mA, perspA.uuid)).sharedUrl;
    // B has never seen the link bundle: join installs it by address —
    // through the same language-language, hash-verified — then attaches.
    const joined = await ad4mB.neighbourhood.joinFromUrl(url);
    if (!joined.uuid) fail(`join answered ${JSON.stringify(joined)}`);
    perspB = await ad4mB.perspective.byUUID(joined.uuid);
    if (!perspB) fail(`no perspective proxy for ${joined.uuid}`);
    const handle = await waitSynced(ad4mB, joined.uuid, 'join sync on B');
    return `uuid ${joined.uuid.slice(0, 8)}…, state ${handle.state}`;
  }],
  ['pre-publish link reaches B', async () => {
    await waitFor('pre-publish link on B',
      () => hasTarget(perspB, 'test://s13/target-before-publish'), 60000);
    return 'on B';
  }],
  ['A→B within 5 s', async () => {
    await perspA.add(link('a-to-b'));
    await waitFor('A→B link', () => hasTarget(perspB, 'test://s13/target-a-to-b'), 5000);
    return 'on B';
  }],
  ['B→A within 5 s', async () => {
    await perspB.add(link('b-to-a'));
    await waitFor('B→A link', () => hasTarget(perspA, 'test://s13/target-b-to-a'), 5000);
    return 'on A';
  }],
  ['removal reaches A within 5 s', async () => {
    const mine = (await perspB.get({ source: 'test://s13/source' }))
      .find((l) => l.data.target === 'test://s13/target-b-to-a');
    if (!mine) fail('B lost its own link');
    await perspB.removeLinks([mine]);
    await waitFor('removal on A',
      async () => (!(await hasTarget(perspA, 'test://s13/target-b-to-a'))) || null, 5000);
    return 'gone on A';
  }],
  ['neighbourhood.sendBroadcast answers and the executor lives on', async () => {
    // WE broadcasts presence as soon as a space is open. The handler timed
    // itself with std::time::Instant, which panics on wasm32 ("time not
    // implemented on this platform") and takes the Worker down.
    const sent = await ad4mB.neighbourhood.sendBroadcastU(
      perspB.uuid, { links: [link('broadcast')] },
    );
    if (sent !== true) fail(`sendBroadcast answered ${sent}`);
    const status = await ad4mB.agent.status();
    if (!status.isUnlocked) fail(`B after the broadcast: ${JSON.stringify(status)}`);
    return 'sent, B still answers';
  }],
  ['a stored validity flag never survives the read', async () => {
    // The joined handle carries the expression's proof — native recomputes
    // `proof.valid`/`proof.invalid` on every read. A store that writes
    // `valid: true` beside a signature that does not hold must not reach
    // the client: the joined handle says false, the honest one true.
    const honest = await handleOf(ad4mB, perspB.uuid);
    if (honest.neighbourhood.proof.valid !== true) {
      fail(`honest neighbourhood proof: ${JSON.stringify(honest.neighbourhood.proof)}`);
    }
    const published = JSON.parse(readFileSync(
      path.join(neighbourhoodStoreDir, `neighbourhood-${honest.sharedUrl.slice('neighbourhood://'.length)}.json`),
      'utf8',
    ));
    published.proof.signature = '00ff';
    const forgedAddress = 'forged-neighbourhood-flag';
    writeFileSync(
      path.join(neighbourhoodStoreDir, `neighbourhood-${forgedAddress}.json`),
      JSON.stringify(published),
    );
    const forged = await ad4mB.neighbourhood.joinFromUrl(`neighbourhood://${forgedAddress}`);
    if (forged.neighbourhood.proof.valid !== false || forged.neighbourhood.proof.invalid !== true) {
      fail(`forged neighbourhood proof: ${JSON.stringify(forged.neighbourhood.proof)}`);
    }
    return 'honest reads valid, forged reads invalid';
  }],
  ['a bafk (CIDv1) address installs, as a Qm one does', async () => {
    if (cidv1Hash('hello world') !== NATIVE_CIDV1_HELLO_WORLD) {
      fail(`cidv1 helper drifted from native: ${cidv1Hash('hello world')}`);
    }
    const source = DEDUPE_SOURCE.replace('dedupe-probe', 'cidv1-probe');
    const bafk = cidv1Hash(source);
    const qm = languageHash(source);
    for (const address of [bafk, qm]) {
      store.putBundle(address, source);
      store.putMeta(address, await publisher.sign(
        languageMetaData(address, publisher.did, 'cidv1-probe'),
      ));
    }
    const one = await ad4mA.languages.byAddress(bafk);
    if (one.address !== bafk) fail(`bafk handle ${one.address}`);
    const two = await ad4mA.languages.byAddress(qm);
    if (two.address !== qm) fail(`qm handle ${two.address}`);
    return `${bafk.slice(0, 12)}… and ${qm.slice(0, 6)}… installed`;
  }],
  ['a bafk address whose bytes differ is refused', async () => {
    const claimed = cidv1Hash('// signed for these bytes');
    store.putBundle(claimed, '// but served these');
    store.putMeta(claimed, await publisher.sign(
      languageMetaData(claimed, publisher.did, 'cidv1-mismatch'),
    ));
    const answer = await ad4mA.languages.byAddress(claimed).then(
      () => 'installed', (e) => `error: ${e.message}`,
    );
    if (!/hash|mismatch|match/i.test(answer)) fail(`bafk mismatch answer: ${answer}`);
    return 'refused';
  }],
  ['a bundle whose hash is not its address is refused', async () => {
    // The address names different bytes than the store serves: the CID is
    // the pin, so a mismatch can never install.
    const claimed = languageHash('// the source the publisher signed for');
    store.putBundle(claimed, '// different bytes entirely');
    store.putMeta(claimed, await publisher.sign(
      languageMetaData(claimed, publisher.did, 'hash-mismatch'),
    ));
    const answer = await ad4mA.languages.byAddress(claimed).then(
      () => 'installed', (e) => `error: ${e.message}`,
    );
    if (!/hash|mismatch|match/i.test(answer)) fail(`mismatch answer: ${answer}`);
    return 'refused';
  }],
  ['a meta with no bundle behind it is refused', async () => {
    const missing = languageHash('// a bundle nobody stored');
    store.putMeta(missing, await publisher.sign(
      languageMetaData(missing, publisher.did, 'no-source'),
    ));
    const answer = await ad4mA.languages.byAddress(missing).then(
      () => 'installed', (e) => `error: ${e.message}`,
    );
    if (!/source/i.test(answer)) fail(`no-source answer: ${answer}`);
    return 'refused';
  }],
  ['a meta whose proof does not verify is refused', async () => {
    const forged = languageHash('// an honestly forged bundle');
    store.putBundle(forged, '// an honestly forged bundle');
    const meta = await publisher.sign(
      languageMetaData(forged, publisher.did, 'bad-proof'),
    );
    meta.proof.signature = '00ff';
    store.putMeta(forged, meta);
    const answer = await ad4mA.languages.byAddress(forged).then(
      () => 'installed', (e) => `error: ${e.message}`,
    );
    if (!/proof/i.test(answer)) fail(`bad-proof answer: ${answer}`);
    return 'refused';
  }],
  ['an address the store has never heard of is refused', async () => {
    const answer = await ad4mA.languages.byAddress(languageHash('// not in the store'))
      .then(() => 'installed', (e) => `error: ${e.message}`);
    if (!/not found|not loaded|no language/i.test(answer)) fail(`unknown answer: ${answer}`);
    return 'refused';
  }],
  ['a meta signed by an agent the seed does not trust is refused', async () => {
    const theirs = languageHash('// a stranger\'s bundle');
    store.putBundle(theirs, '// a stranger\'s bundle');
    store.putMeta(theirs, await stranger.sign(
      languageMetaData(theirs, stranger.did, 'stranger-language'),
    ));
    const answer = await ad4mA.languages.byAddress(theirs).then(
      () => 'installed', (e) => `error: ${e.message}`,
    );
    if (!/trusted|templated/i.test(answer)) fail(`untrusted answer: ${answer}`);
    return 'refused';
  }],
  ["a store that serves another language's meta and bundle is refused", async () => {
    // The swap the trusted-author path must catch: a valid proof over B's
    // meta plus B's bundle, served for a request of A. The requested
    // address is the pin — B must never load as A.
    const asked = languageHash('// the requested language A');
    const served = languageHash('// the bundle B the store answers with');
    store.putMeta(asked, await publisher.sign(
      languageMetaData(served, publisher.did, 'swapped-language'),
    ));
    store.putBundle(asked, '// the bundle B the store answers with');
    const answer = await ad4mA.languages.byAddress(asked).then(
      () => 'installed', (e) => `error: ${e.message}`,
    );
    if (!/error/.test(answer)) fail(`swap answer: ${answer}`);
    return 'refused';
  }],
  ['a templated meta under A whose result is another address is refused', async () => {
    // The untrusted path checks the served source against the templated
    // result — but the load registers it under the REQUESTED address, so
    // the bytes must hash to that, not only to what the template produced.
    const templateSource = [
      '//!@ad4m-template-variable',
      'const uid = "<to-be-filled>";',
      'export const name = "template-probe";',
      'export async function init() {}',
      'export async function teardown() {}',
    ].join('\n');
    const templateAddress = languageHash(templateSource);
    store.putBundle(templateAddress, templateSource);
    store.putMeta(templateAddress, await publisher.sign(
      languageMetaData(templateAddress, publisher.did, 'template-probe'),
    ));
    // `apply_template_data` rewrites the declared line without the
    // semicolon: this is exactly what applying {uid: "room-9"} produces.
    const templatedResult = [
      '//!@ad4m-template-variable',
      'const uid = "room-9"',
      'export const name = "template-probe";',
      'export async function init() {}',
      'export async function teardown() {}',
    ].join('\n');
    const asked = languageHash('// an address nobody published under');
    store.putMeta(asked, await stranger.sign({
      ...languageMetaData(languageHash(templatedResult), stranger.did, 'templated-claimed'),
      templated: true,
      templateAppliedParams: JSON.stringify({ name: 'templated-claimed', uid: 'room-9' }),
      templateSourceLanguageAddress: templateAddress,
    }));
    store.putBundle(asked, templatedResult);
    const answer = await ad4mA.languages.byAddress(asked).then(
      () => 'installed', (e) => `error: ${e.message}`,
    );
    if (!/error/.test(answer)) fail(`templated swap answer: ${answer}`);
    return 'refused';
  }],
  ['a template whose meta proof does not verify is refused', async () => {
    // The store claims the trusted publisher published the template: the
    // author field says so, but the signature is a stranger's — checking
    // `author` alone lets any DID stand in for a trusted one.
    const templateSource = [
      '//!@ad4m-template-variable',
      'const uid = "<to-be-filled>";',
      'export const name = "forged-template";',
      'export async function init() {}',
      'export async function teardown() {}',
    ].join('\n');
    const templateAddress = languageHash(templateSource);
    store.putBundle(templateAddress, templateSource);
    const templateMeta = await stranger.sign(
      languageMetaData(templateAddress, publisher.did, 'forged-template'),
    );
    templateMeta.author = publisher.did;
    store.putMeta(templateAddress, templateMeta);
    const templatedResult = [
      '//!@ad4m-template-variable',
      'const uid = "room-10"',
      'export const name = "forged-template";',
      'export async function init() {}',
      'export async function teardown() {}',
    ].join('\n');
    const asked = languageHash(templatedResult);
    store.putMeta(asked, await stranger.sign({
      ...languageMetaData(asked, stranger.did, 'forged-template-child'),
      templated: true,
      templateAppliedParams: JSON.stringify({ name: 'forged-template', uid: 'room-10' }),
      templateSourceLanguageAddress: templateAddress,
    }));
    store.putBundle(asked, templatedResult);
    const answer = await ad4mA.languages.byAddress(asked).then(
      () => 'installed', (e) => `error: ${e.message}`,
    );
    if (!/proof/i.test(answer)) fail(`forged template answer: ${answer}`);
    return 'refused';
  }],
  ['a template meta signed for another address is refused', async () => {
    // Proof verifies and the author is trusted — but the meta was signed
    // for B, so it approves nothing about T. Like the requested meta's own
    // address check on the trusted path.
    const templateSource = [
      '//!@ad4m-template-variable',
      'const uid = "<to-be-filled>";',
      'export const name = "misnamed-template";',
      'export async function init() {}',
      'export async function teardown() {}',
    ].join('\n');
    const templateAddress = languageHash(templateSource);
    store.putBundle(templateAddress, templateSource);
    store.putMeta(templateAddress, await publisher.sign(
      languageMetaData(languageHash('// some other language'), publisher.did, 'misnamed-template'),
    ));
    const templatedResult = [
      '//!@ad4m-template-variable',
      'const uid = "room-11"',
      'export const name = "misnamed-template";',
      'export async function init() {}',
      'export async function teardown() {}',
    ].join('\n');
    const asked = languageHash(templatedResult);
    store.putMeta(asked, await stranger.sign({
      ...languageMetaData(asked, stranger.did, 'misnamed-template-child'),
      templated: true,
      templateAppliedParams: JSON.stringify({ name: 'misnamed-template', uid: 'room-11' }),
      templateSourceLanguageAddress: templateAddress,
    }));
    store.putBundle(asked, templatedResult);
    const answer = await ad4mA.languages.byAddress(asked).then(
      () => 'installed', (e) => `error: ${e.message}`,
    );
    if (!/error/.test(answer)) fail(`misnamed template answer: ${answer}`);
    return 'refused';
  }],
  ['a template source that is not its address is refused', async () => {
    // The widest case: the store serves the target bundle itself as the
    // template's "source". Substituting into bytes that already hold the
    // values is a no-op, so the re-templated hash equals the requested
    // address — every hash check on the RESULT passes, and only binding
    // the template's own bytes to `template_source` catches it.
    const templateAddress = languageHash('// the template nobody serves');
    const templatedResult = [
      '//!@ad4m-template-variable',
      'const uid = "room-12"',
      'export const name = "self-serving-template";',
      'export async function init() {}',
      'export async function teardown() {}',
    ].join('\n');
    store.putBundle(templateAddress, templatedResult);
    store.putMeta(templateAddress, await publisher.sign(
      languageMetaData(templateAddress, publisher.did, 'self-serving-template'),
    ));
    const asked = languageHash(templatedResult);
    store.putMeta(asked, await stranger.sign({
      ...languageMetaData(asked, stranger.did, 'self-serving-child'),
      templated: true,
      templateAppliedParams: JSON.stringify({ name: 'self-serving-template', uid: 'room-12' }),
      templateSourceLanguageAddress: templateAddress,
    }));
    store.putBundle(asked, templatedResult);
    const answer = await ad4mA.languages.byAddress(asked).then(
      () => 'installed', (e) => `error: ${e.message}`,
    );
    if (!/hash|mismatch/i.test(answer)) fail(`self-serving template answer: ${answer}`);
    return 'refused';
  }],
  ['language.get waits out a pending init', async () => {
    // The loader registers the bundle before `init` runs — an init-time
    // emit must route — so "registered" alone cannot answer "loaded": a
    // get served on registration succeeds while init is still pending,
    // before the meta name is even set (it lands after `load_bundle`). The
    // gate bundle writes `init-started` then blocks on `gate-open`.
    const startedFile = path.join(initGateDir, 'init-started');
    const openFile = path.join(initGateDir, 'gate-open');
    const first = ad4mB.languages.byAddress(addresses.initGate);
    await waitFor('init to start', async () => existsSync(startedFile) || null, 10000);
    const second = ad4mB.languages.byAddress(addresses.initGate).then(
      (handle) => ({ handle }), (e) => ({ error: e.message }),
    );
    const early = await Promise.race([second, sleep(500).then(() => 'pending')]);
    if (early !== 'pending') {
      fail(`a get during pending init answered: ${JSON.stringify(early)}`);
    }
    writeFileSync(openFile, 'open');
    const outcome = await Promise.race([
      second,
      sleep(10000).then(() => ({ error: 'the waiting get never answered' })),
    ]);
    if (outcome.error) fail(`the waiting get: ${outcome.error}`);
    if (outcome.handle.name !== 'init-gate') {
      fail(`the handle should carry the meta name: ${JSON.stringify(outcome.handle)}`);
    }
    await first;
    return 'waited out the gate, then answered with the meta name';
  }],
  ['a failed init does not spend the address: the retry installs', async () => {
    // init fails while `init-gate` is absent — after the bundle imported
    // and registered, so the failure lands mid-install. The record goes
    // Failed and the Rust retry re-runs the pipeline: the loader must
    // give it a fresh module under a fresh specifier — the failed
    // attempt's module sits in the ESM cache for good — not the
    // spent-key refusal.
    const first = await ad4mB.languages.byAddress(addresses.initRetry).then(
      () => 'installed', (e) => `error: ${e.message}`,
    );
    if (!/error/.test(first)) fail(`first call: ${first}`);
    writeFileSync(path.join(initRetryDir, 'init-gate'), 'open');
    const handle = await ad4mB.languages.byAddress(addresses.initRetry);
    if (handle.address !== addresses.initRetry) {
      fail(`retry handle ${handle.address}`);
    }
    return 'the retry installed on a fresh module';
  }],
  ['a failed install is not cached: the retry installs', async () => {
    const retried = languageHash('// arrives late');
    store.putMeta(retried, await publisher.sign(
      languageMetaData(retried, publisher.did, 'late-arrival'),
    ));
    const first = await ad4mB.languages.byAddress(retried).then(
      () => 'installed', (e) => `error: ${e.message}`,
    );
    if (!/error/.test(first)) fail(`first call: ${first}`);
    store.putBundle(retried, '// arrives late');
    const handle = await ad4mB.languages.byAddress(retried);
    if (handle.address !== retried) fail(`retry handle ${handle.address}`);
    return 'second call installed';
  }],
  ['a known link language whose init needs the agent installs at generate', async () => {
    // The seed's knownLinkLanguages are agent-dependent languages (a link
    // language's `init` reads the agent DID). A boot-time install of one
    // fails there and the seed entry was never retried; the install runs
    // from the system-language wait `agent.generate` makes instead. The
    // signal is the init's own storage write — it can only appear once an
    // agent exists.
    const didDir = mkdtempSync(path.join(tmpdir(), 'ad4m-did-gate-'));
    rmDirs.push(didDir);
    const didAddress = languageHash(DID_GATE_SOURCE);
    store.putBundle(didAddress, DID_GATE_SOURCE);
    const c = await startWebExecutor({
      config: {
        seed: {
          languageLanguageBundle: sources.languageLanguage,
          agentLanguage: '',
          neighbourhoodLanguage: '',
          perspectiveLanguage: '',
          directMessageLanguage: '',
          trustedAgents: [publisher.did],
          knownLinkLanguages: [didAddress],
          languageSettings: {
            [addresses.languageLanguage]: { storagePath: store.dir },
            [didAddress]: { storagePath: didDir },
          },
        },
      },
      logLevel: process.env.INSTALL_TEST_LOG || 'error',
    });
    try {
      const ad4mC = new Ad4mClient(URL_, '', { webSocketImpl: c.WorkerSocket });
      await ad4mC.agent.generate('install-c-pass');
      const written = await waitFor(
        'the seed link language to install once the agent exists',
        () => (existsSync(path.join(didDir, 'init-did'))
          ? readFileSync(path.join(didDir, 'init-did'), 'utf8')
          : null),
        30000,
      );
      if (!written.startsWith('did:key:')) fail(`init recorded: ${written}`);
      return `installed with the agent: ${written.slice(0, 36)}…`;
    } finally {
      await c.terminate();
    }
  }],
  ['a missing extension fails the call, never the load', async () => {
    // `holochainCall` inside init: the load itself makes the call, so the
    // install fails with the extension's clear error.
    const earlyAddress = languageHash(EXTENSION_EARLY_SOURCE);
    store.putBundle(earlyAddress, EXTENSION_EARLY_SOURCE);
    store.putMeta(earlyAddress, await publisher.sign(
      languageMetaData(earlyAddress, publisher.did, 'extension-early'),
    ));
    const early = await ad4mA.languages.byAddress(earlyAddress).then(
      () => 'installed', (e) => `error: ${e.message}`,
    );
    if (!/Holochain|not available/i.test(early)) fail(`early answer: ${early}`);
    // `holochainCall` only inside a call nobody makes: the language
    // installs fine — a missing extension must not block loading.
    const lateAddress = languageHash(EXTENSION_LATE_SOURCE);
    store.putBundle(lateAddress, EXTENSION_LATE_SOURCE);
    store.putMeta(lateAddress, await publisher.sign(
      languageMetaData(lateAddress, publisher.did, 'extension-late'),
    ));
    const handle = await ad4mA.languages.byAddress(lateAddress);
    if (handle.address !== lateAddress) fail(`late handle ${handle.address}`);
    return 'init-time call refused, load-time free';
  }],
  ['a stuck link-language install does not block another neighbourhood\'s attach', async () => {
    // Two neighbourhoods, their expressions dropped into the shared store by
    // hand: one naming the gate link language (its init holds until `gate-open`),
    // one on the live server link language. B joins the gated one, and once its
    // init is visibly running joins the live one — which must reach SYNCED on
    // its own install record while the gated init still waits. (Installs are
    // per address; this pins that a hanging install cannot hold a sibling's
    // attach back.)
    const gatedUrl = await putNeighbourhood(addresses.gateLink);
    const gated = await ad4mB.neighbourhood.joinFromUrl(gatedUrl);
    const gateStarted = path.join(gateLinkDir, 'init-started');
    await waitFor('gated link-language init',
      async () => existsSync(gateStarted) || null, 15000);
    const liveUrl = await putNeighbourhood(linkAddress);
    const live = await ad4mB.neighbourhood.joinFromUrl(liveUrl);
    const handle = await waitSynced(ad4mB, live.uuid,
      'live NH attach beside a stuck install', 60000);
    const gatedState = (await handleOf(ad4mB, gated.uuid))?.state;
    if (gatedState === 'SYNCED') {
      fail(`the gated neighbourhood synced before its gate: ${gatedState}`);
    }
    // Open the gate: the install completes and the perspective attaches.
    // INSTALLED_BUT_NOT_SYNCED only flashes — a bundle without PerspectiveSync
    // has its sync loop mark the perspective SYNCED on the wake attach sends,
    // so attach is read as "left the join state without failing".
    writeFileSync(path.join(gateLinkDir, 'gate-open'), 'open');
    const after = await waitFor('the gated neighbourhood to attach', async () => {
      const state = (await handleOf(ad4mB, gated.uuid))?.state;
      return (state === 'LINK_LANGUAGE_INSTALLED_BUT_NOT_SYNCED' || state === 'SYNCED')
        ? state : null;
    }, 30000);
    return `live NH ${handle.state} while a sibling install waited; the gated one attached after its gate`;
  }],
  ['a bundle that only mentions Holochain installs', async () => {
    // The text markers the old check latched on, plus an optional function
    // that calls Holochain but that the load never runs: none of it is a
    // reached failure, so the language loads.
    const harmless = languageHash(HC_HARMLESS_SOURCE);
    store.putBundle(harmless, HC_HARMLESS_SOURCE);
    store.putMeta(harmless, await publisher.sign(
      languageMetaData(harmless, publisher.did, 'hc-harmless'),
    ));
    const handle = await ad4mA.languages.byAddress(harmless);
    if (handle.address !== harmless) fail(`harmless handle ${handle.address}`);
    return 'markers in comments/strings and optional code load fine';
  }],
  ['a Holochain link language fails fast and the attach stops retrying', async () => {
    // init reaches `holochainRegisterDnas`; the shim's structured error
    // latches the address uninstallable, and the joiner's
    // `ensure_link_language` logs one refusal and stops. The evidence is the
    // language's own attempt counter (`attempts` in its storagePath), not
    // the absence of log lines.
    const attempts = () => {
      try { return readFileSync(path.join(hcDir, 'attempts'), 'utf8').length; } catch { return 0; }
    };
    const tail = async () => (await b.call('log.tail')).lines;
    const hcUrl = await putNeighbourhood(addresses.hc);
    const joined = await ad4mB.neighbourhood.joinFromUrl(hcUrl);
    await waitFor('the uninstallable latch in B\'s log', async () =>
      (await tail()).some((l) => l.includes('cannot run in the web executor')) || null,
      15000);
    // The latch log comes only after the failed install; by then init ran once.
    if (attempts() !== 1) fail(`init ran ${attempts()} times before the latch, not 1`);
    const handle = await handleOf(ad4mB, joined.uuid);
    if (handle?.state !== 'LINK_LANGUAGE_FAILED_TO_INSTALL') {
      fail(`the neighbourhood's state: ${handle?.state}`);
    }
    // A failed, unlatched record re-runs the pipeline on the next get (the
    // late-arrival case above): this get is the deterministic retry trigger.
    // Latched, it refuses with the recorded Holochain error and init does
    // not run again — the bundle and meta are still in the store, so a
    // re-run would have counted a second attempt.
    const answer = await ad4mB.languages.byAddress(addresses.hc).then(
      () => 'installed', (e) => `error: ${e.message}`,
    );
    if (!/Holochain/i.test(answer)) fail(`the latched get answered: ${answer}`);
    if (attempts() !== 1) fail(`init ran ${attempts()} times after a latched get, not 1`);
    return 'one init attempt, latched; get refuses without re-running';
  }],
  ['teardown', async () => {
    await a?.terminate();
    await b?.terminate();
    await linkServer?.close();
    for (const dir of rmDirs) rmSync(dir, { recursive: true, force: true });
    return 'workers and stores gone';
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
