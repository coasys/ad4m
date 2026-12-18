// The web executor's reliability run: ONE realistic session, step by step, against a real
// staging neighbourhood. Where run.mjs checks each mechanism in isolation (local link-server,
// fresh perspectives), this drives the path a user takes and reports every step as its own
// PASS/FAIL, so "always works" is a table and not a feeling:
//
//   1. fresh start     tab 1 (cross-origin isolated, so step 6 can freeze it) boots the shared
//                      tab executor with the mainnet seed: leader, OPFS, agent.generate.
//   2. join            neighbourhood.join of the staging neighbourhood (server-link-language).
//   3. sync            the joined perspective reaches SYNCED with links from the server, and the
//                      count does not grow in the 20 s after (SYNCED means the history is in).
//   4. reload ×3       each: reload, boot, same DID (locked), unlock, SYNCED again, no link lost.
//   5. second tab      tab 2 follows tab 1; through the relay it sees the agent and the links.
//   6. freeze leader   tab 1's main thread busy-blocks (production takeover timings): tab 2
//                      takes the lock and answers within 15 s, unlocks, the space is SYNCED.
//   7. add link        tab 2 adds a shared link: it is in the perspective, and it reaches the
//                      link server's room log (checked over the server's own sync API);
//                      after the block ends, tab 1 reads it back through its relay.
//
// A failed step does not end the run when later steps can still say something: a step whose
// precondition failed is BLOCKED, not FAIL. Exit 0 only when every step passed.
//
//   bash scripts/web-executor/reliability.sh        # builds, installs deps, runs this
//
// Env:
//   E2E_DEPS        dir with node_modules/playwright-core (default ~/.cache/ad4m-web-e2e)
//   CHROMIUM        the browser binary
//   RELIABILITY_NH  neighbourhood URL (default: the staging We test space below)
//   RELIABILITY_ROOM  the server-link-language room id (step 7's server check; default: the
//                     room the executor's own requests name)
//   RELIABILITY_LINK_SERVERS  comma list of link servers to check (default staging, then prod)
//   RELIABILITY_TAKEOVER_MS  step 6's budget from freeze to a usable new leader (default 15000)
//   RELIABILITY_SYNC_MS  how long a sync may take (default 300000)
//   RELIABILITY_REPORT  write the step table as JSON here
//   E2E_HEADED=1, E2E_VERBOSE=1, E2E_CORE_LOG as in run.mjs
//
// Needs the network: the language stores and link-staging.ad4m.dev. The stores send no CORS
// headers to a page origin, so the context routes them and adds CORS (as connect's hosted
// build gets through its proxy); that is a test-harness shim, not what is under test.

import { createRequire } from 'node:module';
import { createServer } from 'node:http';
import { copyFile, mkdtemp, readFile, rm, stat, writeFile } from 'node:fs/promises';
import { existsSync } from 'node:fs';
import { homedir, tmpdir } from 'node:os';
import { execFileSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(here, '../../..');
const PASS = 'reliability-passphrase';
const NH = process.env.RELIABILITY_NH ?? 'neighbourhood://QmzSYwdgEga6eQYE5t263YLGCf584wtjpwXH9KB76MDDVJrxFJ7';
// Default: the room the executor itself talks to (seen on the wire in corsForStores).
let ROOM = process.env.RELIABILITY_ROOM ?? null;
const roomsSeen = new Map();
const LINK_SERVERS = (process.env.RELIABILITY_LINK_SERVERS ?? 'https://link-staging.ad4m.dev,https://link.ad4m.dev').split(',');
const SYNC_MS = Number(process.env.RELIABILITY_SYNC_MS ?? 300_000);
const NAME = 'ad4m-reliability';
const TAKEOVER_BUDGET_MS = Number(process.env.RELIABILITY_TAKEOVER_MS ?? 15_000);

const esbuild = createRequire(path.join(root, 'link-server/package.json'))('esbuild');
const depsDir = process.env.E2E_DEPS || path.join(homedir(), '.cache/ad4m-web-e2e');
const { chromium } = createRequire(path.join(depsDir, 'package.json'))('playwright-core');

function chromiumPath() {
  if (process.env.CHROMIUM) return process.env.CHROMIUM;
  try {
    const own = chromium.executablePath();
    if (own && existsSync(own)) return undefined;
  } catch { /* not installed */ }
  for (const name of ['chromium', 'chromium-browser', 'google-chrome']) {
    try { return execFileSync('which', [name], { encoding: 'utf8' }).trim(); } catch { /* next */ }
  }
  throw new Error('no Chromium: set CHROMIUM or run `npx playwright install chromium`');
}

// --- build + serve (the same bundle run.mjs serves) -------------------------------------------

const out = await mkdtemp(path.join(tmpdir(), 'ad4m-web-reliability-'));
async function build() {
  const glue = path.join(root, 'web-executor/pkg/web');
  if (!existsSync(path.join(glue, 'web_executor_bg.wasm'))) {
    throw new Error('web-executor/pkg/web missing: bash scripts/web-executor/build.sh web');
  }
  const common = { bundle: true, format: 'esm', platform: 'browser', target: 'es2022', logLevel: 'warning' };
  await esbuild.build({ ...common, entryPoints: [path.join(here, 'page.ts')], outfile: path.join(out, 'page.js') });
  await esbuild.build({ ...common, entryPoints: [path.join(root, 'web-executor/js/browser-worker.ts')], outfile: path.join(out, 'worker.js') });
  await copyFile(path.join(glue, 'web_executor_bg.wasm'), path.join(out, 'web_executor_bg.wasm'));
  await copyFile(path.join(root, 'web-executor/js/node_modules/brotli-wasm/pkg.web/brotli_wasm_bg.wasm'), path.join(out, 'brotli_wasm_bg.wasm'));
  await copyFile(path.join(root, 'web-executor/js/ad4m-host-shim.mjs'), path.join(out, 'ad4m-host-shim.mjs'));
  await copyFile(path.join(root, 'rust-executor/src/mainnet_seed.json'), path.join(out, 'mainnet_seed.json'));
  await writeFile(path.join(out, 'index.html'),
    '<!doctype html><meta charset="utf-8"><title>loading</title><script type="module" src="./page.js"></script>\n');
}

const TYPES = { '.html': 'text/html', '.js': 'text/javascript', '.mjs': 'text/javascript', '.wasm': 'application/wasm', '.json': 'application/json' };
// Every response is cross-origin isolated: tab 1 must be able to freeze (SharedArrayBuffer),
// and tab 2 must load the same way so both stay one agent cluster's peers.
const COI = { 'cross-origin-opener-policy': 'same-origin', 'cross-origin-embedder-policy': 'require-corp', 'cross-origin-resource-policy': 'same-origin' };
function serve() {
  const server = createServer(async (req, res) => {
    const url = new URL(req.url, 'http://x');
    const file = path.join(out, path.normalize(decodeURIComponent(url.pathname)));
    if (!file.startsWith(out)) { res.writeHead(403).end(); return; }
    try {
      const target = (await stat(file)).isDirectory() ? path.join(file, 'index.html') : file;
      const body = await readFile(target);
      res.writeHead(200, { ...COI, 'content-type': TYPES[path.extname(target)] ?? 'application/octet-stream', 'cache-control': 'no-store' });
      res.end(body);
    } catch {
      res.writeHead(404).end();
    }
  });
  return new Promise((resolve) => server.listen(0, '127.0.0.1', () => resolve(server)));
}

// The language stores and link servers: CORS for the page origin (see the header comment).
// `cross-origin-resource-policy: cross-origin` too, since the documents are COEP require-corp.
const STORES = /^https:\/\/(bootstrap-store-gateway\.perspect3vism\.workers\.dev|[0-9a-f]+\.r2\.cloudflarestorage\.com|link\.ad4m\.dev|link-staging\.ad4m\.dev|store\.ad4m\.dev|pkg\.pr\.new)\//;
const CORS = {
  'access-control-allow-origin': '*',
  'access-control-allow-methods': 'GET, POST, PUT, DELETE, OPTIONS',
  'access-control-allow-headers': '*',
  'cross-origin-resource-policy': 'cross-origin',
};
async function corsForStores(context) {
  await context.route(STORES, async (route) => {
    const url = new URL(route.request().url());
    const room = /\/rooms\/([^/?]+)/.exec(url.pathname)?.[1];
    if (room) roomsSeen.set(`${url.origin} ${room}`, (roomsSeen.get(`${url.origin} ${room}`) ?? 0) + 1);
    if (route.request().method() === 'OPTIONS') return route.fulfill({ status: 204, headers: CORS });
    try {
      const response = await route.fetch();
      await route.fulfill({ response, headers: { ...response.headers(), ...CORS } });
    } catch (error) {
      if (/disposed|closed/i.test(error.message)) return;
      await route.abort().catch(() => {});
    }
  });
}

// --- page helpers -----------------------------------------------------------------------------

let origin;
const consoleErrors = [];
async function openPage(context, label) {
  const page = await context.newPage();
  page.on('console', (msg) => {
    if (process.env.E2E_VERBOSE === '1') console.log(`  [${label}] ${msg.type()} ${msg.text().slice(0, 400)}`);
    if (msg.type() === 'error') consoleErrors.push(`[${label}] ${msg.text().slice(0, 300)}`);
  });
  page.on('pageerror', (err) => consoleErrors.push(`[${label}] pageerror ${err.message}`));
  await page.goto(`${origin}/?log=${process.env.E2E_CORE_LOG ?? 'error'}`);
  await page.waitForFunction(() => document.title.endsWith('ready'));
  return page;
}
async function ready(page) {
  await page.waitForFunction(() => document.title.endsWith('ready'));
}

const e = (page, fn, arg) => page.evaluate(fn, arg);
const rejectAfter = (ms, label) => new Promise((_, reject) => setTimeout(() => reject(new Error(`${label} timed out after ${ms} ms`)), ms));
const rpc = (page, type, params = {}, ms = 30_000) => Promise.race([
  e(page, ([t, p]) => globalThis.e2e.rpc(t, p), [type, params]),
  rejectAfter(ms, `rpc(${type})`),
]);
const call = (page, name, args, ms = 30_000) => Promise.race([
  e(page, ([n, a]) => globalThis.e2e.call(n, a), [name, args]),
  rejectAfter(ms, `call(${name})`),
]);
async function waitFor(what, check, ms = 30_000, every = 500) {
  const end = Date.now() + ms;
  let last;
  while (Date.now() < end) {
    try { const r = await check(); if (r) return r; } catch (err) { last = err; }
    await new Promise((r) => setTimeout(r, every));
  }
  throw new Error(`timed out (${ms} ms) waiting for ${what}${last ? `: ${last.message}` : ''}`);
}

/** The shared tab executor on this page, with the mainnet seed (as Connect boots it). */
async function startTab(page, options = {}) {
  return e(page, async (opts) => {
    const seed = await (await fetch('./mainnet_seed.json')).json();
    return globalThis.e2e.startTab(opts.name, { ...opts, config: { seed } });
  }, { name: NAME, ...options });
}
async function lead(page, ms = 60_000) {
  await waitFor('this tab leads', () => e(page, () => globalThis.e2e.role() === 'leader'), ms);
  await Promise.race([e(page, () => globalThis.e2e.leading()), rejectAfter(ms, 'leading')]);
}
async function unlock(page) {
  const s = await rpc(page, 'agent.unlock', { passphrase: PASS, holochain: false }, 60_000);
  if (!s?.isUnlocked) throw new Error(`unlock: ${JSON.stringify(s)}`);
}
const nhPerspective = async (page) =>
  (await rpc(page, 'perspective.all')).find((p) => p.sharedUrl === NH || p.neighbourhood?.url === NH || p.sharedUrl?.includes(NH.replace('neighbourhood://', '')));
const linkCount = async (page, uuid) => (await rpc(page, 'perspective.queryLinks', { uuid, query: {} }, 120_000)).length;
/** Waits until the space is SYNCED and holds at least `min` links (min 1). */
async function synced(page, min = 1, ms = SYNC_MS) {
  let seen = null;
  try {
    return await waitFor(`space SYNCED with ≥${min} links`, async () => {
      const p = await nhPerspective(page);
      if (!p) { seen = 'no perspective'; return null; }
      const n = await linkCount(page, p.uuid);
      seen = `${p.state}, ${n} links`;
      return p.state === 'SYNCED' && n >= min ? { uuid: p.uuid, links: n } : null;
    }, ms, 3_000);
  } catch (err) {
    throw new Error(`${err.message.split(':')[0]}; last seen: ${seen}`);
  }
}

// --- the server-side check of step 7 (server-link-language's room API) ------------------------

function wireLinkHash({ data, author, timestamp }) {
  const canonical = JSON.stringify({ source: data.source, predicate: data.predicate ?? null, target: data.target, author, timestamp });
  return createHash('sha256').update(canonical, 'utf8').digest('hex');
}
async function roomAuth(did, sign) {
  const refusals = [];
  for (const server of LINK_SERVERS) {
    try {
      const r1 = await fetch(`${server}/rooms/${ROOM}/auth`, { method: 'POST', headers: { 'content-type': 'application/json' }, body: JSON.stringify({ did }) });
      const { challenge } = await r1.json();
      if (!challenge) { refusals.push(`${server}: no challenge (${r1.status})`); continue; }
      const signature = await sign(challenge);
      const r2 = await fetch(`${server}/rooms/${ROOM}/auth`, { method: 'POST', headers: { 'content-type': 'application/json' }, body: JSON.stringify({ did, challenge, signature }) });
      if (!r2.ok) { refusals.push(`${server}: auth ${r2.status}`); continue; }
      return { server, token: (await r2.json()).token };
    } catch (err) {
      refusals.push(`${server}: ${err.message}`);
    }
  }
  throw new Error(`no link server let ${did.slice(0, 24)}… into room ${ROOM}: ${refusals.join('; ')}`);
}
async function onServer(auth, hash, ms = 90_000) {
  const end = Date.now() + ms;
  let since = 0, head = null;
  while (Date.now() < end) {
    const res = await fetch(`${auth.server}/rooms/${ROOM}/sync?since=${since}`, { headers: { authorization: `Bearer ${auth.token}` } });
    const body = await res.json();
    const hit = (body.entries ?? []).find((x) => (x.added ?? []).includes(hash));
    if (hit) return hit.sequence;
    head = body.sequence;
    if (body.next == null) await new Promise((r) => setTimeout(r, 3_000));
    else since = body.next;
  }
  throw new Error(`link hash not in ${auth.server}'s room log after ${ms} ms (head ${head})`);
}

// --- the run ----------------------------------------------------------------------------------

const steps = [];
const state = {};
/** Runs one step: PASS with its detail, FAIL with the error, BLOCKED when `needs` failed. */
async function step(id, name, needs, fn) {
  const missing = needs.filter((n) => steps.find((s) => s.id === n)?.result !== 'PASS');
  if (missing.length) {
    steps.push({ id, name, result: 'BLOCKED', ms: 0, detail: `needs ${missing.join(', ')}` });
    console.log(`${id} ${name}: BLOCKED (needs ${missing.join(', ')})`);
    return;
  }
  const t = Date.now();
  consoleErrors.length = 0;
  try {
    const detail = await fn();
    steps.push({ id, name, result: 'PASS', ms: Date.now() - t, detail });
    console.log(`${id} ${name} (${Date.now() - t} ms): PASS ${detail}`);
  } catch (err) {
    const errors = [...new Set(consoleErrors)].slice(-8);
    steps.push({ id, name, result: 'FAIL', ms: Date.now() - t, detail: err.message, consoleErrors: errors });
    console.log(`${id} ${name} (${Date.now() - t} ms): FAIL ${err.message}`);
    for (const line of errors) console.log(`    ${line}`);
  }
}

let browser, server, context, profile;
try {
  await build();
  server = await serve();
  origin = `http://127.0.0.1:${server.address().port}`;
  profile = await mkdtemp(path.join(tmpdir(), 'ad4m-web-reliability-profile-'));
  context = await chromium.launchPersistentContext(profile, { executablePath: chromiumPath(), headless: process.env.E2E_HEADED !== '1' });
  await corsForStores(context);
  console.log(`chromium ${context.browser()?.version() ?? ''}; ${NH}; serving ${out} at ${origin}`);
  let tab1, tab2;

  await step('1', 'fresh start', [], async () => {
    tab1 = await openPage(context, 'tab1');
    if (!(await e(tab1, () => globalThis.crossOriginIsolated))) throw new Error('tab 1 is not cross-origin isolated');
    await startTab(tab1);
    await lead(tab1);
    const storage = await call(tab1, 'storage.status');
    if (storage.backend !== 'opfs') throw new Error(`backend ${storage.backend}`);
    const { did } = await rpc(tab1, 'agent.generate', { passphrase: PASS }, 120_000);
    state.did = did;
    await call(tab1, 'files.flush');
    return `leader, opfs, ${did.slice(0, 24)}…`;
  });

  await step('2', 'join staging neighbourhood', ['1'], async () => {
    const t = Date.now();
    const handle = await rpc(tab1, 'neighbourhood.join', { url: NH }, 240_000);
    const p = await waitFor('the joined perspective', () => nhPerspective(tab1), 30_000);
    state.uuid = p.uuid;
    return `answered in ${Date.now() - t} ms, perspective ${p.uuid} (${p.state}), link language ${handle?.neighbourhood?.data?.linkLanguage ?? handle?.neighbourhood?.linkLanguage ?? '?'}`;
  });

  await step('3', 'wait for sync', ['2'], async () => {
    const s = await synced(tab1);
    // SYNCED means the history is in: the count must not grow once the state says so.
    await new Promise((r) => setTimeout(r, 20_000));
    const later = await linkCount(tab1, s.uuid);
    state.links = Math.max(s.links, later);
    if (later > s.links) throw new Error(`SYNCED at ${s.links} links, ${later} links 20 s later: SYNCED came before the history was in`);
    await call(tab1, 'files.flush');
    return `SYNCED, ${s.links} links`;
  });

  for (let i = 1; i <= 3; i++) {
    await step(`4.${i}`, `reload ${i}/3`, i === 1 ? ['3'] : ['3', `4.${i - 1}`], async () => {
      const t = Date.now();
      await tab1.reload();
      await ready(tab1);
      await startTab(tab1);
      await lead(tab1);
      const booted = Date.now() - t;
      const status = await rpc(tab1, 'agent.status');
      if (status.did !== state.did) throw new Error(`did ${status.did}, want ${state.did}`);
      if (!status.isInitialized || status.isUnlocked) throw new Error(`status after reload ${JSON.stringify(status)}`);
      await unlock(tab1);
      const storage = await call(tab1, 'storage.status');
      if (storage.backend !== 'opfs') throw new Error(`backend ${storage.backend} after reload`);
      const s = await synced(tab1, state.links);
      if (s.uuid !== state.uuid) throw new Error(`perspective ${s.uuid}, want ${state.uuid}`);
      state.links = s.links;
      await call(tab1, 'files.flush');
      return `boot ${booted} ms, SYNCED again after ${Date.now() - t} ms, ${s.links} links`;
    });
  }

  await step('5', 'second tab', ['1', '3'], async () => {
    tab2 = await openPage(context, 'tab2');
    await startTab(tab2);
    await new Promise((r) => setTimeout(r, 1_000));
    const role = await e(tab2, () => globalThis.e2e.role());
    if (role !== 'follower') throw new Error(`tab 2 is ${role}, want follower`);
    const status = await rpc(tab2, 'agent.status');
    if (status.did !== state.did) throw new Error(`relay did ${status.did}`);
    // The same call on the leader beside it: tells a dead relay from a busy Worker.
    const timed = (page) => { const t = Date.now(); return rpc(page, 'perspective.all', {}, 60_000).then(() => `${Date.now() - t} ms`, (err) => err.message); };
    const [viaLeader, viaRelay] = await Promise.all([timed(tab1), timed(tab2)]);
    if (/timed out/.test(viaRelay)) throw new Error(`perspective.all via the relay: ${viaRelay}; on the leader: ${viaLeader}`);
    const p = await nhPerspective(tab2);
    if (!p) throw new Error('tab 2 does not see the neighbourhood perspective');
    const n = await linkCount(tab2, p.uuid);
    if (n < state.links) throw new Error(`tab 2 sees ${n} links, tab 1 had ${state.links}`);
    return `follower; relay answers: same DID, ${p.state}, ${n} links`;
  });

  let blocked;
  await step('6', 'freeze first tab: second takes over', ['5'], async () => {
    // The leader's status must be on the second socket too: unlock state after takeover.
    if (await e(tab1, () => globalThis.e2e.armBlock()) !== 'armed') throw new Error('tab 1 could not arm its block');
    blocked = e(tab1, (s) => globalThis.e2e.block(s), 300).then((r) => r, (err) => `evaluate failed: ${err.message}`);
    const frozen = await Promise.race([
      e(tab1, () => 'answered').then(() => 'answered', () => 'answered'),
      new Promise((r) => setTimeout(() => r('frozen'), 2_000)),
    ]);
    if (frozen !== 'frozen') throw new Error('tab 1 still ran JavaScript after block()');
    const t = Date.now();
    await waitFor('tab 2 leads', () => e(tab2, () => globalThis.e2e.role() === 'leader'), 60_000);
    await Promise.race([e(tab2, () => globalThis.e2e.leading()), rejectAfter(60_000, 'leading')]);
    const status = await waitFor('agent.status on the new leader', () => rpc(tab2, 'agent.status', {}, 5_000), 30_000);
    const usable = Date.now() - t;
    // Production knobs: takeover after 6 s of silence; plus a Worker boot. 15 s is the budget.
    if (usable > TAKEOVER_BUDGET_MS) throw new Error(`tab 2 usable only after ${usable} ms (budget ${TAKEOVER_BUDGET_MS})`);
    if (status.did !== state.did) throw new Error(`did ${status.did}`);
    if (!status.isUnlocked) await unlock(tab2);
    const storage = await call(tab2, 'storage.status');
    if (storage.backend !== 'opfs') throw new Error(`new leader backend ${storage.backend}`);
    const s = await synced(tab2, state.links);
    state.links = s.links;
    return `tab 2 leader + usable in ${usable} ms, SYNCED after ${Date.now() - t} ms, ${s.links} links`;
  });

  await step('7', 'add a link', ['5'], async () => {
    if (!(await e(tab2, () => globalThis.e2e.role() === 'leader'))) throw new Error('tab 2 never became leader (step 6)');
    // Step 6 may have failed on its budget before it unlocked.
    if (!(await rpc(tab2, 'agent.status')).isUnlocked) await unlock(tab2);
    const target = `literal://string:reliability-${Date.now()}`;
    const added = await rpc(tab2, 'perspective.addLink', {
      uuid: state.uuid,
      link: { source: 'ad4m://reliability-e2e', predicate: 'ad4m://reliability-e2e/probe', target },
      status: 'shared',
    }, 60_000);
    if (!added?.author) throw new Error(`addLink answered ${JSON.stringify(added)}`);
    const local = await rpc(tab2, 'perspective.queryLinks', { uuid: state.uuid, query: { source: 'ad4m://reliability-e2e' } });
    if (!local.some((l) => l.data.target === target)) throw new Error('the link is not in the perspective');
    const sign = async (message) => (await rpc(tab2, 'agent.sign', { message }))?.signature;
    // The server and room the executor itself talks to come first.
    const [wire] = [...roomsSeen].sort((a, b) => b[1] - a[1])[0]?.[0]?.split(' ') ?? [];
    ROOM ??= [...roomsSeen].sort((a, b) => b[1] - a[1])[0]?.[0]?.split(' ')[1];
    if (wire && !process.env.RELIABILITY_LINK_SERVERS) LINK_SERVERS.sort((a, b) => (b === wire) - (a === wire));
    if (!ROOM) throw new Error('no link-server room seen on the wire; set RELIABILITY_ROOM');
    console.log(`  rooms seen: ${JSON.stringify([...roomsSeen])}`);
    const auth = await roomAuth(state.did, sign);
    const sequence = await onServer(auth, wireLinkHash(added));
    // (The 'staging' neighbourhood's room lives on link.ad4m.dev: see the rooms seen.)
    // End the freeze: tab 1 drains into a follower and must read the new link through tab 2.
    await e(tab2, () => globalThis.e2e.releaseBlock());
    if (await blocked !== 'unblocked') throw new Error(`tab 1's block: ${await blocked}`);
    await waitFor('tab 1 back as follower', async () => (await e(tab1, () => globalThis.e2e.role())) === 'follower', 30_000);
    const back = await waitFor('tab 1 sees the link', async () =>
      (await rpc(tab1, 'perspective.queryLinks', { uuid: state.uuid, query: { source: 'ad4m://reliability-e2e' } }))
        .some((l) => l.data.target === target), 30_000);
    return `room ${ROOM}: in the perspective, in ${auth.server}'s room log at sequence ${sequence}, tab 1 reads it back: ${back}`;
  });
  // Never leave tab 1 spinning.
  if (tab2 && blocked) await e(tab2, () => globalThis.e2e.releaseBlock()).catch(() => {});
} catch (err) {
  console.log(`harness error: ${err.stack ?? err.message}`);
  steps.push({ id: '-', name: 'harness', result: 'FAIL', ms: 0, detail: err.message });
} finally {
  await context?.close().catch(() => {});
  server?.close();
  for (const dir of [out, profile]) if (dir) await rm(dir, { recursive: true, force: true });
}

console.log('\n| step | what | result | time | detail |\n|---|---|---|---|---|');
for (const s of steps) console.log(`| ${s.id} | ${s.name} | ${s.result} | ${(s.ms / 1000).toFixed(1)} s | ${s.detail.replace(/\|/g, '\\|').slice(0, 200)} |`);
if (process.env.RELIABILITY_REPORT) await writeFile(process.env.RELIABILITY_REPORT, JSON.stringify({ nh: NH, steps }, null, 2));
process.exit(steps.length && steps.every((s) => s.result === 'PASS') ? 0 : 1);
