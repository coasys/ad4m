// The web executor in a real browser (phase A5): headless Chromium through playwright-core,
// the browser build served from a local static server. One line per case; exit 0 when all
// pass (a skipped case does not fail the run).
//
//   bash scripts/web-executor/e2e.sh          # builds, installs the runner's deps, runs this
//
// Direct run (after `build.sh web`, `cd link-server && npm ci && npm run build`, and the
// server-link-language deps): node tests/web-executor/e2e/run.mjs
//   E2E_DEPS     dir with node_modules/playwright-core (default ~/.cache/ad4m-web-e2e)
//   CHROMIUM     the browser binary (default: playwright's own, else chromium on the PATH)
//   E2E_ONLY     a substring: run only the cases whose name has it
//   E2E_HEADED=1 show the browser
//   E2E_CORE_LOG the core's log level in the Worker (default error)
//   E2E_VERBOSE=1 print every console message of the pages and their Workers
//
// Cases:
//   1. reload: agent + links, flush, reload, unlock: same DID, the links, backend `opfs`.
//   2. two tabs: tab 2 follows and writes through tab 1; tab 1 closes; tab 2 leads, its
//      storage reopens on OPFS (not the "held" memory fallback) and the data is there.
//   3. a second browser context (a second user): its own executor and agent.
//   4. two contexts join one neighbourhood through a local link-server
//      (server-link-language) and see each other's links. Chromium has no
//      `CompressionStream('brotli')`, which the language's commit format needs: the Worker's
//      Wasm brotli shim (web-executor/js/brotli-shim.ts) provides it.
//   5. a mesh call between two contexts over the same link-server neighbourhood: offers,
//      answers and ICE trickle over telepresence, `iceTransportPolicy: 'relay'` on both, and
//      a local node-turn server (an E2E_DEPS dep): the pair is 'connected' only when media
//      crosses the TURN allocation (`transportOf` answers 'relay'), remote video lands on a
//      tile each side. E2E_SCREENSHOTS saves both pages.
//   6. ADAM Connect, "Run ADAM in this browser": a minimal Connect app (connect-page.ts); the
//      user picks the option, creates the agent, reloads, unlocks: same DID, through the client
//      Connect hands out. Needs connect/'s deps (`pnpm install` at the root); else SKIP.
//      E2E_SCREENSHOTS=<dir> saves screenshots of the option, the create and unlock views and
//      the settings view there.
//   7. Connect's default source: the executor package tarball (routed in place of the npm
//      registry), digest-checked against the digests baked into this Connect build, the Worker
//      and its Wasm from blob: URLs: it boots and creates an agent.
//   8. a cross-origin assetBaseUrl (a second server, CORS): the same, from that origin.
//   9. a cross-origin worker.js that does not match the baked digest: refused, no Worker.
//  10. the package source, a reload in between: the cold boot logs download → untar → verify
//      and misses the asset cache; the warm one hits it (no second fetch) — a cold-vs-warm
//      boot timeline (`[ad4m boot]` lines + `browserprogress` events).
//  11. the AI surface against a local stub OpenAI-compatible server: `ai.addEndpoint` /
//      `addModel` / `addTask`, `ai.prompt` over `/v1/chat/completions`, and a transcription
//      stream fed through the `ai.transcriptionFeed` op answering `transcription-text`.
//  12. Connect's settings AI section in browser mode: "Scan this device" finds the stub on a
//      well-known port (`ai.detectEndpoints`), "Use" registers the endpoint and models, and
//      the defaults land in the dialog. E2E_SCREENSHOTS saves the scan and section shots.

import { createRequire } from 'node:module';
import { createServer } from 'node:http';
import { copyFile, mkdtemp, readFile, rm, stat, writeFile } from 'node:fs/promises';
import { existsSync } from 'node:fs';
import { homedir, tmpdir } from 'node:os';
import { execFileSync } from 'node:child_process';
import { createHash, randomBytes } from 'node:crypto';
import { createSocket } from 'node:dgram';
import { mkdir } from 'node:fs/promises';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(here, '../../..');
const fail = (msg) => { throw new Error(msg); };
class Skip extends Error {}
const PASS = 'e2e-passphrase';

// esbuild ships with the link-server's install (as in server-link-bundle.mjs).
const esbuild = createRequire(path.join(root, 'link-server/package.json'))('esbuild');
const depsDir = process.env.E2E_DEPS || path.join(homedir(), '.cache/ad4m-web-e2e');
const { chromium } = createRequire(path.join(depsDir, 'package.json'))('playwright-core');

function chromiumPath() {
  if (process.env.CHROMIUM) return process.env.CHROMIUM;
  try {
    const own = chromium.executablePath();
    if (own && existsSync(own)) return undefined; // playwright's own build
  } catch { /* not installed */ }
  for (const name of ['chromium', 'chromium-browser', 'google-chrome']) {
    try { return execFileSync('which', [name], { encoding: 'utf8' }).trim(); } catch { /* next */ }
  }
  fail('no Chromium: set CHROMIUM or run `npx playwright install chromium`');
}

// --- build + serve ------------------------------------------------------------------------

const out = await mkdtemp(path.join(tmpdir(), 'ad4m-web-e2e-'));
async function build() {
  const glue = path.join(root, 'web-executor/pkg/web');
  if (!existsSync(path.join(glue, 'web_executor_bg.wasm'))) {
    fail('web-executor/pkg/web missing: bash scripts/web-executor/build.sh web');
  }
  const common = { bundle: true, format: 'esm', platform: 'browser', target: 'es2022', logLevel: 'warning' };
  await esbuild.build({ ...common, entryPoints: [path.join(here, 'page.ts')], outfile: path.join(out, 'page.js') });
  // The Worker: browser-worker.ts and the glue. The glue finds its Wasm at
  // `new URL('web_executor_bg.wasm', import.meta.url)`: next to worker.js.
  await esbuild.build({
    ...common,
    entryPoints: [path.join(root, 'web-executor/js/browser-worker.ts')],
    outfile: path.join(out, 'worker.js'),
  });
  // The HWC bridge (opt-in boot config `holochain`): the main Worker imports
  // hwc-conductor.js lazily on the first holochain* host call — worker.js
  // carries none of it — and the conductor spawns the ribosome worker for
  // holochain-based languages. Both resolve beside worker.js.
  await esbuild.build({
    ...common,
    entryPoints: [path.join(root, 'web-executor/js/hwc/conductor.ts')],
    outfile: path.join(out, 'hwc-conductor.js'),
  });
  await esbuild.build({
    ...common,
    entryPoints: [path.join(root, 'web-executor/js/hwc/ribosome-worker.ts')],
    outfile: path.join(out, 'ribosome-worker.js'),
  });
  await copyFile(path.join(glue, 'web_executor_bg.wasm'), path.join(out, 'web_executor_bg.wasm'));
  // The brotli shim's Wasm: brotli-wasm's web glue fetches it next to the Worker's script.
  await copyFile(path.join(root, 'web-executor/js/node_modules/brotli-wasm/pkg.web/brotli_wasm_bg.wasm'),
    path.join(out, 'brotli_wasm_bg.wasm'));
  await copyFile(path.join(root, 'web-executor/js/ad4m-host-shim.mjs'), path.join(out, 'ad4m-host-shim.mjs'));
  // The mainnet bootstrap seed: Connect fetches this same-origin at boot (W0).
  await copyFile(path.join(root, 'rust-executor/src/mainnet_seed.json'), path.join(out, 'mainnet_seed.json'));
  // The Connect app (case 5), when connect/'s deps are installed. `@coasys/ad4m-executor/browser`
  // is the web executor's page side (connect/scripts/webExecutorPlugin.js does the same).
  if (existsSync(path.join(root, 'connect/node_modules/lit'))) {
    await esbuild.build({
      ...common,
      entryPoints: [path.join(here, 'connect-page.ts')],
      outfile: path.join(out, 'connect.js'),
      tsconfig: path.join(root, 'connect/tsconfig.json'),
      plugins: [{
        name: 'ad4m-executor-browser',
        setup(b) {
          b.onResolve({ filter: /^@coasys\/ad4m-executor\/browser$/ }, () => ({ path: path.join(root, 'web-executor/js/browser.ts') }));
        },
      }],
    });
    // Connect as the publish job builds it: the executor files' digests baked in
    // (AD4M_EXECUTOR_DIGESTS), and the package tarball those files make.
    const digests = {};
    for (const name of EXECUTOR_FILES) {
      digests[name] = `sha512-${createHash('sha512').update(await readFile(path.join(out, name))).digest('base64')}`;
    }
    await esbuild.build({
      ...common,
      entryPoints: [path.join(here, 'connect-page.ts')],
      outfile: path.join(out, 'connect-pinned.js'),
      tsconfig: path.join(root, 'connect/tsconfig.json'),
      define: { AD4M_EXECUTOR_DIGESTS: JSON.stringify(digests) },
      plugins: [{
        name: 'ad4m-executor-browser',
        setup(b) {
          b.onResolve({ filter: /^@coasys\/ad4m-executor\/browser$/ }, () => ({ path: path.join(root, 'web-executor/js/browser.ts') }));
        },
      }],
    });
    const pkg = path.join(out, 'pkg');
    await mkdir(path.join(pkg, 'package/dist'), { recursive: true });
    await writeFile(path.join(pkg, 'package/package.json'), '{"name": "@coasys/ad4m-executor"}\n');
    for (const name of EXECUTOR_FILES) await copyFile(path.join(out, name), path.join(pkg, 'package/dist', name));
    execFileSync('tar', ['--format=pax', '-czf', path.join(out, 'executor.tgz'), '-C', pkg, 'package']);
    await writeFile(path.join(out, 'connect-pinned.html'),
      '<!doctype html><meta charset="utf-8"><title>loading</title><body style="background:#0b0d24;min-height:100vh"><script type="module" src="./connect-pinned.js"></script></body>\n');
    await writeFile(path.join(out, 'connect.html'),
      '<!doctype html><meta charset="utf-8"><title>loading</title><body style="background:#0b0d24;min-height:100vh"><script type="module" src="./connect.js"></script></body>\n');
  }
  await writeFile(path.join(out, 'index.html'),
    '<!doctype html><meta charset="utf-8"><title>loading</title><script type="module" src="./page.js"></script>\n');
}

const EXECUTOR_FILES = ['worker.js', 'web_executor_bg.wasm', 'brotli_wasm_bg.wasm', 'ad4m-host-shim.mjs', 'mainnet_seed.json', 'hwc-conductor.js', 'ribosome-worker.js'];

const TYPES = { '.html': 'text/html', '.js': 'text/javascript', '.mjs': 'text/javascript', '.wasm': 'application/wasm' };
// `?coi=1` asks for a cross-origin-isolated document (SharedArrayBuffer, for the blocked
// leader's release flag). Same-origin subresources load under it unchanged.
const COI_HEADERS = {
  'cross-origin-opener-policy': 'same-origin',
  'cross-origin-embedder-policy': 'require-corp',
};
function serve(headers = {}) {
  const server = createServer(async (req, res) => {
    const url = new URL(req.url, 'http://x');
    const file = path.join(out, path.normalize(decodeURIComponent(url.pathname)));
    if (!file.startsWith(out)) { res.writeHead(403).end(); return; }
    try {
      const target = (await stat(file)).isDirectory() ? path.join(file, 'index.html') : file;
      const body = await readFile(target);
      const coi = url.searchParams.has('coi') ? COI_HEADERS : {};
      res.writeHead(200, { ...headers, ...coi, 'content-type': TYPES[path.extname(target)] ?? 'application/octet-stream', 'cache-control': 'no-store' });
      res.end(body);
    } catch {
      res.writeHead(404).end();
    }
  });
  return new Promise((resolve) => server.listen(0, '127.0.0.1', () => resolve(server)));
}

// --- stub OpenAI-compatible server ----------------------------------------------------------
// What the AI case needs: an OpenAI-shaped endpoint the Worker's reqwest (fetch) can reach —
// `/v1/chat/completions` for `ai.prompt`, `/v1/audio/transcriptions` for the utterance feed,
// `/v1/models` for the endpoint scan. CORS-open like a local Ollama (OLLAMA_ORIGINS=*).
// `ports` (default just any free port): tried in order first — `ai.detectEndpoints` only
// probes the well-known local ports, so the scan case binds one of them — then any.
function listenOn(server, ports = []) {
  return new Promise((resolve, reject) => {
    const candidates = [...ports, 0];
    const attempt = (i) => {
      const onError = (err) => (i + 1 < candidates.length ? attempt(i + 1) : reject(err));
      server.once('error', onError);
      server.listen(candidates[i], '127.0.0.1', () => {
        server.removeListener('error', onError);
        resolve(server);
      });
    };
    attempt(0);
  });
}

function serveOpenAiStub(ports = []) {
  const requests = [];
  const server = createServer((req, res) => {
    const cors = {
      'access-control-allow-origin': '*',
      'access-control-allow-headers': '*',
      'access-control-allow-methods': '*',
    };
    const url = new URL(req.url, 'http://x');
    const chunks = [];
    req.on('data', (c) => chunks.push(c));
    req.on('end', () => {
      const body = Buffer.concat(chunks);
      if (req.method === 'OPTIONS') { res.writeHead(204, cors).end(); return; }
      requests.push(`${req.method} ${url.pathname}`);
      const json = (payload) => res.writeHead(200, { ...cors, 'content-type': 'application/json' }).end(JSON.stringify(payload));
      if (url.pathname === '/v1/models') {
        json({ object: 'list', data: [{ id: 'stub-llm', object: 'model' }, { id: 'stub-whisper', object: 'model' }] });
      } else if (url.pathname === '/v1/chat/completions') {
        let stream = false;
        try { stream = JSON.parse(body.toString()).stream === true; } catch { /* not JSON */ }
        if (stream) {
          // The interpretation/session paths stream; `ai.prompt` does not, but answer both.
          res.writeHead(200, { ...cors, 'content-type': 'text/event-stream' }).end(
            'data: {"choices":[{"delta":{"role":"assistant","content":"stub LLM reply"}}]}\n\n' +
            'data: {"choices":[{"delta":{},"finish_reason":"stop"}]}\n\n' +
            'data: [DONE]\n\n');
        } else {
          json({ id: 'chatcmpl-1', object: 'chat.completion', created: 0, model: 'stub-llm',
            choices: [{ index: 0, message: { role: 'assistant', content: 'stub LLM reply' }, finish_reason: 'stop' }],
            usage: { prompt_tokens: 1, completion_tokens: 1, total_tokens: 2 } });
        }
      } else if (url.pathname === '/v1/audio/transcriptions') {
        json({ text: 'stub transcript of the utterance' });
      } else {
        res.writeHead(404, cors).end();
      }
    });
  });
  return listenOn(server, ports).then(() => ({ server, requests }));
}

// A listening HTTP server that answers no CORS headers, like an Ollama without
// OLLAMA_ORIGINS: the scan's reads fail, its `no-cors` probe answers opaque — the
// probe reports BLOCKED ("listening, but this site may not read it"), not refused.
function serveUncorsed(ports = []) {
  const server = createServer((req, res) => {
    res.writeHead(404).end();
  });
  return listenOn(server, ports);
}

// --- browser helpers ----------------------------------------------------------------------

let browser, server, origin, crossServer, crossOrigin;
const userDirs = [];
const launchOptions = () => ({ executablePath: chromiumPath(), headless: process.env.E2E_HEADED !== '1' });

/** A context with a profile on disk, as a normal browser window (not incognito). */
async function diskContext() {
  const dir = await mkdtemp(path.join(tmpdir(), 'ad4m-web-e2e-profile-'));
  userDirs.push(dir);
  return chromium.launchPersistentContext(dir, launchOptions());
}

const logs = [];
async function openPage(context, label, coi = false) {
  const page = await context.newPage();
  page.on('console', (msg) => {
    if (process.env.E2E_VERBOSE === '1') console.log(`  [${label}] ${msg.type()} ${msg.text()}`);
    if (msg.type() === 'error') logs.push(`[${label}] ${msg.text()} ${msg.location()?.url ?? ''}`);
  });
  if (process.env.E2E_VERBOSE === '1') {
    page.on('response', (r) => { if (r.status() >= 400) console.log(`  [${label}] HTTP ${r.status()} ${r.request().method()} ${r.url()}`); });
    page.on('requestfailed', (r) => console.log(`  [${label}] request failed ${r.method()} ${r.url()} ${r.failure()?.errorText}`));
  }
  page.on('pageerror', (err) => logs.push(`[${label}] pageerror ${err.message}`));
  await page.goto(`${origin}/?log=${process.env.E2E_CORE_LOG ?? 'error'}${coi ? '&coi=1' : ''}`);
  await page.waitForFunction(() => document.title.endsWith('ready'));
  return page;
}

const e = (page, fn, arg) => page.evaluate(fn, arg);
const RPC_TIMEOUT_MS = 15_000;    // per single RPC/call: guards against a lost reply hanging the run
const CASE_DEADLINE_MS = 120_000; // per case: cap total case time so cleanup always runs
const rejectAfter = (ms, label) => new Promise((_, reject) =>
  setTimeout(() => reject(new Error(`${label} timed out after ${ms} ms`)), ms));
const rpc = (page, type, params = {}) => Promise.race([
  e(page, ([t, p]) => globalThis.e2e.rpc(t, p), [type, params]),
  rejectAfter(RPC_TIMEOUT_MS, `rpc(${type})`),
]);
const call = (page, name, args) => Promise.race([
  e(page, ([n, a]) => globalThis.e2e.call(n, a), [name, args]),
  rejectAfter(RPC_TIMEOUT_MS, `call(${name})`),
]);

async function waitFor(what, check, ms = 30000, every = 200) {
  const end = Date.now() + ms;
  let last;
  while (Date.now() < end) {
    try { const r = await check(); if (r) return r; } catch (err) { last = err; }
    await new Promise((r) => setTimeout(r, every));
  }
  fail(`timed out (${ms} ms) waiting for ${what}${last ? `: ${last.message}` : ''}`);
}

const link = (tag, n) => ({ source: `test://a5/${tag}`, predicate: 'test://a5/p', target: `test://a5/${tag}/${n}` });
const targets = (links) => links.map((l) => l.data.target).sort();
const storageText = (s) => `${s.backend}${s.persistent ? '' : ' (not persistent)'}${s.skipped.length ? `, skipped ${JSON.stringify(s.skipped)}` : ''}`;

// --- cases --------------------------------------------------------------------------------

const cases = [
  ['reload: same DID, links back, backend opfs', async () => {
    const context = await diskContext();
    try {
      const page = await openPage(context, 'reload');
      const first = await e(page, () => globalThis.e2e.single());
      if (first.storage.backend !== 'opfs') fail(`first boot backend ${storageText(first.storage)}`);
      const { did } = await rpc(page, 'agent.generate', { passphrase: PASS });
      const { uuid } = await rpc(page, 'perspective.create', { name: 'a5-reload' });
      for (let i = 0; i < 3; i++) await rpc(page, 'perspective.addLink', { uuid, link: link('reload', i) });
      await call(page, 'files.flush');
      const files = await e(page, () => globalThis.e2e.opfsEntries());
      await page.reload();
      await page.waitForFunction(() => document.title.endsWith('ready'));
      const second = await e(page, () => globalThis.e2e.single());
      if (second.storage.backend !== 'opfs') fail(`after reload backend ${storageText(second.storage)}`);
      const locked = await rpc(page, 'agent.status');
      if (!locked.isInitialized || locked.isUnlocked) fail(`after reload: ${JSON.stringify(locked)}`);
      if (locked.did !== did) fail(`did ${locked.did}, want ${did}`);
      const unlocked = await rpc(page, 'agent.unlock', { passphrase: PASS, holochain: false });
      if (!unlocked.isUnlocked) fail(`unlock: ${JSON.stringify(unlocked)}`);
      const all = await rpc(page, 'perspective.all');
      if (!all.some((p) => p.uuid === uuid)) fail(`perspective gone: ${JSON.stringify(all.map((p) => p.uuid))}`);
      const links = await rpc(page, 'perspective.queryLinks', { uuid, query: { source: 'test://a5/reload' } });
      if (links.length !== 3) fail(`${links.length} links after reload`);
      if (links.some((l) => l.author !== did)) fail('a link lost its author');
      const persisted = await e(page, () => globalThis.e2e.persisted());
      return `did ${did.slice(0, 22)}…, 3 links back, backend ${storageText(second.storage)}, ` +
        `navigator.storage.persisted() ${persisted}, OPFS entries before reload: ${files.length} (${files.slice(0, 4).join(' ')}${files.length > 4 ? ' …' : ''})`;
    } finally {
      await context.close();
    }
  }],

  ['early peek answers before boot; restore reads the store under the storage lock', async () => {
    const context = await diskContext();
    try {
      const page = await openPage(context, 'peek');
      const AGENT = '/ad4m-web/ad4m/agent.json';
      // A previous owner still holds the storage lock: this tab's Worker boots up to it.
      await e(page, () => globalThis.e2e.holdStorageLock());
      await page.evaluate(([p]) => globalThis.e2e.putStoredFile(p, JSON.stringify({ did: 'did:key:zBeforeFlush', didDocument: '', signingKeyId: '', keystore: '' })), [AGENT]);
      // As Connect does: `startTabExecutor`, then `agent.peek` at once, in one task, before the
      // Web Lock grant lands. The peek must reach this tab's booting Worker once it exists,
      // not the relay that waits for a leader until boot ends.
      const peek = await page.evaluate(() => {
        globalThis.e2e.startTab();
        return Promise.race([
          globalThis.e2e.call('agent.peek'),
          new Promise((_, reject) => setTimeout(() => reject(new Error('agent.peek waited for boot')), 10000)),
        ]);
      });
      if (peek.did !== 'did:key:zBeforeFlush') fail(`early peek ${JSON.stringify(peek)}`);
      const role = await e(page, () => globalThis.e2e.role());
      if (role !== 'follower') fail(`the tab is ${role} while the storage lock is held`);
      // The old owner's last flush lands, then it lets go: the restore must see that write.
      await page.evaluate(([p]) => globalThis.e2e.putStoredFile(p, JSON.stringify({ did: 'did:key:zAfterFlush', didDocument: '', signingKeyId: '', keystore: '' })), [AGENT]);
      await e(page, () => globalThis.e2e.releaseStorageLock());
      await e(page, () => globalThis.e2e.leading());
      const live = await call(page, 'agent.peek');
      if (live.did !== 'did:key:zAfterFlush') fail(`restored ${JSON.stringify(live)}, want the post-lock image`);
      return `peek answered with the lock held (${peek.did}); restore read the store after the lock (${live.did})`;
    } finally {
      await context.close();
    }
  }],

  ['two tabs: follower writes through leader, takes over on close', async () => {
    const context = await diskContext();
    try {
      const tab1 = await openPage(context, 'tab1');
      await e(tab1, () => globalThis.e2e.startTab());
      if (await e(tab1, () => globalThis.e2e.leading()) !== 'leader') fail('tab 1 does not lead');
      const s1 = await call(tab1, 'storage.status');
      if (s1.backend !== 'opfs') fail(`leader backend ${storageText(s1)}`);
      const tab2 = await openPage(context, 'tab2');
      await e(tab2, () => globalThis.e2e.startTab());
      await new Promise((r) => setTimeout(r, 300));
      const role2 = await e(tab2, () => globalThis.e2e.role());
      if (role2 !== 'follower') fail(`tab 2 is ${role2}`);
      // Tab 2's calls run in tab 1's Worker.
      const { did } = await rpc(tab2, 'agent.generate', { passphrase: PASS });
      const { uuid } = await rpc(tab2, 'perspective.create', { name: 'a5-tabs' });
      for (let i = 0; i < 3; i++) await rpc(tab2, 'perspective.addLink', { uuid, link: link('tabs', i) });
      const seenByLeader = await rpc(tab1, 'perspective.queryLinks', { uuid, query: { source: 'test://a5/tabs' } });
      if (seenByLeader.length !== 3) fail(`leader sees ${seenByLeader.length} links`);
      await call(tab2, 'files.flush');
      // Write after the explicit flush: this link must survive via the planned-stop flush on tab1.close.
      await rpc(tab2, 'perspective.addLink', { uuid, link: link('tabs', 3) });
      // A planned close: pagehide → tab.close() → the Worker flushes and ends, the locks go.
      const closedAt = Date.now();
      await tab1.close({ runBeforeUnload: true });
      await waitFor('tab 2 leads', () => e(tab2, () => globalThis.e2e.role() === 'leader'), 30000);
      await e(tab2, () => globalThis.e2e.leading());
      const tookOver = Date.now() - closedAt;
      const s2 = await call(tab2, 'storage.status');
      if (s2.backend !== 'opfs') fail(`new leader backend ${storageText(s2)}`);
      if (s2.skipped.some(([, reason]) => /held/.test(reason))) fail(`held fallback: ${storageText(s2)}`);
      // The new Worker booted from storage: the agent is back locked.
      const status = await waitFor('agent status on new leader', () => rpc(tab2, 'agent.status'), 10000);
      if (status.did !== did) fail(`did ${status.did}, want ${did}`);
      if (status.isUnlocked) fail('agent unlocked without a passphrase after the handover');
      await rpc(tab2, 'agent.unlock', { passphrase: PASS, holochain: false });
      const links = await rpc(tab2, 'perspective.queryLinks', { uuid, query: { source: 'test://a5/tabs' } });
      if (links.length !== 4) fail(`${links.length} links after the handover (want 4, incl. post-flush write)`);
      const got = targets(links);
      const wantTargets = [0, 1, 2, 3].map((n) => `test://a5/tabs/${n}`).sort();
      if (JSON.stringify(got) !== JSON.stringify(wantTargets))
        fail(`link targets ${JSON.stringify(got)}, want ${JSON.stringify(wantTargets)}`);
      return `follower wrote 3 links via leader; handover ${tookOver} ms; new leader backend ${storageText(s2)}; same DID, 4 links (incl. post-flush write) intact, targets verified`;
    } finally {
      await context.close();
    }
  }],

  ['storage lock is never stolen: a boot that cannot get it fails, it does not run beside the holder', async () => {
    const context = await diskContext();
    try {
      const page = await openPage(context, 'no-steal');
      // A previous owner that never lets go (a Worker that cannot run its stepdown).
      await e(page, () => globalThis.e2e.holdStorageLock());
      const startedAt = Date.now();
      const refused = await e(page, () => globalThis.e2e.trySingle());
      const waited = Date.now() - startedAt;
      if (refused.ok) fail(`booted without the storage lock: ${storageText(refused.storage)}`);
      if (!/still held by a previous Worker/.test(refused.error)) fail(`error: ${refused.error}`);
      if (waited < 29000) fail(`gave up after ${waited} ms, before the wait`);
      await e(page, () => globalThis.e2e.releaseStorageLock());
      const after = await e(page, () => globalThis.e2e.trySingle());
      if (!after.ok) fail(`after the release: ${after.error}`);
      return `refused after ${waited} ms (${refused.error.slice(0, 70)}…); boots once released`;
    } finally {
      await context.close();
    }
  }],

  ['held OPFS: the boot waits for the handles, then fails loudly; never a memory database', async () => {
    const context = await diskContext();
    try {
      const page = await openPage(context, 'held-opfs');
      const first = await e(page, () => globalThis.e2e.single());
      if (first.storage.backend !== 'opfs') fail(`first boot backend ${storageText(first.storage)}`);
      await rpc(page, 'agent.generate', { passphrase: PASS });
      await call(page, 'files.flush');
      await e(page, () => globalThis.e2e.stopSingle());
      // Another Worker still holds the pool (a previous executor that has not ended yet).
      const held = await e(page, () => globalThis.e2e.holdOpfs());
      if (!(held > 0)) fail(`held ${held} OPFS handles`);
      const startedAt = Date.now();
      const refused = await e(page, () => globalThis.e2e.trySingle());
      const waited = Date.now() - startedAt;
      if (refused.ok) fail(`booted beside a held pool: ${storageText(refused.storage)}`);
      if (!/held by another Worker/.test(refused.error)) fail(`error: ${refused.error}`);
      if (waited < 9000) fail(`failed after ${waited} ms, before the held wait`);
      // Released during the wait: the boot gets the pool.
      const retry = e(page, () => globalThis.e2e.trySingle());
      await new Promise((r) => setTimeout(r, 1500));
      await e(page, () => globalThis.e2e.releaseOpfs());
      const second = await retry;
      if (!second.ok) fail(`after the release: ${second.error}`);
      if (second.storage.backend !== 'opfs') fail(`after the release backend ${storageText(second.storage)}`);
      const status = await rpc(page, 'agent.status');
      if (!status.isInitialized) fail('the agent is gone after the held wait');
      return `held ${held} handles: refused after ${waited} ms (${refused.error.slice(0, 60)}…); released mid-wait: opfs, agent back`;
    } finally {
      await context.close();
    }
  }],

  ['blocked leader: a frozen tab is flagged, stolen and demoted; usable <10 s, data intact', async () => {
    const context = await diskContext();
    try {
      // Fast takeover knobs, so the <10 s usability budget leaves room for the Worker boot.
      const knobs = { pingMs: 300, silentMs: 900, takeoverMs: 2500 };
      const tab1 = await openPage(context, 'frozen-leader', true);   // ?coi=1: the block needs a SharedArrayBuffer
      await e(tab1, (k) => globalThis.e2e.startTab('ad4m-e2e', k), knobs);
      if (await e(tab1, () => globalThis.e2e.leading()) !== 'leader') fail('tab 1 does not lead');
      const { did } = await rpc(tab1, 'agent.generate', { passphrase: PASS });
      const { uuid } = await rpc(tab1, 'perspective.create', { name: 'a5-blocked' });
      await rpc(tab1, 'perspective.addLink', { uuid, link: link('blocked', 0) });
      await call(tab1, 'files.flush');

      // Freeze tab 1's main thread for up to 180 s: a real busy block — the channel gets no
      // delivery, the pongs stop, the leader lock stays held (the bfcached/stuck tab of the
      // bug report). The armed release ends the block early once the takeover landed.
      if (await e(tab1, () => globalThis.e2e.armBlock()) !== 'armed') {
        fail('tab 1 could not arm its block: it is not cross-origin-isolated (?coi=1 missing)');
      }
      // Handled at once (not only at its await below): a failure after this line closes the
      // context in `finally`, and the rejected evaluate must not mask that failure.
      const blocked = e(tab1, (s) => globalThis.e2e.block(s), 180)
        .then((result) => result, (error) => `evaluate failed: ${error.message}`);
      // The freeze is real only if a probe evaluate cannot get through.
      const frozen = await Promise.race([
        e(tab1, () => 'answered').then(() => 'answered', () => 'answered'),
        new Promise((resolve) => setTimeout(() => resolve('frozen'), 2000)),
      ]);
      if (frozen !== 'frozen') fail('tab 1 still ran JavaScript after block()');

      const openedAt = Date.now();
      const tab2 = await openPage(context, 'takeover');
      await e(tab2, (k) => globalThis.e2e.startTab('ad4m-e2e', k), knobs);
      // The silence shows up as `unresponsive` on what the follower knows of its leader...
      await waitFor('leader flagged unresponsive',
        async () => (await e(tab2, () => globalThis.e2e.leader()))?.unresponsive === true, 15000);
      // ...then stepdown (the old Worker quiesces, flushes, ends: its storage lock goes) + the
      // tab-lock steal + the Worker boot: tab 2 leads and answers RPCs.
      await waitFor('tab 2 leads', () => e(tab2, () => globalThis.e2e.role() === 'leader'), 30000);
      await e(tab2, () => globalThis.e2e.leading());
      const status = await rpc(tab2, 'agent.status');
      const usableIn = Date.now() - openedAt;
      if (usableIn >= 10000) fail(`tab 2 usable only after ${usableIn} ms (want <10000)`);
      if (status.did !== did) fail(`did ${status.did}, want ${did}`);
      if (status.isUnlocked) fail('agent unlocked without a passphrase after the takeover');
      const s2 = await call(tab2, 'storage.status');
      if (s2.backend !== 'opfs') fail(`new leader backend ${storageText(s2)}`);
      if (s2.skipped.some(([, reason]) => /held/.test(reason))) fail(`held fallback: ${storageText(s2)}`);
      await rpc(tab2, 'agent.unlock', { passphrase: PASS, holochain: false });
      await rpc(tab2, 'perspective.addLink', { uuid, link: link('blocked', 1) });
      await call(tab2, 'files.flush');

      // End the 180 s block early: tab 1 drains the queued 'stepdown' and 'leader' messages,
      // verifies against the lock table, stops its Worker and joins tab 2 as a follower.
      await e(tab2, () => globalThis.e2e.releaseBlock());
      await waitFor('tab 1 back as follower', async () =>
        (await e(tab1, () => globalThis.e2e.role())) === 'follower' &&
        (await e(tab1, () => globalThis.e2e.leader()))?.id !== null, 30000);
      if (await blocked !== 'unblocked') fail('the block never returned');
      // Through tab 1 — a follower relaying to tab 2's Worker now — the data is intact.
      const links = await rpc(tab1, 'perspective.queryLinks', { uuid, query: { source: 'test://a5/blocked' } });
      if (links.length !== 2) fail(`${links.length} links after the drain (want 2)`);
      return `tab 2 usable in ${usableIn} ms (detect + stepdown + boot), backend ${storageText(s2)}; ` +
        'tab 1 drained to follower; same DID, 2 links read back through its relay';
    } finally {
      await context.close();
    }
  }],

  ['second browser context: its own executor', async () => {
    const ctxA = await browser.newContext();
    const ctxB = await browser.newContext();
    try {
      const a = await openPage(ctxA, 'userA');
      const b = await openPage(ctxB, 'userB');
      const [sa, sb] = await Promise.all([e(a, () => globalThis.e2e.single()), e(b, () => globalThis.e2e.single())]);
      // Same origin, same database name, same lock names: only the context separates them.
      if (sa.storage.backend !== 'opfs' || sb.storage.backend !== 'opfs') {
        fail(`backends ${storageText(sa.storage)} / ${storageText(sb.storage)}`);
      }
      const didA = (await rpc(a, 'agent.generate', { passphrase: 'a' })).did;
      const didB = (await rpc(b, 'agent.generate', { passphrase: 'b' })).did;
      if (didA === didB) fail('one DID for two users');
      const { uuid } = await rpc(a, 'perspective.create', { name: 'only-a' });
      await rpc(a, 'perspective.addLink', { uuid, link: link('ctx', 0) });
      const allB = await rpc(b, 'perspective.all');
      if (allB.some((p) => p.uuid === uuid || p.name === 'only-a')) fail('B sees A\'s perspective');
      return `two DIDs, B sees none of A's perspectives; incognito-style contexts: ${storageText(sa.storage)}, ` +
        `persistent=${sa.persistent}`;
    } finally {
      await ctxA.close();
      await ctxB.close();
    }
  }],

  ['two executor names on one origin: two databases; one name: one', async () => {
    // P2-2: the executor's name derives its Web Lock, IndexedDB and OPFS pool. Before, every
    // name shared the fixed pool ad4m-executor-db, so the second executor fell back to memory.
    const context = await diskContext();
    try {
      const a = await openPage(context, 'name-a');
      const b = await openPage(context, 'name-b');
      const sa = await e(a, () => globalThis.e2e.single('e2e-name-a'));
      const sb = await e(b, () => globalThis.e2e.single('e2e-name-b'));
      if (sa.storage.backend !== 'opfs' || sb.storage.backend !== 'opfs') {
        fail(`backends ${storageText(sa.storage)} / ${storageText(sb.storage)}`);
      }
      const didA = (await rpc(a, 'agent.generate', { passphrase: PASS })).did;
      const statusB = await rpc(b, 'agent.status');
      if (statusB.isInitialized) fail(`name b sees an agent: ${JSON.stringify(statusB)}`);
      const { uuid } = await rpc(a, 'perspective.create', { name: 'only-name-a' });
      await rpc(a, 'perspective.addLink', { uuid, link: link('names', 0) });
      if ((await rpc(b, 'perspective.all')).some((p) => p.uuid === uuid)) fail('name b sees a\'s perspective');
      await call(a, 'files.flush');
      const entries = await e(a, () => globalThis.e2e.opfsEntries());
      const pools = ['ad4m-executor-db-e2e-name-a/', 'ad4m-executor-db-e2e-name-b/'];
      if (!pools.every((d) => entries.includes(d))) fail(`OPFS pools: ${JSON.stringify(entries)}`);
      // The same name in a fresh page, once a's page is gone: a's database.
      await a.close({ runBeforeUnload: true });
      const a2 = await openPage(context, 'name-a-again');
      // The new Worker waits on a's storage lock until a's Worker is gone.
      const sa2 = await e(a2, () => globalThis.e2e.single('e2e-name-a'));
      if (sa2.storage.backend !== 'opfs') fail(`name a again: ${storageText(sa2.storage)}`);
      const again = await rpc(a2, 'agent.status');
      if (again.did !== didA) fail(`same name, did ${again.did}, want ${didA}`);
      await rpc(a2, 'agent.unlock', { passphrase: PASS, holochain: false });
      if (!(await rpc(a2, 'perspective.all')).some((p) => p.uuid === uuid)) fail('same name lost the perspective');
      return `a and b both opfs (${pools.join(', ')}), b has no agent; a reopened: same DID, perspective back (${storageText(sa2.storage)})`;
    } finally {
      await context.close();
    }
  }],

  ['neighbourhood: two contexts sync through a local link-server', async () => {
    if (!existsSync(path.join(root, 'link-server/dist/index.js'))) {
      throw new Skip('link-server/dist missing (cd link-server && npm ci && npm run build)');
    }
    let buildServerLinkBundle, spawnLinkServer;
    try {
      ({ buildServerLinkBundle } = await import('../server-link-bundle.mjs'));
      ({ spawnLinkServer } = await import('../link-server-spawn.mjs'));
    } catch (err) {
      // Skip only on explicit prerequisite failure (missing package); a syntax/runtime error must not hide.
      if (err.code === 'ERR_MODULE_NOT_FOUND' || err.code === 'MODULE_NOT_FOUND' ||
          /Cannot find package/.test(err.message)) {
        throw new Skip(`server-link-language deps missing (${err.message.split('\n')[0]})`);
      }
      throw err;
    }
    const linkServer = await spawnLinkServer();
    const ROOM = { language: 'ad4m-web-e2e-sll-room', roomId: 'e2e-room-1' };
    const ctxA = await browser.newContext();
    const ctxB = await browser.newContext();
    try {
      const built = await buildServerLinkBundle({ serverUrl: linkServer.url, roomId: ROOM.roomId, hostKey: ROOM.language, outDir: out })
        .catch((err) => {
          // Skip only when the known prerequisites (@noble/*, ad4m-ldk) are absent; any other build
          // error is a real failure and must not be silenced.
          if (/Could not resolve "@noble\/|Could not resolve "ad4m-ldk/.test(err.message)) {
            throw new Skip(`server-link-language does not build here (prerequisite missing): ${err.message.split('\n').slice(1, 2).join('')}`);
          }
          throw err;
        });
      const bundleUrl = `${origin}/${path.basename(built.path)}`;
      const a = await openPage(ctxA, 'nhA');
      const b = await openPage(ctxB, 'nhB');
      await e(a, () => globalThis.e2e.single(null));
      await e(b, () => globalThis.e2e.single(null));
      const didA = (await rpc(a, 'agent.generate', { passphrase: 'a' })).did;
      await rpc(b, 'agent.generate', { passphrase: 'b' });
      const synced = (page, uuid) => async () =>
        (await rpc(page, 'perspective.all')).find((p) => p.uuid === uuid && p.state === 'SYNCED');

      const pa = (await rpc(a, 'perspective.create', { name: 'nh-a' })).uuid;
      await call(a, 'linkLanguage.attach', { perspectiveUuid: pa, languageAddress: ROOM.language, creator: true });
      await call(a, 'localLanguage.load', { address: ROOM.language, bundleUrl });
      await waitFor('A synced', synced(a, pa), 30000);

      const pb = (await rpc(b, 'perspective.create', { name: 'nh-b' })).uuid;
      await call(b, 'linkLanguage.attach', { perspectiveUuid: pb, languageAddress: ROOM.language, creator: false });
      await call(b, 'localLanguage.load', { address: ROOM.language, bundleUrl });
      await waitFor('B synced', synced(b, pb), 30000);

      // server-link-language seals each commit batch as brotli, then AES-GCM
      // (src/encryption.ts `sealBatch`): `new CompressionStream('brotli')`. Chromium (158) has
      // no brotli there; the Worker installs a Wasm one (web-executor/js/brotli-shim.ts).
      const brotli = await e(a, () => { try { new CompressionStream('brotli'); return 'native'; } catch { return 'shim'; } });
      console.log(`  (page brotli: ${brotli === 'native' ? 'native' : 'none; the Worker uses the Wasm shim'})`);

      const has = (page, uuid, target) => async () =>
        (await rpc(page, 'perspective.queryLinks', { uuid, query: { source: 'test://a5/nh' } }))
          .find((l) => l.data.target === target);
      const t0 = Date.now();
      await rpc(a, 'perspective.addLink', { uuid: pa, link: link('nh', 'from-a'), status: 'shared' });
      const onB = await waitFor('A→B link', has(b, pb, 'test://a5/nh/from-a'), 60000);
      if (onB.author !== didA) fail(`A's link on B has author ${onB.author}`);
      const aToB = Date.now() - t0;
      const t1 = Date.now();
      await rpc(b, 'perspective.addLink', { uuid: pb, link: link('nh', 'from-b'), status: 'shared' });
      await waitFor('B→A link', has(a, pa, 'test://a5/nh/from-b'), 30000);
      return `A→B ${aToB} ms (includes key grant), B→A ${Date.now() - t1} ms, via ${linkServer.url}`;
    } finally {
      await ctxA.close();
      await ctxB.close();
      await linkServer.close();
    }
  }],

  ['call: a mesh session between two contexts, media forced over a TURN relay', async () => {
    // The Nico↔Josh diagnosis end-to-end: two web executors join one call over
    // telepresence signalling (the link-server), and `iceTransportPolicy:
    // 'relay'` on both means the pair connects only through a real TURN
    // allocation — a local node-turn server, the same role coturn plays in
    // production. `transportOf` answering 'relay' is the proof the call's
    // media crossed it; the tiles on both pages prove frames flowed.
    if (!existsSync(path.join(root, 'link-server/dist/index.js'))) {
      fail('link-server/dist missing (cd link-server && npm ci && npm run build): the TURN case needs it');
    }
    let buildServerLinkBundle, spawnLinkServer, Turn;
    try {
      ({ buildServerLinkBundle } = await import('../server-link-bundle.mjs'));
      ({ spawnLinkServer } = await import('../link-server-spawn.mjs'));
      Turn = createRequire(path.join(depsDir, 'package.json'))('node-turn');
    } catch (err) {
      if (err.code === 'ERR_MODULE_NOT_FOUND' || err.code === 'MODULE_NOT_FOUND' ||
          /Cannot find package|Cannot find module/.test(err.message)) {
        fail(`call prerequisites missing (${err.message.split('\n')[0]}): the TURN case needs them`);
      }
      throw err;
    }
    // A free UDP port on loopback, so parallel CI runs do not collide.
    const TURN_PORT = await new Promise((resolve, reject) => {
      const probe = createSocket('udp4');
      probe.once('error', reject);
      probe.bind(0, '127.0.0.1', () => { const { port } = probe.address(); probe.close(() => resolve(port)); });
    });
    // A per-run credential, never committed: the relay only exists for this test.
    const TURN_USER = `call-e2e-${randomBytes(4).toString('hex')}`;
    const TURN_CREDENTIAL = randomBytes(18).toString('base64url');
    const ROOM = { language: 'ad4m-web-e2e-call-room', roomId: 'e2e-call-room' };
    const shots = process.env.E2E_SCREENSHOTS;
    let turn, linkServer, ctxA, ctxB;
    try {
      // Loopback only: node-turn otherwise listens (and relays) on every interface.
      turn = new Turn({
        authMech: 'long-term',
        credentials: { [TURN_USER]: TURN_CREDENTIAL },
        realm: 'call-e2e',
        listeningIps: ['127.0.0.1'],
        relayIps: ['127.0.0.1'],
        listeningPort: TURN_PORT,
        debugLevel: 'ERROR',
      });
      turn.start();
      linkServer = await spawnLinkServer();
      ctxA = await browser.newContext();
      ctxB = await browser.newContext();
      const built = await buildServerLinkBundle({ serverUrl: linkServer.url, roomId: ROOM.roomId, hostKey: ROOM.language, outDir: out });
      const bundleUrl = `${origin}/${path.basename(built.path)}`;
      // What WE's deploy sets from VITE_ICE_SERVERS: TURN first. A fixed
      // credential here — `secret` minting needs coturn's use-auth-secret,
      // which node-turn does not implement.
      const boot = { iceServers: [{ urls: [`turn:127.0.0.1:${TURN_PORT}`], username: TURN_USER, credential: TURN_CREDENTIAL }] };
      const a = await openPage(ctxA, 'callA');
      const b = await openPage(ctxB, 'callB');
      await e(a, (cfg) => globalThis.e2e.single(null, cfg), boot);
      await e(b, (cfg) => globalThis.e2e.single(null, cfg), boot);
      const didA = (await rpc(a, 'agent.generate', { passphrase: 'a' })).did;
      const didB = (await rpc(b, 'agent.generate', { passphrase: 'b' })).did;

      const synced = (page, uuid) => async () =>
        (await rpc(page, 'perspective.all')).find((p) => p.uuid === uuid && p.state === 'SYNCED');
      const pa = (await rpc(a, 'perspective.create', { name: 'call-a' })).uuid;
      await call(a, 'linkLanguage.attach', { perspectiveUuid: pa, languageAddress: ROOM.language, creator: true });
      await call(a, 'localLanguage.load', { address: ROOM.language, bundleUrl });
      await waitFor('A synced', synced(a, pa), 30000);
      const pb = (await rpc(b, 'perspective.create', { name: 'call-b' })).uuid;
      await call(b, 'linkLanguage.attach', { perspectiveUuid: pb, languageAddress: ROOM.language, creator: false });
      await call(b, 'localLanguage.load', { address: ROOM.language, bundleUrl });
      await waitFor('B synced', synced(b, pb), 30000);
      const nhUrl = (await rpc(a, 'perspective.all')).find((p) => p.uuid === pa)?.sharedUrl;
      if (!nhUrl) fail('the synced perspective has no sharedUrl');

      // Relay only: no host or srflx pair can connect, so the pair either
      // reaches 'connected' through the TURN allocation or not at all.
      await e(a, () => globalThis.e2e.forceIcePolicy('relay'));
      await e(b, () => globalThis.e2e.forceIcePolicy('relay'));
      const joinA = await e(a, (o) => globalThis.e2e.callJoin(o), { perspectiveUuid: pa, callId: 'call-e2e', neighbourhoodUrl: nhUrl });
      const joinB = await e(b, (o) => globalThis.e2e.callJoin(o), { perspectiveUuid: pb, callId: 'call-e2e', neighbourhoodUrl: nhUrl });
      if (!joinA.sfuIceServers) fail(`A got no ICE servers from sfu.getConfig: ${JSON.stringify(joinA)}`);
      if (!joinB.sfuIceServers) fail(`B got no ICE servers from sfu.getConfig: ${JSON.stringify(joinB)}`);

      const relayed = (page) => async () => {
        const s = await e(page, () => globalThis.e2e.callStatus());
        return s.participants?.length === 1 && Object.values(s.states ?? {}).every((st) => st === 'connected')
          && s.participants[0].transport === 'relay' && s;
      };
      const statusA = await waitFor('A relay-connected', relayed(a), 60000);
      const statusB = await waitFor('B relay-connected', relayed(b), 60000);

      // Frames must actually flow: the remote tile decodes B's canvas on A and back.
      const flowing = (page) => async () => {
        const s = await e(page, () => globalThis.e2e.callStatus());
        return s.participants?.[0]?.video?.width > 0 && s;
      };
      await waitFor('A video flowing', flowing(a), 30000);
      await waitFor('B video flowing', flowing(b), 30000);
      if (shots) {
        await a.screenshot({ path: path.join(shots, 'call-tile-A.png') });
        await b.screenshot({ path: path.join(shots, 'call-tile-B.png') });
      }
      await e(a, () => globalThis.e2e.callLeave());
      await e(b, () => globalThis.e2e.callLeave());
      return `relay on both (${statusA.participants[0].id.slice(-12)}), ${joinA.sfuIceServers} ICE servers each, ` +
        `A: ${statusA.participants[0].agent === didB ? 'B' : '??'} on tile, video flowing, via node-turn :${TURN_PORT}`;
    } finally {
      await ctxA?.close().catch(() => {});
      await ctxB?.close().catch(() => {});
      await linkServer?.close().catch(() => {});
      try { turn?.stop(); } catch { /* never started */ }
    }
  }],

  ['connect: run ADAM in this browser, reload, unlock, same DID', async () => {
    if (!existsSync(path.join(out, 'connect.js'))) {
      throw new Skip("connect/ deps missing (pnpm install at the root): Connect's page was not built");
    }
    const shots = process.env.E2E_SCREENSHOTS;
    const shot = async (page, name) => {
      if (!shots) return;
      await page.waitForTimeout(300); // the modal's fonts and layout settle
      await page.screenshot({ path: path.join(shots, `connect-${name}.png`) });
    };
    const context = await diskContext();
    try {
      const page = await context.newPage();
      await page.setViewportSize({ width: 900, height: 1000 });
      page.on('pageerror', (err) => logs.push(`[connect] pageerror ${err.message}`));
      page.on('console', (msg) => { if (msg.type() === 'error') logs.push(`[connect] ${msg.text()}`); });
      const open = async () => {
        await page.goto(`${origin}/connect.html?log=${process.env.E2E_CORE_LOG ?? 'error'}`);
        await page.waitForFunction(() => document.title.endsWith('ready'));
      };
      const c = (fn) => page.evaluate(fn);
      await open();
      // Connect's options: playwright's CSS locators pierce the open shadow roots.
      const option = page.locator('[data-testid=run-in-browser]');
      await option.waitFor({ timeout: 20000 });
      await shot(page, 'options');
      await option.click();

      await page.locator('browser-agent input[name=repeat]').waitFor({ timeout: 60000 });
      await page.locator('browser-agent input[name=passphrase]').fill(PASS);
      await page.locator('browser-agent input[name=repeat]').fill(PASS);
      await shot(page, 'create');
      await page.locator('browser-agent button[type=submit]').click();
      await waitFor('authenticated after create', () => c(() => globalThis.connectE2E.authState() === 'authenticated'), 60000);
      await waitFor('client promise', () => c(() => globalThis.connectE2E.ready()));
      const did = await c(() => globalThis.connectE2E.did());
      if (!did?.startsWith('did:')) fail(`no DID after create: ${did}`);
      if (await c(() => globalThis.connectE2E.mode()) !== 'browser') fail('the choice was not stored');

      // Settings: the storage status.
      await page.locator('[aria-label="Open settings"]').click();
      const backend = page.locator('[data-testid=storage-backend]');
      await waitFor('storage status in settings', async () => !['', '…'].includes((await backend.textContent())?.trim() ?? ''));
      const shown = (await backend.textContent()).trim();
      const persistent = (await page.locator('[data-testid=storage-persistent]').textContent()).trim();
      const storage = await c(() => globalThis.connectE2E.storage());
      if (shown !== storage.backend) fail(`settings show ${shown}, executor says ${storage.backend}`);
      if (shown !== 'opfs') fail(`backend ${shown}, want opfs`);
      await shot(page, 'settings');

      // Reload: straight to unlock (no option to pick, no create).
      await open();
      const pass = page.locator('browser-agent input[name=passphrase]');
      await pass.waitFor({ timeout: 60000 });
      if (await page.locator('browser-agent input[name=repeat]').count()) fail('reload asks to create again');
      if (await page.locator('[data-testid=run-in-browser]').count()) fail('reload shows the options');
      if (await c(() => globalThis.connectE2E.authState()) !== 'locked') fail('not locked after reload');
      await shot(page, 'unlock');
      await pass.fill('wrong-passphrase');
      await page.locator('browser-agent button[type=submit]').click();
      await waitFor('wrong passphrase refused', async () => (await page.locator('browser-agent .state.danger').count()) > 0);
      if (await c(() => globalThis.connectE2E.authState()) !== 'locked') fail('a wrong passphrase unlocked');
      await pass.fill(PASS);
      await page.locator('browser-agent button[type=submit]').click();
      await waitFor('authenticated after unlock', () => c(() => globalThis.connectE2E.authState() === 'authenticated'), 60000);
      await waitFor('client promise after reload', () => c(() => globalThis.connectE2E.ready()));
      const again = await c(() => globalThis.connectE2E.did());
      if (again !== did) fail(`did ${again} after reload, want ${did}`);
      return `did ${did.slice(0, 22)}… back after reload + unlock (a wrong passphrase refused), settings: ${shown}, persistent ${persistent}`;
    } finally {
      await context.close();
    }
  }],
  ['connect: the package source boots from digest-checked blob: URLs', () => connectBoot('package', async (page) => {
    const tgz = await readFile(path.join(out, 'executor.tgz'));
    await page.route(/^https:\/\/(registry\.npmjs\.org|pkg\.pr\.new)\//, (route) => {
      route.fulfill({ status: 200, contentType: 'application/octet-stream', headers: { 'access-control-allow-origin': '*' }, body: tgz });
    });
  })],

  ['connect: a cross-origin assetBaseUrl boots from digest-checked blob: URLs', () => connectBoot('cross')],

  ['connect: a cross-origin worker.js that does not match the digest is refused', async () => {
    if (!existsSync(path.join(out, 'connect-pinned.js'))) throw new Skip("connect/ deps missing: Connect's page was not built");
    const context = await browser.newContext();
    try {
      const page = await context.newPage();
      const errors = [];
      page.on('console', (msg) => { if (msg.type() === 'error') errors.push(msg.text()); });
      await page.route(`${crossOrigin}/worker.js`, async (route) => {
        const real = await route.fetch();
        route.fulfill({ response: real, body: `${await real.text()}\n// tampered\n` });
      });
      await page.goto(`${origin}/connect-pinned.html?source=cross&assets=${encodeURIComponent(`${crossOrigin}/`)}`);
      await page.waitForFunction(() => document.title.endsWith('ready'));
      await page.locator('[data-testid=run-in-browser]').click({ timeout: 20000 });
      await waitFor('the refusal', () => errors.some((e) => /worker\.js.*digest/.test(e)), 30000);
      if (page.workers().length !== 0) fail('a Worker started from a tampered worker.js');
      return 'refused before any Worker started';
    } finally {
      await context.close();
    }
  }],

  ['connect: a warm reload boots from the asset cache — the cold/warm timeline', async () => {
    if (!existsSync(path.join(out, 'connect-pinned.js'))) throw new Skip("connect/ deps missing: Connect's page was not built");
    const tgz = await readFile(path.join(out, 'executor.tgz'));
    const context = await browser.newContext();
    try {
      const page = await context.newPage();
      let tarballFetches = 0;
      await page.route(/^https:\/\/(registry\.npmjs\.org|pkg\.pr\.new)\//, (route) => {
        tarballFetches++;
        route.fulfill({ status: 200, contentType: 'application/octet-stream', headers: { 'access-control-allow-origin': '*' }, body: tgz });
      });
      // Page- and Worker-side [ad4m boot] lines (a Worker's console reaches the page's
      // console events), split at the reload.
      const boot = { cold: [], warm: [] };
      let warm = false;
      page.on('pageerror', (err) => logs.push(`[connect-cache] pageerror ${err.message}`));
      page.on('console', (msg) => {
        if (msg.text().startsWith('[ad4m boot]')) (warm ? boot.warm : boot.cold).push(msg.text());
        if (msg.type() === 'error') logs.push(`[connect-cache] ${msg.text()}`);
      });
      const c = (fn) => page.evaluate(fn);
      const progress = () => c(() => globalThis.connectE2E.bootProgress());
      const booted = async () => {
        // 'ready' is the Worker's last boot phase; the passphrase field then answers for the agent view.
        await waitFor('the executor ready', async () => (await progress()).some((p) => p.phase === 'ready'), 90000)
          .catch(async (err) => {
            console.log(`  bootProgress so far: ${JSON.stringify(await progress().catch(() => 'unreadable'))}`);
            console.log(`  boot lines: ${JSON.stringify((warm ? boot.warm : boot.cold))}`);
            console.log(`  view: ${await c(() => document.querySelector('ad4m-connect')?.shadowRoot?.textContent?.slice(0, 400)).catch(() => 'unreadable')}`);
            throw err;
          });
        await page.locator('browser-agent input[name=passphrase]').waitFor({ timeout: 60000 });
      };

      await page.goto(`${origin}/connect-pinned.html?source=package&log=${process.env.E2E_CORE_LOG ?? 'error'}`);
      await page.waitForFunction(() => document.title.endsWith('ready'));
      await page.locator('[data-testid=run-in-browser]').click({ timeout: 20000 });
      await booted();
      const coldProgress = await progress();

      warm = true;
      await page.reload();
      await page.waitForFunction(() => document.title.endsWith('ready'));
      // The stored choice restarts the executor on its own — no click, no download.
      await booted();
      const warmProgress = await progress();

      if (tarballFetches !== 1) fail(`the package was fetched ${tarballFetches} times, want 1`);
      const coldLog = boot.cold.join('\n'), warmLog = boot.warm.join('\n');
      for (const phase of ['cache', 'download', 'untar', 'verify'])
        if (!new RegExp(`phase ${phase} took \\d+ ms`).test(coldLog)) fail(`the cold boot logs no ${phase} phase`);
      if (!/phase cache took \d+ ms \(miss\)/.test(coldLog)) fail('the cold boot did not miss the cache');
      for (const phase of ['worker-start', 'wasm-compile', 'wasm-instantiate'])
        if (!new RegExp(`phase ${phase} took \\d+ ms`).test(coldLog)) fail(`the cold boot logs no ${phase}`);
      if (!new RegExp(`phase cache took \\d+ ms \\(hit: ${EXECUTOR_FILES.length} files\\)`).test(warmLog))
        fail(`the warm boot did not hit the cache: ${warmLog}`);
      if (/phase download took|phase untar took|phase verify took/.test(warmLog))
        fail(`the warm boot redid the fetch, the untar or the verify: ${warmLog}`);
      if (!warmProgress.some((p) => p.phase === 'download' && p.status === 'cached'))
        fail(`the warm boot reported no cached download: ${JSON.stringify(warmProgress)}`);
      const [worker] = page.workers();
      if (!worker?.url().startsWith('blob:')) fail(`the warm Worker runs from ${worker?.url()}, not a cached blob:`);

      const arrow = (p) => p.map((x) => `${x.phase}${x.status === 'cached' ? ':cached' : ''}@${x.t}`).join(' → ');
      const readyAt = (p) => p.find((x) => x.phase === 'ready')?.t;
      console.log(`  cold: ${arrow(coldProgress)}\n  warm: ${arrow(warmProgress)}\n` +
        `  cold log: ${coldLog.replaceAll('\n', ' | ')}\n  warm log: ${warmLog.replaceAll('\n', ' | ')}`);
      return `1 package fetch; ready at ${readyAt(coldProgress)} ms cold, ${readyAt(warmProgress)} ms warm`;
    } finally {
      await context.close();
    }
  }],

  // The AI surface end to end in a real browser: the page registers an OpenAI-compatible
  // endpoint + models over `ai.add*` RPCs, an `ai.prompt` runs chat/completions, and a
  // transcription stream's utterance feed (`ai.transcriptionFeed` worker op — the web
  // executor's half of `POST /api/v1/ai/transcription/feed`) comes back as a pushed
  // `transcription-text` event. Against the stub server, in the real Worker.
  ['AI: endpoint registration, ai.prompt, and a fed utterance returns transcription-text', async () => {
    const stub = await serveOpenAiStub();
    const context = await diskContext();
    try {
      const baseUrl = `http://127.0.0.1:${stub.server.address().port}`;
      const page = await openPage(context, 'ai');
      await e(page, () => globalThis.e2e.single());
      await rpc(page, 'agent.generate', { passphrase: PASS });
      const endpoint = await rpc(page, 'ai.addEndpoint', {
        name: 'stub', kind: 'OPEN_AI_COMPATIBLE', baseUrl, apiKey: 'sk-stub',
        capabilities: ['chat', 'transcription'],
      });
      if (!endpoint?.id) fail(`addEndpoint: ${JSON.stringify(endpoint)}`);
      const llmId = await rpc(page, 'ai.addModel', { model: { name: 'stub llm', modelType: 'LLM', endpointId: endpoint.id, remoteModel: 'stub-llm' } });
      const whisperId = await rpc(page, 'ai.addModel', { model: { name: 'stub whisper', modelType: 'TRANSCRIPTION', endpointId: endpoint.id, remoteModel: 'stub-whisper' } });
      const task = await rpc(page, 'ai.addTask', { task: { name: 'stub task', modelId: llmId, systemPrompt: 'You are a stub.', promptExamples: [] } });
      const answer = await rpc(page, 'ai.prompt', { taskId: task.taskId, prompt: 'say hi' });
      if (answer !== 'stub LLM reply') fail(`ai.prompt answered ${JSON.stringify(answer)}`);
      // The pushed event needs an opt-in first (events.watch), like any other event.
      await rpc(page, 'events.watch', { 'transcription-text': null });
      const streamId = await rpc(page, 'ai.transcriptionOpen', { modelId: whisperId });
      await e(page, (id) => globalThis.e2e.feed([id], new Array(16000).fill(0.01)), streamId);
      const event = await waitFor('a transcription-text event', () =>
        e(page, () => globalThis.e2e.events().find((ev) => ev.type === 'transcription-text')), 15000);
      const text = event.text ?? event.data?.text;
      if (text !== 'stub transcript of the utterance') fail(`transcription-text ${JSON.stringify(event)}`);
      await rpc(page, 'ai.transcriptionClose', { streamId });
      const got = stub.requests.join(', ');
      for (const path of ['/v1/chat/completions', '/v1/audio/transcriptions'])
        if (!stub.requests.some((r) => r.endsWith(path))) fail(`stub never saw POST ${path} (got ${got})`);
      return `endpoint ${endpoint.id.slice(0, 8)}…; prompt answered "${answer}"; fed 16000 samples, ` +
        `transcription-text "${text}" pushed; stub saw ${got}`;
    } finally {
      await context.close();
      stub.server.close();
    }
  }],

  // Connect's browser-mode settings AI section, for real: the "Scan this device" button runs
  // `ai.detectEndpoints` — the Worker probes the well-known local ports, finds the stub on
  // one, reports the CORS-closed stub's port BLOCKED and the dead ports refused, and "Use"
  // registers the endpoint and its models (LLM + transcription defaults).
  ['connect: the AI section detects a local server and registers its models', async () => {
    if (!existsSync(path.join(out, 'connect.js'))) {
      fail("connect/ deps missing (pnpm install at the root): Connect's page was not built");
    }
    // `ai.detectEndpoints` probes the well-known local ports only: the CORS-open stub is
    // found, the CORS-closed one comes back BLOCKED (its `no-cors` probe saw it answer).
    const stub = await serveOpenAiStub([8000, 11434, 1234, 8080, 5092, 9931]);
    const closed = await serveUncorsed([11434, 1234, 8080, 5092, 9931, 8000]);
    const shots = process.env.E2E_SCREENSHOTS;
    const shot = async (page, name) => {
      if (!shots) return;
      await mkdir(shots, { recursive: true });
      // Ready to capture: fonts loaded and two animation frames drawn after the last change.
      await page.evaluate(async () => {
        await document.fonts.ready;
        await new Promise((r) => requestAnimationFrame(() => requestAnimationFrame(r)));
      });
      await page.screenshot({ path: path.join(shots, `connect-${name}.png`) });
    };
    const context = await diskContext();
    try {
      const baseUrl = `http://127.0.0.1:${stub.server.address().port}`;
      const closedPort = String(closed.address().port);
      const page = await context.newPage();
      await page.setViewportSize({ width: 900, height: 1100 });
      page.on('pageerror', (err) => logs.push(`[connect-ai] pageerror ${err.message}`));
      page.on('console', (msg) => { if (msg.type() === 'error') logs.push(`[connect-ai] ${msg.text()}`); });
      await page.goto(`${origin}/connect.html?log=${process.env.E2E_CORE_LOG ?? 'error'}`);
      await page.waitForFunction(() => document.title.endsWith('ready'));
      const c = (fn) => page.evaluate(fn);
      await page.locator('[data-testid=run-in-browser]').click({ timeout: 20000 });
      await page.locator('browser-agent input[name=repeat]').waitFor({ timeout: 60000 });
      await page.locator('browser-agent input[name=passphrase]').fill(PASS);
      await page.locator('browser-agent input[name=repeat]').fill(PASS);
      await page.locator('browser-agent button[type=submit]').click();
      await waitFor('authenticated after create', () => c(() => globalThis.connectE2E.authState() === 'authenticated'), 60000);
      await waitFor('client promise', () => c(() => globalThis.connectE2E.ready()));

      await page.locator('[aria-label="Open settings"]').click();
      await page.locator('[data-testid=tab-ai]').click();
      await page.locator('[data-testid=ai-section]').waitFor({ timeout: 10000 });
      await page.locator('[data-testid=ai-scan]').click();
      // The detect probes run from the Worker against this machine's loopback ports.
      const detected = page.locator('[data-testid=ai-detected]').filter({ hasText: baseUrl });
      await detected.waitFor({ timeout: 60000 });
      if (!(await detected.textContent()).includes(baseUrl))
        fail(`detected ${await detected.textContent()}, want ${baseUrl}`);
      // The same scan's per-port report: the CORS-closed stub's port is BLOCKED (one row
      // per probe host — `localhost` may answer here too), and the dead ports get theirs.
      const blocked = page.locator('[data-testid=ai-probe][data-state=blocked]').filter({ hasText: closedPort });
      await blocked.first().waitFor({ timeout: 15000 });
      if (!(await blocked.first().textContent()).includes('blocks this site'))
        fail(`the blocked row does not say why: ${await blocked.first().textContent()}`);
      if (!(await page.locator('[data-testid=ai-scan-empty]').count()))
        fail('no refused line for the dead ports');
      await shot(page, 'ai-scan');
      await detected.locator('button').click(); // "Use": register endpoint + its models
      await waitFor('the stub llm as LLM default', async () =>
        (await page.locator('[data-testid=ai-default-LLM]').textContent())?.includes('stub-llm'), 30000);
      await waitFor('the stub whisper as transcription default', async () =>
        (await page.locator('[data-testid=ai-default-TRANSCRIPTION]').textContent())?.includes('stub-whisper'), 15000);
      await shot(page, 'ai-section');
      const endpoints = await page.locator('[data-testid=ai-endpoint]').count();
      return `scan found ${baseUrl}, reported :${closedPort} blocked; "Use" registered it — ` +
        `LLM default stub-llm, transcription default stub-whisper, ${endpoints} endpoint row(s) in the dialog`;
    } finally {
      await context.close();
      stub.server.close();
      closed.close();
    }
  }],
];

/**
 * Connect's "Run ADAM in this browser" with the files from `source` (`package` or `cross`),
 * through the Connect build with baked digests: create an agent; the DID proves the Worker
 * booted its Wasm from a blob: URL. Reports how many languages the Worker loaded through the
 * per-language host shim.
 */
async function connectBoot(source, setup = async () => {}) {
  if (!existsSync(path.join(out, 'connect-pinned.js'))) throw new Skip("connect/ deps missing: Connect's page was not built");
  const context = await browser.newContext();
  try {
    const page = await context.newPage();
    page.on('pageerror', (err) => logs.push(`[connect-${source}] pageerror ${err.message}`));
    page.on('console', (msg) => { if (msg.type() === 'error') logs.push(`[connect-${source}] ${msg.text()}`); });
    await setup(page);
    const assets = source === 'cross' ? `&assets=${encodeURIComponent(`${crossOrigin}/`)}` : '';
    await page.goto(`${origin}/connect-pinned.html?source=${source}${assets}&log=${process.env.E2E_CORE_LOG ?? 'error'}`);
    await page.waitForFunction(() => document.title.endsWith('ready'));
    const c = (fn) => page.evaluate(fn);
    await page.locator('[data-testid=run-in-browser]').click({ timeout: 20000 });
    await page.locator('browser-agent input[name=repeat]').waitFor({ timeout: 60000 });
    await page.locator('browser-agent input[name=passphrase]').fill(PASS);
    await page.locator('browser-agent input[name=repeat]').fill(PASS);
    await page.locator('browser-agent button[type=submit]').click();
    await waitFor('authenticated after create', () => c(() => globalThis.connectE2E.authState() === 'authenticated'), 60000);
    await waitFor('client promise', () => c(() => globalThis.connectE2E.ready()));
    const did = await c(() => globalThis.connectE2E.did());
    if (!did?.startsWith('did:')) fail(`no DID after create: ${did}`);
    const [worker] = page.workers();
    if (!worker) fail('no Worker');
    if (!worker.url().startsWith('blob:')) fail(`the Worker runs from ${worker.url()}, not a blob:`);
    const hosts = await worker.evaluate(() => globalThis.__ad4mHosts?.size ?? 0);
    return `did ${did.slice(0, 22)}… from a blob: Worker, ${hosts} language host(s) loaded`;
  } finally {
    await context.close();
  }
}

// --- run ----------------------------------------------------------------------------------

let passed = 0, failed = 0, skipped = 0;
try {
  await build();
  server = await serve();
  origin = `http://127.0.0.1:${server.address().port}`;
  // Another origin serving the same files, with CORS for the page (cases 7 and 8).
  crossServer = await serve({ 'access-control-allow-origin': '*' });
  crossOrigin = `http://127.0.0.1:${crossServer.address().port}`;
  browser = await chromium.launch(launchOptions());
  console.log(`chromium ${browser.version()}, serving ${out} at ${origin}`);
  const only = process.env.E2E_ONLY;
  for (const [name, fn] of cases) {
    if (only && !name.includes(only)) continue;
    const t = Date.now();
    logs.length = 0;
    try {
      const detail = await Promise.race([fn(), rejectAfter(CASE_DEADLINE_MS, `case "${name}"`)]);
      console.log(`${name} (${Date.now() - t} ms): ${detail} ok`);
      passed++;
    } catch (err) {
      if (err instanceof Skip) {
        console.log(`${name}: SKIP ${err.message}`);
        skipped++;
      } else {
        console.log(`${name} (${Date.now() - t} ms): FAIL ${err.message}`);
        for (const line of logs.slice(-15)) console.log(`  ${line}`);
        failed++;
      }
    }
  }
} finally {
  await browser?.close();
  server?.close();
  crossServer?.close();
  for (const dir of [...userDirs, out]) await rm(dir, { recursive: true, force: true });
}
console.log(`${passed} passed, ${failed} failed, ${skipped} skipped`);
process.exit(failed === 0 && passed > 0 ? 0 : 1);
