// The shipped language host (web-executor/js/language-host.ts, worker.ts): serveCore registers
// the fixture language only when the boot message asks for it, and createLanguageHost registers
// and dispatches through the real wasm core — its register, EXPORTS table and JSON round-trip,
// not a stand-in closure as in the wasm-bindgen tests. Two cases; exit 0 when both pass.
//
//   bash scripts/web-executor/build.sh         # once: web-executor/pkg/node
//   node tests/web-executor/language-host.test.mjs

import { createRequire } from 'node:module';
import { fileURLToPath } from 'node:url';
import { existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import path from 'node:path';

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(here, '../..');
const glue = path.join(root, 'web-executor/pkg/node/web_executor.js');

const { serveCore } = await import(path.join(root, 'web-executor/js/worker.ts'));
const { createLanguageHost, testLanguageFixture, TEST_FIXTURE_LANGUAGE } =
  await import(path.join(root, 'web-executor/js/language-host.ts'));

/** A `WebExecutorCore` that records registrations, for the serveCore boot path. */
const fakeCore = () => {
  const registered = new Map();
  return {
    registered,
    boot() {},
    connect() { throw new Error('no connection in this test'); },
    on_panic() {},
    panic_for_test() {},
    register_language_host() {},
    register_language_loader() {},
    register_boot_progress() {},
    registerLanguage(address, exports) { registered.set(address, exports); },
    isLanguageRegistered(address) { return registered.has(address); },
    host_agent_sign(payload) { return new Uint8Array([7, 7, 7, payload.length]); },
  };
};

/** Sends one message to a Worker-side `serveCore`; returns what it posted back. */
const sendTo = (core, message) => {
  const posted = [];
  let handler;
  serveCore(core, { post: (m) => posted.push(m), listen: (h) => { handler = h; } });
  handler(message);
  return posted;
};

const cases = [
  ['the fixture language registers only when the boot asks for it', async () => {
    const prod = fakeCore();
    const prodPosted = sendTo(prod, { op: 'boot', config: '{}' });
    if (!prodPosted.some((m) => m.op === 'ready')) throw new Error(`no ready: ${JSON.stringify(prodPosted)}`);
    const phases = prodPosted.filter((m) => m.op === 'progress').map((m) => m.progress?.phase);
    for (const phase of ['files', 'storage', 'boot', 'ready']) {
      if (!phases.includes(phase)) throw new Error(`no ${phase} progress in ${JSON.stringify(phases)}`);
    }
    if (prod.registered.size !== 0) {
      throw new Error(`a plain boot registered ${[...prod.registered.keys()]}`);
    }
    const test = fakeCore();
    sendTo(test, { op: 'boot', config: '{}', testFixture: true });
    const exports = test.registered.get(TEST_FIXTURE_LANGUAGE);
    if (!exports?.includes('expressionGet')) {
      throw new Error(`fixture exports: ${JSON.stringify(exports)}`);
    }
    return 'nothing on a plain boot, the fixture on testFixture';
  }],
  ['the shipped host answers and refuses through the real core', async () => {
    const core = createRequire(import.meta.url)(glue);
    core.boot('{}', 'off');
    const languageHost = createLanguageHost(core);
    // The same wiring serveCore makes: the core's typed calls go to host.call.
    core.register_language_host((language, exportName, argsJson) =>
      languageHost.call(language, exportName, argsJson));
    languageHost.register(TEST_FIXTURE_LANGUAGE, testLanguageFixture(core));
    if (!core.isLanguageRegistered(TEST_FIXTURE_LANGUAGE)) {
      throw new Error('the fixture did not register in the core');
    }
    // `call` dispatches on the shipped EXPORTS table and answers the `{ok,
    // undefined}` envelope; the fixture's callback re-enters the real
    // isLanguageRegistered mid-call.
    const answer = JSON.parse(await languageHost.call(
      TEST_FIXTURE_LANGUAGE, 'expressionGet', JSON.stringify(['fixture://ts-host'])));
    if (answer.ok?.data?.url !== 'fixture://ts-host' || answer.ok?.data?.registered !== true) {
      throw new Error(`answer: ${JSON.stringify(answer)}`);
    }
    // The dispatch table refuses a non-served export before any function runs
    // (the fixture registers `expressionGet` only).
    const noExport = await languageHost.call(TEST_FIXTURE_LANGUAGE, 'identityLog', '[]')
      .then(() => 'answered', (e) => `error: ${e.message}`);
    if (!/has no export/.test(noExport)) throw new Error(noExport);
    // The core's registerLanguage refuses a capability the web host cannot
    // dispatch at all: `identityHead` is a real export, not in the table.
    const refused = (() => {
      try { core.registerLanguage('QmTsHostRefused', ['identityHead']); return 'registered'; }
      catch (e) { return `error: ${e}`; }
    })();
    if (!/does not serve/.test(refused)) throw new Error(refused);
    if (core.isLanguageRegistered('QmTsHostRefused')) {
      throw new Error('a refused language registered anyway');
    }
    // And a call to an address nobody registered is an error, not a dispatch.
    const missing = await languageHost.call('QmTsHostMissing', 'expressionGet', '[]')
      .then(() => 'answered', (e) => `error: ${e.message}`);
    if (!/not registered/.test(missing)) throw new Error(missing);
    // `perspectiveSyncMissing` is served on both sides of the channel: the JS
    // EXPORTS table dispatches it and the core's registerLanguage accepts it
    // (the fallback sync asks a link language which links it lacks).
    languageHost.register('QmTsMissing', {
      perspectiveSyncMissing: async (links) => links.slice(0, 1),
    });
    if (!core.isLanguageRegistered('QmTsMissing')) {
      throw new Error('perspectiveSyncMissing did not register in the core');
    }
    const lacked = JSON.parse(await languageHost.call('QmTsMissing', 'perspectiveSyncMissing',
      JSON.stringify([[{ data: { target: 'a' } }, { data: { target: 'b' } }]])));
    if (lacked.ok?.length !== 1 || lacked.ok[0].data?.target !== 'a') {
      throw new Error(`perspectiveSyncMissing answer: ${JSON.stringify(lacked)}`);
    }
    return 'expressionGet answered, non-served and unknown refused, perspectiveSyncMissing served';
  }],
  ['a language that unloaded refuses to load again in the same Worker', async () => {
    const { loadLocalLanguage } = await import(path.join(root, 'web-executor/js/local-language.ts'));
    // `register`/`unregister` are stubs: this case is about the loader's ESM
    // cache, not dispatch — a `data:` bundle needs no fixture file. Its
    // module-scope counter is what a reload would silently reuse without the
    // refusal.
    const languageHost = { register() {}, unregister() {} };
    const core = fakeCore();
    const bundleUrl = 'data:text/javascript,export let loads=0;' +
      'export const init=()=>{loads++};export const teardown=()=>{};export const loadCount=()=>loads';
    const spec = { address: 'QmReload', bundleUrl };
    const language = await loadLocalLanguage(core, languageHost, spec);
    await language.unload();
    const second = await loadLocalLanguage(core, languageHost, spec)
      .then(() => 'loaded', (e) => `error: ${e.message}`);
    if (!/reload the Worker/i.test(second)) {
      throw new Error(`an in-Worker reload was not refused: ${second}`);
    }
    return 'the second load refused with a clear error';
  }],
  ["a failed install's leftover work reaches no host the retry makes", async () => {
    // An init that throws after starting background work must not leak it
    // into the retry: the failed attempt's shim key dies with it, so work it
    // left running — a timer here — resolves no host and can neither emit
    // nor write through the host the next attempt got under the address.
    const { loadFetchedLanguage } = await import(path.join(root, 'web-executor/js/local-language.ts'));
    const emitted = [];
    const core = {
      ...fakeCore(),
      language_emit_perspective_diff: (address, diff) => emitted.push([address, diff]),
    };
    const languageHost = {
      registered: {},
      register(address, module) { this.registered[address] = module; },
      unregister(address) { delete this.registered[address]; },
    };
    const g = (globalThis.__leaky = { ticks: 0 });
    const until = async (cond, ms = 2000) => {
      const end = Date.now() + ms;
      while (!cond()) {
        if (Date.now() > end) throw new Error('condition not met in time');
        await new Promise((r) => setTimeout(r, 20));
      }
    };
    try {
      const failed = await loadFetchedLanguage(core, languageHost, 'QmLeaky',
        `import { emitPerspectiveDiff, storagePut } from "ad4m:host";
export async function init() {
  globalThis.__leaky.timer = setInterval(() => {
    globalThis.__leaky.ticks++;
    try { emitPerspectiveDiff({ from: 'failed-attempt' }); } catch (e) { globalThis.__leaky.emit = 'fenced:' + e.message; }
    try { storagePut('stale-key', 'stale-value'); } catch (e) { globalThis.__leaky.write = 'fenced:' + e.message; }
  }, 10);
  throw new Error('init failed');
}
export async function teardown() { globalThis.__leaky.torn = (globalThis.__leaky.torn || 0) + 1; }`,
        '{}').then(() => 'loaded', (e) => `error: ${e.message}`);
      if (failed !== 'error: init failed') throw new Error(`the failed attempt answered ${failed}`);
      if (g.torn !== 1) throw new Error(`the failed attempt's teardown did not run (${g.torn})`);
      if (languageHost.registered.QmLeaky) throw new Error('the failed attempt stayed registered');

      // The retry runs a fresh module under the same address.
      await loadFetchedLanguage(core, languageHost, 'QmLeaky', `import { storageGet } from "ad4m:host";
export async function init() {}
export const leak = () => storageGet('stale-key');`, '{}');
      if (typeof languageHost.registered.QmLeaky?.leak !== 'function') {
        throw new Error('the retry did not register its module');
      }
      // Its timer is still firing, so the wait proves the work ran on — and
      // the fence, not its death, is what keeps it from the retry's host.
      await until(() => g.ticks >= 3);
      if (emitted.length !== 0) {
        throw new Error(`a dead attempt's emit reached the retry: ${JSON.stringify(emitted)}`);
      }
      if (!/no host is registered/.test(g.emit ?? '')) {
        throw new Error(`the dead attempt's emit was not fenced: ${g.emit}`);
      }
      if (!/no host is registered/.test(g.write ?? '')) {
        throw new Error(`the dead attempt's write was not fenced: ${g.write}`);
      }
      if (languageHost.registered.QmLeaky.leak() !== null) {
        throw new Error("the failed attempt's write landed in the retry's storage");
      }
      return 'the failed attempt kept running but reached no host';
    } finally {
      clearInterval(g.timer);
      delete globalThis.__leaky;
    }
  }],
  ["storage file IO is scoped to the language's own directory", async () => {
    // A fetched bundle must not reach host files outside its own storage
    // directory — the `storagePath` its settings name. Native scopes it
    // through Deno permissions; the web host must refuse escapes itself.
    const { loadFetchedLanguage } = await import(path.join(root, 'web-executor/js/local-language.ts'));
    const languageHost = { register() {}, unregister() {} };
    const core = fakeCore();
    const dir = mkdtempSync(path.join(tmpdir(), 'ad4m-storage-'));
    const outside = `${dir}-outside.txt`;
    const escaped = `${dir}-escaped.txt`;
    writeFileSync(path.join(dir, 'inside.txt'), 'inside-bytes');
    writeFileSync(outside, 'outside-bytes');
    try {
      await loadFetchedLanguage(core, languageHost, 'QmStorageProbe',
        `import { readStorageFile, writeStorageFile } from "ad4m:host";
export const name = "storage-probe";
export async function init() {
  const g = globalThis.__storageProbe = {};
  const probe = (what, fn) => { try { g[what] = 'ok:' + String(fn()); } catch (e) { g[what] = 'err:' + e.message; } };
  probe('inside', () => readStorageFile(${JSON.stringify(path.join(dir, 'inside.txt'))}));
  probe('escape', () => readStorageFile(${JSON.stringify(dir + '/../' + path.basename(dir) + '-outside.txt')}));
  probe('absolute', () => readStorageFile(${JSON.stringify(outside)}));
  probe('writeInside', () => { writeStorageFile(${JSON.stringify(path.join(dir, 'written.txt'))}, 'wrote'); return 'done'; });
  probe('writeEscape', () => { writeStorageFile(${JSON.stringify(escaped)}, 'wrote'); return 'done'; });
}
export async function teardown() {}`,
        JSON.stringify({ storagePath: dir }));
      const g = globalThis.__storageProbe;
      if (g.inside !== 'ok:inside-bytes') throw new Error(`inside read: ${g.inside}`);
      if (!/^err:/.test(g.escape)) throw new Error(`escape read was not refused: ${g.escape}`);
      if (!/^err:/.test(g.absolute)) throw new Error(`absolute read was not refused: ${g.absolute}`);
      if (g.writeInside !== 'ok:done') throw new Error(`inside write: ${g.writeInside}`);
      if (!/^err:/.test(g.writeEscape)) throw new Error(`escape write was not refused: ${g.writeEscape}`);
      if (existsSync(escaped)) throw new Error('the refused escape write still created a file');
      if (readFileSync(path.join(dir, 'written.txt'), 'utf8') !== 'wrote') {
        throw new Error('the inside write did not land');
      }
      // A language whose settings name no storagePath gets no file IO.
      await loadFetchedLanguage(core, languageHost, 'QmNoScope',
        `import { readStorageFile } from "ad4m:host";
export async function init() {
  try { readStorageFile(${JSON.stringify(path.join(dir, 'inside.txt'))}); globalThis.__noScope = 'read'; }
  catch (e) { globalThis.__noScope = 'err:' + e.message; }
}
export async function teardown() {}`, 'null');
      if (!/^err:.*not available/.test(globalThis.__noScope)) {
        throw new Error(`a language without storagePath read a file: ${globalThis.__noScope}`);
      }
      return 'inside reads and writes, escapes and no-storagePath refused';
    } finally {
      rmSync(dir, { recursive: true, force: true });
      rmSync(outside, { force: true });
      rmSync(escaped, { force: true });
    }
  }],
  ['a bundle that needs the Node and DOM globals loads', async () => {
    // Real bundles carry code that touches these at module scope: Svelte icon
    // components leave SvelteElement undefined when HTMLElement is no function
    // ("Class extends value undefined"), holochain bundles Buffer.from their
    // embedded DNA. language-globals.ts installs both before any bundle runs.
    const { loadFetchedLanguage } = await import(path.join(root, 'web-executor/js/local-language.ts'));
    const languageHost = { register() {}, unregister() {} };
    const core = fakeCore();
    await loadFetchedLanguage(core, languageHost, 'QmGlobalsProbe',
      `var SvelteElement;
if (typeof HTMLElement === "function") {
  SvelteElement = class extends HTMLElement {
    constructor() { super(); this.attachShadow(); }
  };
}
var Icon = class extends SvelteElement {};
var dna = Buffer.from("aGk=", "base64");
export const name = "globals-probe";
export async function init() {
  globalThis.__globalsProbe = {
    icon: typeof Icon,
    dna: String.fromCharCode(...dna),
    isBuffer: Buffer.isBuffer(dna),
    dom: typeof document.createElement === "function" &&
      typeof customElements.define === "function" && window === globalThis,
  };
}
export async function teardown() {}`, '{}');
    const g = globalThis.__globalsProbe;
    if (g?.icon !== 'function') throw new Error(`Icon did not build: ${JSON.stringify(g)}`);
    if (g.dna !== 'hi') throw new Error(`Buffer.from base64: ${g.dna}`);
    if (g.isBuffer !== true) throw new Error('Buffer.isBuffer missing');
    if (g.dom !== true) throw new Error('the DOM stubs are incomplete');
    return 'HTMLElement-extending and Buffer-using bundle loaded';
  }],
  ['a language gets a logical storage directory, Holochain stays unavailable', async () => {
    // p-diff-sync's init touches languageStorageDirectory() before any
    // Holochain call; the notAvailable stub failed every install of it.
    // The host contract allows a logical per-language path (§7.3).
    const { loadFetchedLanguage } = await import(path.join(root, 'web-executor/js/local-language.ts'));
    const languageHost = { register() {}, unregister() {} };
    const core = fakeCore();
    await loadFetchedLanguage(core, languageHost, 'QmStorageDirProbe',
      `import { languageStorageDirectory, holochainCall } from "ad4m:host";
export const name = "storage-dir-probe";
export async function init() {
  const g = globalThis.__storageDirProbe = {};
  try { g.dir = languageStorageDirectory(); } catch (e) { g.dir = 'err:' + e.message; }
  try { holochainCall(); g.holochain = 'answered'; } catch (e) { g.holochain = 'err:' + e.message; }
}
export async function teardown() {}`, '{}');
    const g = globalThis.__storageDirProbe;
    if (g?.dir !== '/lang-storage/QmStorageDirProbe') {
      throw new Error(`languageStorageDirectory: ${g?.dir}`);
    }
    if (!/^err:.*not available/.test(g.holochain)) {
      throw new Error(`holochainCall did not refuse: ${g.holochain}`);
    }
    return 'the directory is /lang-storage/<address>, Holochain still refuses';
  }],
  ['agentSign reaches the core through the shipped host', async () => {
    // The agent languages sign their expression proofs with agentSign — a
    // raw-payload signature, `agent_sign` on native. The shim delegates it to
    // the host, the host to the core's host_agent_sign.
    const { loadFetchedLanguage } = await import(path.join(root, 'web-executor/js/local-language.ts'));
    const languageHost = { register() {}, unregister() {} };
    const core = fakeCore();
    await loadFetchedLanguage(core, languageHost, 'QmAgentSignProbe',
      `import { agentSign } from "ad4m:host";
export const name = "agent-sign-probe";
export async function init() {
  const sig = agentSign(new Uint8Array([1, 2, 3]));
  globalThis.__agentSignProbe = { isBytes: sig instanceof Uint8Array, bytes: [...sig] };
}
export async function teardown() {}`, '{}');
    const g = globalThis.__agentSignProbe;
    if (g?.isBytes !== true || g.bytes.join(',') !== '7,7,7,3') {
      throw new Error(`agentSign answer: ${JSON.stringify(g)}`);
    }
    return "a bundle calling agentSign got the core's signature";
  }],
  ['httpFetch carries the host contract: byte cap, timeout, native error text', async () => {
    // The contract a link language's retry path reads (`is_transport_failure`
    // matches `httpFetch <m> <url> failed:`/` timed out after `): a stalled
    // server ends in the timeout text, an oversized reply in a "too-large"
    // refusal — streamed, never buffered whole — and the URL's credentials
    // and query stay out of every message.
    const { loadFetchedLanguage } = await import(path.join(root, 'web-executor/js/local-language.ts'));
    const http = await import('node:http');
    const languageHost = {
      registered: {},
      register(address, module) { this.registered[address] = module; },
      unregister() {},
    };
    const core = fakeCore();
    const server = http.createServer((req, res) => {
      if (req.url.startsWith('/stall')) return; // never answered: the fetch's timeout ends it
      if (req.url.startsWith('/declared')) {
        res.writeHead(200, { 'content-length': '2048' });
        return res.end('x'.repeat(2048));
      }
      if (req.url.startsWith('/stream')) {
        res.writeHead(200);
        res.write('x'.repeat(2048));
        return res.end('y'.repeat(2048));
      }
      res.end('ok-body');
    });
    await new Promise((resolve) => server.listen(0, '127.0.0.1', resolve));
    const base = `http://127.0.0.1:${server.address().port}`;
    try {
      await loadFetchedLanguage(core, languageHost, 'QmFetch', `import { httpFetch } from "ad4m:host";
export async function init() {}
export async function teardown() {}
export const probe = async (url, method, headers, body, maxBytes) => {
  try { return 'ok:' + JSON.stringify(await httpFetch(url, method, headers, body, maxBytes)); }
  catch (e) { return 'err:' + (e.code ? e.code + ':' : '') + e.message; }
}`, '{}');
      const probe = languageHost.registered.QmFetch.probe;

      const ok = await probe(`${base}/plain`, 'GET', '{}');
      if (ok !== 'ok:{"status":200,"body":"ok-body"}') throw new Error(`plain: ${ok}`);

      // A declared length over the caller's maxBytes refuses before a byte is read.
      const declared = await probe(`${base}/declared`, 'GET', '{}', undefined, 100);
      if (!/^err:too-large:httpFetch GET .* larger than 100 bytes$/.test(declared)) {
        throw new Error(`declared: ${declared}`);
      }
      // An undeclared stream refuses as it passes the limit, not after it.
      const stream = await probe(`${base}/stream`, 'GET', '{}', undefined, 100);
      if (!/^err:too-large:httpFetch GET .* larger than 100 bytes$/.test(stream)) {
        throw new Error(`stream: ${stream}`);
      }
      // No maxBytes at all leaves the 32 MiB host cap, so 4 KiB passes whole.
      const uncapped = await probe(`${base}/stream`, 'GET', '{}');
      if (uncapped !== 'ok:{"status":200,"body":"' + 'x'.repeat(2048) + 'y'.repeat(2048) + '"}') {
        throw new Error(`uncapped: ${uncapped.slice(0, 80)}…`);
      }
      // The query of a refused URL is redacted out of the message.
      const secret = await probe(`${base}/declared?api_key=s3cret`, 'GET', '{}', undefined, 100);
      if (secret.includes('s3cret') || !secret.includes('?redacted')) {
        throw new Error(`redaction: ${secret}`);
      }
      // A refused connection is a transport failure in native's words.
      const closed = await probe('http://127.0.0.1:1/', 'GET', '{}');
      if (!/^err:httpFetch GET http:\/\/127\.0\.0\.1:1\/ failed: /.test(closed)) {
        throw new Error(`closed: ${closed}`);
      }
      // A server that accepts and never answers ends in the timeout text.
      const stalled = await probe(`${base}/stall`, 'GET', '{}');
      if (stalled !== `err:httpFetch GET ${base}/stall timed out after 10000 ms`) {
        throw new Error(`stalled: ${stalled}`);
      }
      return 'cap streamed and declared, timeout and error text as native';
    } finally {
      server.closeAllConnections?.();
      server.close();
    }
  }],
];

let passed = 0;
for (const [name, run] of cases) {
  try { console.log(`${name}: ${await run()} ok`); passed++; }
  catch (e) { console.log(`${name}: FAIL ${String(e?.message ?? e).split('\n')[0]}`); }
}
console.log(passed === cases.length ? `${passed} passed` : `${passed} passed, ${cases.length - passed} failed`);
process.exit(passed === cases.length ? 0 : 1);
