// The shipped language host (web-executor/js/language-host.ts, worker.ts): serveCore registers
// the fixture language only when the boot message asks for it, and createLanguageHost registers
// and dispatches through the real wasm core — its register, EXPORTS table and JSON round-trip,
// not a stand-in closure as in the wasm-bindgen tests. Two cases; exit 0 when both pass.
//
//   bash scripts/web-executor/build.sh         # once: web-executor/pkg/node
//   node tests/web-executor/language-host.test.mjs

import { createRequire } from 'node:module';
import { fileURLToPath } from 'node:url';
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
    registerLanguage(address, exports) { registered.set(address, exports); },
    isLanguageRegistered(address) { return registered.has(address); },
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
    // `call` dispatches on the shipped EXPORTS table and JSON round-trip; the
    // fixture's callback re-enters the real isLanguageRegistered mid-call.
    const answer = JSON.parse(await languageHost.call(
      TEST_FIXTURE_LANGUAGE, 'expressionGet', JSON.stringify(['fixture://ts-host'])));
    if (answer.data?.url !== 'fixture://ts-host' || answer.data?.registered !== true) {
      throw new Error(`answer: ${JSON.stringify(answer)}`);
    }
    // The dispatch table refuses a non-served export before any function runs.
    const noExport = await languageHost.call(TEST_FIXTURE_LANGUAGE, 'identityLog', '[]')
      .then(() => 'answered', (e) => `error: ${e.message}`);
    if (!/has no export/.test(noExport)) throw new Error(noExport);
    // The core's registerLanguage refuses it too: a capability the web host
    // cannot dispatch is not registered.
    const refused = (() => {
      try { core.registerLanguage('QmTsHostRefused', ['identityLog']); return 'registered'; }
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
    return 'expressionGet answered, non-served and unknown refused';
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
];

let passed = 0;
for (const [name, run] of cases) {
  try { console.log(`${name}: ${await run()} ok`); passed++; }
  catch (e) { console.log(`${name}: FAIL ${e.message.split('\n')[0]}`); }
}
console.log(passed === cases.length ? `${passed} passed` : `${passed} passed, ${cases.length - passed} failed`);
process.exit(passed === cases.length ? 0 : 1);
