// worker-assets.ts: the real URL of each file the Worker's script resolves beside itself, for
// when the script is a blob: URL — Connect's way of running a cross-origin worker.js (a Worker
// script cannot come from another origin). The fetch redirect turns a request that resolved to
// `blob:…/<file name>` into the URL the page passed, leaves every other fetch alone — including
// blob: names it does not know, like a language bundle's own import — and points the language
// host shim at the real ad4m-host-shim.mjs.
//
//   node --test tests/web-executor/worker-assets.test.mjs

import test from 'node:test';
import assert from 'node:assert/strict';
import { installWorkerAssets, hostShimUrl } from '../../web-executor/js/worker-assets.ts';

const ASSETS = {
  'web_executor_bg.wasm': 'https://cdn.example/adam/web_executor_bg.wasm',
  'brotli_wasm_bg.wasm': 'blob:https://app.example/brotli-blob',
  'ad4m-host-shim.mjs': 'blob:https://app.example/shim-blob',
};

const scopeOf = () => {
  const seen = [];
  return {
    seen,
    fetch: async (input, init) => {
      seen.push({ url: typeof input === 'string' ? input : input.url, method: typeof input === 'string' ? 'GET' : input.method });
      return 'RESPONSE';
    },
  };
};

test('a fetch of a blob: name the assets know goes to its real URL', async () => {
  const scope = scopeOf();
  installWorkerAssets(scope, ASSETS);
  // What `new URL('web_executor_bg.wasm', 'blob:https://app.example/<worker id>')` yields.
  assert.equal(await scope.fetch('blob:https://app.example/worker-id/web_executor_bg.wasm'), 'RESPONSE');
  assert.deepEqual(scope.seen, [{ url: 'https://cdn.example/adam/web_executor_bg.wasm', method: 'GET' }]);
});

test('a Request input keeps its method on the real URL', async () => {
  const scope = scopeOf();
  installWorkerAssets(scope, ASSETS);
  const request = new Request('blob:https://app.example/id/web_executor_bg.wasm', { method: 'POST' });
  await scope.fetch(request);
  assert.deepEqual(scope.seen, [{ url: 'https://cdn.example/adam/web_executor_bg.wasm', method: 'POST' }]);
});

test('every other fetch — another scheme, another blob: name — is untouched', async () => {
  const scope = scopeOf();
  installWorkerAssets(scope, ASSETS);
  await scope.fetch('https://remote.example/lang.js');
  await scope.fetch('blob:https://app.example/a-language-bundle.js');
  assert.deepEqual(scope.seen.map((c) => c.url), ['https://remote.example/lang.js', 'blob:https://app.example/a-language-bundle.js']);
});

test('hostShimUrl answers the real shim URL after install, else the base', async () => {
  const base = new URL('./ad4m-host-shim.mjs', 'https://app.example/static/adam/');
  try {
    delete globalThis.__ad4mHostShimUrl;
    assert.equal(hostShimUrl(base).href, base.href);
    installWorkerAssets(scopeOf(), ASSETS);
    assert.equal(hostShimUrl(base).href, 'blob:https://app.example/shim-blob');
  } finally {
    delete globalThis.__ad4mHostShimUrl;
  }
});

test('a shim URL from the assets may be plain https: too', async () => {
  const base = new URL('./ad4m-host-shim.mjs', 'https://app.example/');
  try {
    delete globalThis.__ad4mHostShimUrl;
    installWorkerAssets(scopeOf(), { 'ad4m-host-shim.mjs': 'https://cdn.example/adam/ad4m-host-shim.mjs' });
    assert.equal(hostShimUrl(base).href, 'https://cdn.example/adam/ad4m-host-shim.mjs');
  } finally {
    delete globalThis.__ad4mHostShimUrl;
  }
});
