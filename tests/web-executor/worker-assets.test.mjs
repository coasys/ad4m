// worker-assets.ts: the real URL of each file the Worker's script would resolve beside itself,
// for when the script is a blob: URL — Connect's way of running a package or cross-origin
// worker.js. A blob: URL cannot be a base (`new URL(name, 'blob:…')` throws), so nothing may
// resolve against `import.meta.url` there: the Wasm URLs go to their init calls explicitly and
// the host shim is made per language key, with the key in the module source.
//
//   node --test tests/web-executor/worker-assets.test.mjs

import test from 'node:test';
import assert from 'node:assert/strict';
import { resolveObjectURL } from 'node:buffer';
import { workerAssets, HOST_SHIM_FILE } from '../../web-executor/js/worker-assets.ts';

const BLOB_SCRIPT = 'blob:https://app.example/7b0c1e9a-0000-4000-8000-000000000000';

test('a blob: URL is no base: resolving a file against the Worker script throws', () => {
  // What the glue's default `new URL('web_executor_bg.wasm', import.meta.url)` does in a blob Worker.
  assert.throws(() => new URL('web_executor_bg.wasm', BLOB_SCRIPT), TypeError);
});

test('with assets, a file URL is the asset, and the base is never resolved', () => {
  const assets = workerAssets({ 'web_executor_bg.wasm': 'blob:https://app.example/wasm-blob' });
  const url = assets.url('web_executor_bg.wasm', () => new URL('web_executor_bg.wasm', BLOB_SCRIPT));
  assert.equal(url.href, 'blob:https://app.example/wasm-blob');
});

test('without assets, a file URL is resolved beside the script', () => {
  const assets = workerAssets(undefined);
  const url = assets.url('web_executor_bg.wasm', () => new URL('web_executor_bg.wasm', 'https://app.example/adam/worker.js'));
  assert.equal(url.href, 'https://app.example/adam/web_executor_bg.wasm');
});

test('a file the assets do not name is an error, not a blob-relative guess', () => {
  const assets = workerAssets({ 'ad4m-host-shim.mjs': 'blob:https://app.example/shim' });
  assert.throws(() => assets.url('web_executor_bg.wasm', () => new URL('web_executor_bg.wasm', BLOB_SCRIPT)), /web_executor_bg\.wasm/);
});

const SHIM_SOURCE = `const HOST_KEY = typeof __AD4M_HOST_KEY__ !== 'undefined' ? __AD4M_HOST_KEY__ : new URL(import.meta.url).searchParams.get('key')\nexport const key = () => HOST_KEY\n`;

test('with assets, each language key gets its own JS blob of the shim, key in the source, no query', async () => {
  const shimBlob = URL.createObjectURL(new Blob([SHIM_SOURCE], { type: 'text/javascript' }));
  let fetched = 0;
  const fetchImpl = async (url) => { fetched++; assert.equal(String(url), shimBlob); return new Response(SHIM_SOURCE); };
  const assets = workerAssets({ [HOST_SHIM_FILE]: shimBlob }, fetchImpl);
  const base = () => { throw new Error('the base must not be resolved') };

  const a = await assets.hostShimUrl('QmA"b', base);
  const b = await assets.hostShimUrl('QmB', base);
  assert.match(a, /^blob:/);
  assert.notEqual(a, b);
  assert.equal(new URL(a).search, '');
  const blob = resolveObjectURL(a);
  assert.equal(blob.type, 'text/javascript');
  const text = await blob.text();
  assert.ok(text.startsWith(`const __AD4M_HOST_KEY__ = ${JSON.stringify('QmA"b')};\n`));
  assert.ok(text.endsWith(SHIM_SOURCE));
  assert.equal(fetched, 1, 'the shim source is fetched once');
});

test('the per-key shim module answers its own key', async () => {
  // The source made for a key, run as a module (a data: URL here; a blob: in the browser).
  const shimBlob = URL.createObjectURL(new Blob([SHIM_SOURCE], { type: 'text/javascript' }));
  const assets = workerAssets({ [HOST_SHIM_FILE]: shimBlob }, async () => new Response(SHIM_SOURCE));
  const url = await assets.hostShimUrl('QmKey', () => fail());
  const text = await resolveObjectURL(url).text();
  const mod = await import(`data:text/javascript,${encodeURIComponent(text)}`);
  assert.equal(mod.key(), 'QmKey');
});

test('without assets, the shim is the file beside the script, keyed by ?key=', async () => {
  const assets = workerAssets(undefined);
  const url = await assets.hostShimUrl('QmA', () => new URL('./ad4m-host-shim.mjs', 'https://app.example/adam/worker.js'));
  assert.equal(url, 'https://app.example/adam/ad4m-host-shim.mjs?key=QmA');
});
