// The brotli fallback of the language Worker (web-executor/js/brotli-shim.ts) speaks Node's
// brotli: what the shim writes, Node's zlib reads, and the other way round. A browser peer seals
// commit batches with the shim; a Node peer opens them with zlib (and seals its own with zlib).
//
//   (cd web-executor/js && npm ci)    # once: brotli-wasm
//   node --test tests/web-executor/brotli-shim.test.mjs

import test from 'node:test';
import assert from 'node:assert/strict';
import { createRequire } from 'node:module';
import { brotliCompressSync, brotliDecompressSync } from 'node:zlib';
import { randomBytes } from 'node:crypto';
import { fileURLToPath } from 'node:url';
import path from 'node:path';
import { hasNativeBrotli, installBrotliShim } from '../../web-executor/js/brotli-shim.ts';

const here = path.dirname(fileURLToPath(import.meta.url));
const require = createRequire(path.join(here, '../../web-executor/js/package.json'));
const brotliWasm = require('brotli-wasm'); // the Node build of the same Wasm the browser loads

/** A scope like Chromium's: CompressionStream without brotli. */
function chromiumLike() {
  const refuse = (Native) => class extends Native {
    constructor(format) {
      if (format === 'brotli') throw new TypeError(`Unsupported compression format: 'brotli'`);
      super(format);
    }
  };
  return { CompressionStream: refuse(CompressionStream), DecompressionStream: refuse(DecompressionStream) };
}

async function pipe(stream, chunks) {
  const writer = stream.writable.getWriter();
  const read = new Response(stream.readable).arrayBuffer();
  const written = (async () => {
    for (const chunk of chunks) await writer.write(chunk);
    await writer.close();
  })();
  const [, out] = await Promise.all([written, read]);
  return new Uint8Array(out);
}

const payloads = {
  empty: new Uint8Array(0),
  json: new TextEncoder().encode(JSON.stringify({ additions: Array.from({ length: 200 }, (_, i) => ({ source: `test://s/${i}`, target: 'literal://string:x' })) })),
  random: randomBytes(70_000),
};

function shimmed() {
  let loads = 0;
  const scope = chromiumLike();
  assert.equal(hasNativeBrotli(scope), false);
  assert.equal(installBrotliShim(scope, async () => { loads++; return brotliWasm; }), true);
  assert.equal(hasNativeBrotli(scope), true);
  return { scope, loads: () => loads };
}

test('no shim where brotli is native (Node)', () => {
  const scope = { CompressionStream, DecompressionStream };
  assert.equal(installBrotliShim(scope, async () => assert.fail('loaded')), false);
  assert.equal(scope.CompressionStream, CompressionStream);
});

for (const [name, data] of Object.entries(payloads)) {
  test(`shim → Node zlib: ${name}`, async () => {
    const { scope } = shimmed();
    // Split into chunks: the shim collects them before it compresses.
    const chunks = [data.subarray(0, 7), data.subarray(7, 4000), data.subarray(4000)];
    const sealed = await pipe(new scope.CompressionStream('brotli'), chunks);
    assert.deepEqual(new Uint8Array(brotliDecompressSync(sealed)), new Uint8Array(data));
  });

  test(`Node zlib → shim: ${name}`, async () => {
    const { scope } = shimmed();
    const sealed = new Uint8Array(brotliCompressSync(data));
    const opened = await pipe(new scope.DecompressionStream('brotli'), [sealed.subarray(0, 3), sealed.subarray(3)]);
    assert.deepEqual(opened, new Uint8Array(data));
  });

  test(`shim → Node's native DecompressionStream: ${name}`, async () => {
    const { scope } = shimmed();
    const sealed = await pipe(new scope.CompressionStream('brotli'), [data]);
    assert.deepEqual(await pipe(new DecompressionStream('brotli'), [sealed]), new Uint8Array(data));
  });
}

test('other formats stay native; the Wasm loads once, on the first brotli stream', async () => {
  const { scope, loads } = shimmed();
  const gz = await pipe(new scope.CompressionStream('gzip'), [payloads.json]);
  assert.equal(loads(), 0);
  assert.ok(new scope.CompressionStream('gzip') instanceof CompressionStream);
  assert.deepEqual(await pipe(new scope.DecompressionStream('gzip'), [gz]), payloads.json);
  await pipe(new scope.CompressionStream('brotli'), [payloads.json]);
  await pipe(new scope.CompressionStream('brotli'), [payloads.json]);
  assert.equal(loads(), 1);
  assert.throws(() => new scope.CompressionStream('nope'), TypeError);
});

test('corrupt brotli input fails the stream', async () => {
  const { scope } = shimmed();
  await assert.rejects(pipe(new scope.DecompressionStream('brotli'), [new Uint8Array([1, 2, 3, 4])]));
});
