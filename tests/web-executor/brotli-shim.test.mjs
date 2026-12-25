// The brotli fallback of the language Worker (web-executor/js/brotli-shim.ts) speaks Node's
// brotli: what the shim writes, Node's zlib reads, and the other way round. A browser peer seals
// commit batches with the shim; a Node peer opens them with zlib (and seals its own with zlib).
//
//   (cd web-executor/js && npm ci)    # once: brotli-wasm
//   node --test tests/web-executor/brotli-shim.test.mjs

import test from 'node:test';
import assert from 'node:assert/strict';
import { createRequire } from 'node:module';
import { brotliCompressSync, brotliDecompressSync, constants as zlibConstants } from 'node:zlib';
import { randomBytes } from 'node:crypto';
import { fileURLToPath } from 'node:url';
import path from 'node:path';
import { DEFAULT_MAX_DECOMPRESSED_BYTES, hasNativeBrotli, installBrotliShim } from '../../web-executor/js/brotli-shim.ts';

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

// A decompression bomb: a few hundred bytes that expand to 256 MiB of zeros.
// Room members hold the key, so one of them can send this. The shim must stop early: when the
// consumer cancels (server-link-language does at 10 MiB) and, without that, at its own cap.
const BOMB_BYTES = 256 * 1024 * 1024;
let bombBytes;
function bomb() {
  // 211 bytes at quality 11 with a 16 MiB window; built once (~9 s), not per test.
  bombBytes ??= new Uint8Array(brotliCompressSync(Buffer.alloc(BOMB_BYTES), {
    params: { [zlibConstants.BROTLI_PARAM_QUALITY]: 11, [zlibConstants.BROTLI_PARAM_LGWIN]: 24 },
  }));
  return bombBytes;
}

/** Reads like encryption.ts's `transform`: cancels once the output passes `limit`. */
async function readUpTo(stream, input, limit) {
  const writer = stream.writable.getWriter();
  writer.write(input).then(() => writer.close()).catch(() => undefined);
  const reader = stream.readable.getReader();
  let produced = 0;
  let peakRss = process.memoryUsage().rss;
  const startRss = peakRss;
  try {
    for (;;) {
      const { done, value } = await reader.read();
      peakRss = Math.max(peakRss, process.memoryUsage().rss);
      if (done) return { produced, error: undefined, rssGrowth: peakRss - startRss };
      produced += value.byteLength;
      if (produced > limit) { await reader.cancel(); return { produced, error: 'cancelled', rssGrowth: peakRss - startRss }; }
    }
  } catch (error) {
    return { produced, error, rssGrowth: peakRss - startRss };
  }
}

test('brotli bomb: the consumer cancel at 10 MiB stops the decompression early', async () => {
  const { scope } = shimmed();
  const input = bomb();
  assert.ok(input.byteLength < 4096, `bomb is ${input.byteLength} bytes`);
  const r = await readUpTo(new scope.DecompressionStream('brotli'), input, 10 * 1024 * 1024);
  console.log(`# bomb ${input.byteLength} B → ${BOMB_BYTES} B; consumer cancel: produced ${r.produced} B, peak RSS growth ${(r.rssGrowth / 1048576).toFixed(1)} MiB`);
  assert.equal(r.error, 'cancelled');
  assert.ok(r.produced <= 10 * 1024 * 1024 + 64 * 1024, `produced ${r.produced}`);
  assert.ok(r.rssGrowth < 100 * 1024 * 1024, `RSS grew ${r.rssGrowth}`);
});

test('brotli bomb: without a consumer cap, the shim cap errors the stream', async () => {
  const scope = chromiumLike();
  installBrotliShim(scope, async () => brotliWasm, false, { maxDecompressedBytes: 16 * 1024 * 1024 });
  const input = bomb();
  const r = await readUpTo(new scope.DecompressionStream('brotli'), input, Infinity);
  console.log(`# bomb, shim cap 16 MiB: produced ${r.produced} B, error ${r.error?.message}, peak RSS growth ${(r.rssGrowth / 1048576).toFixed(1)} MiB`);
  assert.ok(r.error instanceof RangeError, String(r.error));
  assert.ok(r.produced <= 16 * 1024 * 1024, `produced ${r.produced}`);
  assert.ok(r.rssGrowth < 100 * 1024 * 1024, `RSS grew ${r.rssGrowth}`);
});

test('the default shim cap is 32 MiB', async () => {
  const { scope } = shimmed();
  const r = await readUpTo(new scope.DecompressionStream('brotli'), bomb(), Infinity);
  assert.ok(r.error instanceof RangeError, String(r.error));
  assert.ok(r.produced <= DEFAULT_MAX_DECOMPRESSED_BYTES);
});

test('truncated brotli fails the stream', async () => {
  const { scope } = shimmed();
  const sealed = new Uint8Array(brotliCompressSync(payloads.random));
  await assert.rejects(pipe(new scope.DecompressionStream('brotli'), [sealed.subarray(0, sealed.length - 10)]));
});
