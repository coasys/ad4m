// The gateway with the real verifier of identity-wasm, against the shared membrane vectors. It loads
// the built package: run it after `pnpm --filter @coasys/identity-wasm build`, as the CI job
// `integration-tests-identity` does. `gateway.test.mjs` needs no build.
import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { createGateway } from './gateway.js';

const root = new URL('../../', import.meta.url);

// An R2 bucket binding in memory that keeps the custom metadata of each write.
function bucket() {
  const objects = new Map();
  const written = new Map();
  return {
    written,
    async put(key, value, options) {
      if (options?.onlyIf?.etagDoesNotMatch === '*' && objects.has(key)) return null;
      objects.set(key, value);
      written.set(key, options?.customMetadata);
      return { key };
    },
    async get(key) {
      return objects.has(key) ? { body: objects.get(key), httpEtag: `"${key}"` } : null;
    },
  };
}

test('the membrane header the identity-wasm verifier checks passes a write once and not a changed one', async () => {
  const wasmDir = fileURLToPath(new URL('identity-wasm/pkg/', root));
  const identity = await import(`${wasmDir}identity.js`);
  identity.initSync({ module: readFileSync(`${wasmDir}identity_bg.wasm`) });
  const vectors = JSON.parse(readFileSync(new URL('ad4m-identity-core/vectors/membrane.json', root), 'utf8'));
  const vector = vectors.cases.find((c) => c.name === 'a write to the bootstrap store gateway');
  const real = createGateway(identity.verifyMembrane, () => vector.now);
  const env = { STORE: bucket(), STORE_KEYS: vector.storeKeys.join(',') };
  const post = (body, header = vector.header, e = env) =>
    real.fetch(new Request(`https://${vector.aud}/`, { method: 'POST', headers: { 'x-coasys-membrane': header }, body }), e);

  const refused = await post(vector.body.replace('hello world', 'hello there'));
  assert.equal(refused.status, 401);
  assert.deepEqual(await refused.json(), { error: 'membrane-required', reason: 'body' });
  const noHeader = await real.fetch(new Request(`https://${vector.aud}/`, { method: 'POST', body: vector.body }), env);
  assert.equal(noHeader.status, 401);
  assert.deepEqual(await noHeader.json(), { error: 'membrane-required', reason: 'missing' });
  const emptyHeader = await post(vector.body, '');
  assert.equal(emptyHeader.status, 401);
  assert.deepEqual(await emptyHeader.json(), { error: 'membrane-required', reason: 'missing' });
  assert.equal(env.STORE.written.size, 0);

  // A gateway that trusts another store key refuses the pass.
  const otherStore = ['z6MkhdSDimfaZYFctoowpJ37Ft7pBkGYrEDH1HNSnNejNNmA', 'z6MkwFHQTW5aYYm9sHKJVzSvQgL7CrYZVNM3QMKdWvnXxbBR'].find(
    (key) => !vector.storeKeys.includes(key),
  );
  const wrongStore = await post(vector.body, vector.header, { ...env, STORE_KEYS: otherStore });
  assert.equal((await wrongStore.json()).reason, 'pass-signature');

  const stored = await post(vector.body);
  assert.equal(stored.status, 200, await stored.clone().text());
  const { key } = JSON.parse(vector.body);
  assert.equal(env.STORE.written.get(key).writer, vector.result.pass.did);
});
