// The relay-login service with the real identity-wasm: the verifier against the shared membrane
// vectors, and the minter against the OpenSSL vector of `ad4m-identity-core`. It loads the built
// package: run it after `pnpm --filter @coasys/identity-wasm build`, as the CI job
// `integration-tests-identity` does. `relay-login.test.mjs` needs no build.
import { test } from 'node:test';
import assert from 'node:assert/strict';
import { createHmac } from 'node:crypto';
import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { createRelayLogin } from './relay-login.js';

const root = new URL('../../', import.meta.url);
const wasmDir = fileURLToPath(new URL('identity-wasm/pkg/', root));
const identity = await import(`${wasmDir}identity.js`);
identity.initSync({ module: readFileSync(`${wasmDir}identity_bg.wasm`) });
const vectors = JSON.parse(readFileSync(new URL('ad4m-identity-core/vectors/membrane.json', root), 'utf8'));
const vector = vectors.cases.find((c) => c.name === 'a login at the relay-login service');
const SECRET = 'ad4m-test-turn-secret';
const URLS = 'turn:turn.example.org:3478?transport=udp';

test('the minter gives the OpenSSL vector of the core crate', () => {
  const minted = identity.turnCredential(SECRET, 'did:key:z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK', 1_893_456_000);
  assert.deepEqual(minted, {
    username: '1893456000:did:key:z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK',
    credential: 'Yzlo4quu5TmWyV0SGeso8UZ3SoA=',
  });
});

test('the minter refuses an expiry that is no safe integer', () => {
  for (const bad of [-1, 1.5, Number.NaN, 2 ** 60]) assert.throws(() => identity.turnCredential(SECRET, 'm', bad));
});

test('the membrane header of the shared vector gets a login that lasts 12 hours from now, and a changed one gets none', async () => {
  const service = createRelayLogin(identity.verifyMembrane, identity.turnCredential, () => vector.now);
  const env = { STORE_KEYS: vector.storeKeys.join(','), TURN_URLS: URLS, TURN_SECRET: SECRET };
  const ask = (headers, e = env, path = vector.path) =>
    service.fetch(new Request(`https://${vector.aud}${path}`, { method: 'POST', headers }), e);

  const granted = await ask({ 'x-coasys-membrane': vector.header });
  assert.equal(granted.status, 200, await granted.clone().text());
  const grant = await granted.json();
  const { did, exp } = vector.result.pass;
  const end = vector.now + 12 * 60 * 60;
  assert.notEqual(end, exp);
  assert.equal(grant.expiresAt, end);
  assert.equal(grant.iceServers.length, 1);
  const [entry] = grant.iceServers;
  assert.deepEqual(entry.urls, [URLS]);
  assert.equal(entry.username, `${end}:${did}`);
  // coturn's check, written out: base64(HMAC-SHA1(secret, username)).
  assert.equal(entry.credential, createHmac('sha1', SECRET).update(entry.username).digest('base64'));

  // Another path, another service's pass, no header: each is a refusal with the verifier's reason.
  const otherPath = await ask({ 'x-coasys-membrane': vector.header }, env, '/v1/other');
  assert.equal(otherPath.status, 404);
  const otherStore = ['z6MkhdSDimfaZYFctoowpJ37Ft7pBkGYrEDH1HNSnNejNNmA', 'z6MkwFHQTW5aYYm9sHKJVzSvQgL7CrYZVNM3QMKdWvnXxbBR'].find(
    (key) => !vector.storeKeys.includes(key),
  );
  const wrongStore = await ask({ 'x-coasys-membrane': vector.header }, { ...env, STORE_KEYS: otherStore });
  assert.equal(wrongStore.status, 401);
  assert.deepEqual(await wrongStore.json(), { error: 'membrane-required', reason: 'pass-signature' });
  const stale = createRelayLogin(identity.verifyMembrane, identity.turnCredential, () => vector.now + 100_000);
  const expired = await stale.fetch(new Request(`https://${vector.aud}${vector.path}`, { method: 'POST', headers: { 'x-coasys-membrane': vector.header } }), env);
  assert.equal(expired.status, 401);
  assert.equal((await expired.json()).reason, 'pass-expired');
  const otherHost = await service.fetch(new Request(`https://elsewhere.example${vector.path}`, { method: 'POST', headers: { 'x-coasys-membrane': vector.header } }), env);
  assert.equal((await otherHost.json()).reason, 'audience');
  const none = await ask({});
  assert.deepEqual(await none.json(), { error: 'membrane-required', reason: 'missing' });
});
