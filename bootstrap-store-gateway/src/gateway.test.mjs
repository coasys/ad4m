// The gateway's contract, as the bootstrap languages use it (language-language, neighbourhood-language,
// centralized-file-storage): run with `node --test bootstrap-store-gateway/src/` after
// `pnpm --filter @coasys/identity-wasm build` (the membrane test loads the built package).
import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { createGateway, MAX_BODY_BYTES, MAX_VALUE_BYTES } from './gateway.js';
import { contentHash, legacyContentHash } from './content-hash.js';

const root = new URL('../../', import.meta.url);

// An R2 bucket binding in memory: `put` with `onlyIf: { etagDoesNotMatch: '*' }` stores only a new key.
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
      if (!objects.has(key)) return null;
      return { body: objects.get(key), httpEtag: `"${key}"` };
    },
  };
}

const origin = 'https://bootstrap-dev.coasys.app';
const WRITER = 'did:scid:coasys:1:QmWriter';
// A membrane check that passes, and one that refuses with a reason, as the verifier of identity-wasm does.
const accepting = () => ({ did: WRITER, key: 'z6MkWriter', exp: 1 });
const refusing = (reason) => () => {
  throw { code: 'membrane-required', reason };
};

// Any header text: the verifier of these tests is a function that does not read it.
const MEMBRANE = 'x-coasys-membrane';
const gateway = createGateway(accepting);
const call = (env, method, path, body, g = gateway) =>
  g.fetch(
    new Request(origin + path, {
      method,
      headers: body ? { 'content-type': 'application/json', [MEMBRANE]: 'header' } : {},
      body: body ? JSON.stringify(body) : undefined,
    }),
    env,
  );

test('a value is stored once under its content address, and its url gives it back as text', async () => {
  const env = { STORE: bucket() };
  const value = '{"a":1}';
  const key = await contentHash(value);
  const stored = await call(env, 'POST', '/', { key, value });
  assert.equal(stored.status, 200);

  const again = await call(env, 'POST', '/', { key, value });
  assert.equal(again.status, 400);
  assert.equal(await again.text(), 'Key already exists');

  const located = await call(env, 'GET', `/?key=${key}`);
  assert.equal(located.status, 200);
  const { url } = await located.json();
  assert.equal(url, `${origin}/object/${key}`);

  const object = await call(env, 'GET', new URL(url).pathname);
  assert.equal(object.status, 200);
  assert.equal(object.headers.get('content-type'), 'text/plain;charset=UTF-8');
  assert.equal(await object.text(), value);
});

test('the writer of a value is kept as object metadata and never served', async () => {
  const env = { STORE: bucket() };
  const value = 'bundle';
  const key = await contentHash(value);
  assert.equal((await call(env, 'POST', '/', { key, value })).status, 200);
  assert.deepEqual(env.STORE.written.get(key), { writer: WRITER });
  const served = await call(env, 'GET', `/object/${key}`);
  assert.equal(await served.text(), value);
  assert.ok(![...served.headers.keys()].some((name) => served.headers.get(name).includes(WRITER)));
});

test('a write without a valid membrane is 401 membrane-required with the reason, and stores nothing', async () => {
  const env = { STORE: bucket() };
  const value = 'bundle';
  const key = await contentHash(value);
  const denied = createGateway(refusing('pass-signature'));
  const answer = await call(env, 'POST', '/', { key, value }, denied);
  assert.equal(answer.status, 401);
  assert.equal(answer.headers.get('content-type'), 'application/json');
  assert.deepEqual(await answer.json(), { error: 'membrane-required', reason: 'pass-signature' });
  assert.equal(env.STORE.written.size, 0);
  // A verifier that fails in another way is a refusal too.
  const broken = createGateway(() => {
    throw new Error('boom');
  });
  const other = await call(env, 'POST', '/', { key, value }, broken);
  assert.equal(other.status, 401);
  assert.equal((await other.json()).reason, 'malformed');
  // A write with no header is `missing`, and the verifier is not asked.
  const verifier = [];
  const silent = createGateway((...args) => verifier.push(args));
  const none = await silent.fetch(new Request(`${origin}/`, { method: 'POST', body: JSON.stringify({ key, value }) }), env);
  assert.equal(none.status, 401);
  assert.deepEqual(await none.json(), { error: 'membrane-required', reason: 'missing' });
  assert.equal(verifier.length, 0);
});

test('the verifier gets this gateway host, the method, the path, the body bytes, the time and the store keys', async () => {
  const seen = [];
  const spy = createGateway((...args) => {
    seen.push(args);
    return accepting();
  }, () => 1_800_000_000);
  const value = 'v';
  const key = await contentHash(value);
  const body = JSON.stringify({ key, value });
  const request = new Request(`${origin}/`, {
    method: 'POST',
    headers: { 'x-coasys-membrane': 'header-text' },
    body,
  });
  await spy.fetch(request, { STORE: bucket(), STORE_KEYS: ' z6MkA, z6MkB ,' });
  assert.equal(seen.length, 1);
  const [header, aud, method, path, bytes, now, keys] = seen[0];
  assert.deepEqual([header, aud, method, path, now, keys], ['header-text', 'bootstrap-dev.coasys.app', 'POST', '/', 1_800_000_000, ['z6MkA', 'z6MkB']]);
  assert.equal(new TextDecoder().decode(bytes), body);
});

test('the membrane header the identity-wasm verifier checks passes a write once and not a changed one', async () => {
  const wasmDir = fileURLToPath(new URL('identity-wasm/pkg/', root));
  const identity = await import(`${wasmDir}identity.js`);
  identity.initSync({ module: readFileSync(`${wasmDir}identity_bg.wasm`) });
  const vectors = JSON.parse(readFileSync(new URL('ad4m-identity-core/vectors/membrane.json', root), 'utf8'));
  const vector = vectors.cases.find((c) => c.name === 'a write to the bootstrap store gateway');
  const real = createGateway(identity.verifyMembrane, () => vector.now);
  const env = { STORE: bucket(), STORE_KEYS: vector.storeKeys.join(',') };
  const post = (body, header = vector.header) =>
    real.fetch(new Request(`https://${vector.aud}/`, { method: 'POST', headers: { 'x-coasys-membrane': header }, body }), env);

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

  const stored = await post(vector.body);
  assert.equal(stored.status, 200, await stored.clone().text());
  const { key } = JSON.parse(vector.body);
  assert.equal(env.STORE.written.get(key).writer, vector.result.pass.did);
  // The pass names another store: no write.
  const elsewhere = { ...env, STORE_KEYS: 'z6MkhdSDimfaZYFctoowpJ37Ft7pBkGYrEDH1HNSnNejNNmA' === vector.storeKeys[0] ? 'z6MkwFHQTW5aYYm9sHKJVzSvQgL7CrYZVNM3QMKdWvnXxbBR' : 'z6MkhdSDimfaZYFctoowpJ37Ft7pBkGYrEDH1HNSnNejNNmA' };
  const wrongStore = await real.fetch(new Request(`https://${vector.aud}/`, { method: 'POST', headers: { 'x-coasys-membrane': vector.header }, body: vector.body }), elsewhere);
  assert.equal((await wrongStore.json()).reason, 'pass-signature');
});

test('a key that was never stored has a url that answers 404', async () => {
  const env = { STORE: bucket() };
  const { url } = await (await call(env, 'GET', '/?key=QmNone')).json();
  assert.equal((await call(env, 'GET', new URL(url).pathname)).status, 404);
});

test('a key must be the content address of its value, or of the data of the expression that is its value', async () => {
  const env = { STORE: bucket() };
  const neighbourhood = { linkLanguage: 'bafkA', meta: { links: [] } };
  const expression = JSON.stringify({ author: 'did:key:z', data: neighbourhood, proof: { signature: 's' } });
  const address = await contentHash(JSON.stringify(neighbourhood));
  assert.equal((await call(env, 'POST', '/', { key: address, value: expression })).status, 200);

  const wrong = await call(env, 'POST', '/', { key: await contentHash('other'), value: expression });
  assert.equal(wrong.status, 400);
  assert.equal(await wrong.text(), 'Key is not the content address of the value');

  // A legacy address is checked the same way.
  const legacy = await legacyContentHash('old bundle');
  assert.equal((await call(env, 'POST', '/', { key: legacy, value: 'old bundle' })).status, 200);
  assert.equal((await call(env, 'POST', '/', { key: legacy.slice(0, -1) + 'x', value: 'old bundle' })).status, 400);

  // A meta key names the address of its language; its value is not checked against it.
  assert.equal((await call(env, 'POST', '/', { key: `meta-${address}`, value: '{"meta":true}' })).status, 200);
  // Other keys are not stored.
  for (const key of ['meta-QmA', 'QmA', 'probe-1', 'meta-', 'bafk']) {
    assert.equal((await call(env, 'POST', '/', { key, value: 'v' })).status, 400, key);
  }
});

test('a value over the largest file a person attaches (7 MiB as base64) is 413, and a larger body is refused unread', async () => {
  const env = { STORE: bucket() };
  assert.equal(MAX_VALUE_BYTES, 10 * 1024 * 1024);
  assert.ok(MAX_VALUE_BYTES >= Math.ceil(((7 * 1024 * 1024) / 3) * 4));
  const value = 'a'.repeat(MAX_VALUE_BYTES + 1);
  assert.equal((await call(env, 'POST', '/', { key: await contentHash(value), value })).status, 413);
  const exact = 'b'.repeat(MAX_VALUE_BYTES);
  assert.equal((await call(env, 'POST', '/', { key: await contentHash(exact), value: exact })).status, 200);
  const huge = new Request(`${origin}/`, { method: 'POST', headers: { [MEMBRANE]: 'header', 'content-length': String(64 * 1024 * 1024) }, body: '{}' });
  assert.equal((await gateway.fetch(huge, env)).status, 413);
});

test('a body without a string key and value, or a key with other characters, is refused', async () => {
  const env = { STORE: bucket() };
  assert.equal((await call(env, 'POST', '/', { key: 'QmA' })).status, 400);
  assert.equal((await call(env, 'POST', '/', { key: '../x', value: 'v' })).status, 400);
  const notJson = await gateway.fetch(new Request(`${origin}/`, { method: 'POST', headers: { [MEMBRANE]: 'header' }, body: 'nope' }), env);
  assert.equal(notJson.status, 400);
  assert.equal((await call(env, 'GET', '/?key=a/b')).status, 400);
  assert.equal((await call(env, 'GET', '/?key=..')).status, 400);
  assert.equal((await call(env, 'GET', '/object/%E0%A4%A')).status, 400);
});

test('the fallback gateway is followed only to https on its own host or R2', async (t) => {
  const old = 'https://old-gateway.example';
  const answers = {
    QmA: 'http://169.254.169.254/latest',
    QmB: 'https://elsewhere.example/QmB',
    QmC: 'https://abc.r2.cloudflarestorage.com/bucket/QmC?X-Amz-Signature=s',
  };
  t.mock.method(globalThis, 'fetch', async (input) => {
    const href = String(input);
    const key = new URL(href).searchParams.get('key');
    if (href.startsWith(`${old}/?key=`)) return Response.json({ url: answers[key] });
    if (href === answers.QmC) return new Response('from R2');
    throw new Error(`fetched ${href}`);
  });
  const env = { STORE: bucket(), FALLBACK_GATEWAY: old };
  assert.equal((await call(env, 'GET', '/object/QmA')).status, 404);
  assert.equal((await call(env, 'GET', '/object/QmB')).status, 404);
  assert.equal(await (await call(env, 'GET', '/object/QmC')).text(), 'from R2');
});

test('only the replace token replaces an existing key, and it needs no membrane', async () => {
  const env = { STORE: bucket(), REPLACE_TOKEN: 'secret' };
  const value = 'the real value';
  const key = await contentHash(value);
  const post = (body, authorization, g = gateway) =>
    g.fetch(
      new Request(`${origin}/`, {
        method: 'POST',
        headers: { 'content-type': 'application/json', [MEMBRANE]: 'header', ...(authorization ? { authorization } : {}) },
        body: JSON.stringify(body),
      }),
      env,
    );
  // The key holds its value. A repair with the token writes the same address again, with no membrane.
  assert.equal((await post({ key, value })).status, 200);
  assert.equal((await post({ key, value }, 'Bearer wrong')).status, 400);
  const denied = createGateway(refusing('missing'));
  assert.equal((await post({ key, value }, 'Bearer wrong', denied)).status, 401);
  assert.equal((await post({ key, value }, 'Bearer secret', denied)).status, 200);
  assert.equal(env.STORE.written.get(key).writer, 'replace-token');
  // The replaced value is still the address's value.
  assert.equal((await post({ key, value: 'another' }, 'Bearer secret', denied)).status, 400);
  // Without a configured token, no header replaces a key.
  const open = { STORE: bucket() };
  await call(open, 'POST', '/', { key, value });
  const replaced = await gateway.fetch(
    new Request(`${origin}/`, { method: 'POST', headers: { authorization: 'Bearer ', [MEMBRANE]: 'header' }, body: JSON.stringify({ key, value }) }),
    open,
  );
  assert.equal(replaced.status, 400);
});

test('a key only the fallback gateway holds is read from it once, then served from this bucket', async (t) => {
  const old = 'https://old-gateway.example';
  const asked = [];
  t.mock.method(globalThis, 'fetch', async (input) => {
    const href = String(input);
    asked.push(href);
    if (href === `${old}/?key=meta-QmOld`) return Response.json({ url: `${old}/signed/meta-QmOld` });
    if (href === `${old}/signed/meta-QmOld`) return new Response('{"old":true}');
    if (href === `${old}/?key=QmNone`) return Response.json({ url: `${old}/signed/QmNone` });
    return new Response('missing', { status: 404 });
  });
  const env = { STORE: bucket(), FALLBACK_GATEWAY: `${old}/` };

  const first = await call(env, 'GET', '/object/meta-QmOld');
  assert.equal(first.status, 200);
  assert.equal(await first.text(), '{"old":true}');
  const again = await call(env, 'GET', '/object/meta-QmOld');
  assert.equal(await again.text(), '{"old":true}');
  assert.equal(asked.filter((href) => href.includes('meta-QmOld')).length, 2, 'the second read comes from this bucket');

  assert.equal((await call(env, 'GET', '/object/QmNone')).status, 404);
  assert.equal(env.STORE.written.get('meta-QmOld').writer, 'fallback');
});

test('without a fallback gateway, a missing key asks no other gateway', async (t) => {
  const fetched = t.mock.method(globalThis, 'fetch', async () => new Response('', { status: 500 }));
  assert.equal((await call({ STORE: bucket() }, 'GET', '/object/QmNone')).status, 404);
  assert.equal(fetched.mock.callCount(), 0);
});

test('a browser preflight is allowed from any origin and may carry the membrane header', async () => {
  const answer = await call({ STORE: bucket() }, 'OPTIONS', '/');
  assert.equal(answer.status, 204);
  assert.equal(answer.headers.get('access-control-allow-origin'), '*');
  assert.match(answer.headers.get('access-control-allow-headers'), /x-coasys-membrane/);
});

test('the content addresses match the vectors of the runtime', async () => {
  const vectors = JSON.parse(readFileSync(new URL('ad4m-ldk/js/test/hash-vectors.json', root), 'utf8'));
  assert.ok(vectors.cidv1.length > 0 && vectors.legacy.length > 0);
  for (const v of vectors.cidv1) assert.equal(await contentHash(v.input), v.output, v.name);
  for (const v of vectors.legacy) assert.equal(await legacyContentHash(v.input), v.output, v.name);
});

// A request whose body must stay unread: reading it fails the test.
const unread = (headers) => ({
  method: 'POST',
  url: `${origin}/`,
  headers: new Headers(headers),
  arrayBuffer: async () => assert.fail('the body was read'),
});

test('a write with no membrane header and no replace token is refused before its body is read', async () => {
  const env = { STORE: bucket(), REPLACE_TOKEN: 'secret' };
  const verifier = [];
  const silent = createGateway((...args) => verifier.push(args));
  for (const headers of [{ 'content-length': '10' }, { authorization: 'Bearer wrong', 'content-length': '10' }]) {
    const answer = await silent.fetch(unread(headers), env);
    assert.equal(answer.status, 401);
    assert.deepEqual(await answer.json(), { error: 'membrane-required', reason: 'missing' });
  }
  assert.equal(verifier.length, 0);
  // Too large and no membrane: the 401 comes first, and the body is still unread.
  const large = await silent.fetch(unread({ 'content-length': String(MAX_BODY_BYTES + 1) }), env);
  assert.equal(large.status, 401);
});

test('a content-length above the largest body of a MAX_VALUE_BYTES value is 413 before its body is read', async () => {
  const env = { STORE: bucket(), REPLACE_TOKEN: 'secret' };
  const verifier = [];
  const spy = createGateway((...args) => verifier.push(args));
  const tooLarge = String(MAX_BODY_BYTES + 1);
  const withMembrane = await spy.fetch(unread({ [MEMBRANE]: 'header', 'content-length': tooLarge }), env);
  assert.equal(withMembrane.status, 413);
  const withToken = await spy.fetch(unread({ authorization: 'Bearer secret', 'content-length': tooLarge }), env);
  assert.equal(withToken.status, 413);
  assert.equal(verifier.length, 0);
  assert.equal(env.STORE.written.size, 0);
});
