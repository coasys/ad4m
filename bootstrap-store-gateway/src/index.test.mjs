// The gateway's contract, as the bootstrap languages use it (language-language, neighbourhood-language,
// centralized-file-storage): run with `node --test bootstrap-store-gateway/src/index.test.mjs`.
import { test } from 'node:test';
import assert from 'node:assert/strict';
import gateway from './index.js';

// An R2 bucket binding in memory: `put` with `onlyIf: { etagDoesNotMatch: '*' }` stores only a new key.
function bucket() {
  const objects = new Map();
  return {
    async put(key, value, options) {
      if (options?.onlyIf?.etagDoesNotMatch === '*' && objects.has(key)) return null;
      objects.set(key, value);
      return { key };
    },
    async get(key) {
      if (!objects.has(key)) return null;
      return { body: objects.get(key), httpEtag: `"${key}"` };
    },
  };
}

const origin = 'https://bootstrap-dev.coasys.app';
const call = (env, method, path, body) =>
  gateway.fetch(
    new Request(origin + path, {
      method,
      headers: body ? { 'content-type': 'application/json' } : {},
      body: body ? JSON.stringify(body) : undefined,
    }),
    env,
  );

test('a value is stored once, and its url gives it back as text', async () => {
  const env = { STORE: bucket() };
  const stored = await call(env, 'POST', '/', { key: 'meta-QmA', value: '{"a":1}' });
  assert.equal(stored.status, 200);

  const again = await call(env, 'POST', '/', { key: 'meta-QmA', value: 'other' });
  assert.equal(again.status, 400);
  assert.equal(await again.text(), 'Key already exists');

  const located = await call(env, 'GET', '/?key=meta-QmA');
  assert.equal(located.status, 200);
  const { url } = await located.json();
  assert.equal(url, `${origin}/object/meta-QmA`);

  const object = await call(env, 'GET', new URL(url).pathname);
  assert.equal(object.status, 200);
  assert.equal(object.headers.get('content-type'), 'text/plain;charset=UTF-8');
  assert.equal(await object.text(), '{"a":1}');
});

test('a key that was never stored has a url that answers 404', async () => {
  const env = { STORE: bucket() };
  const { url } = await (await call(env, 'GET', '/?key=QmNone')).json();
  assert.equal((await call(env, 'GET', new URL(url).pathname)).status, 404);
});

test('a body without a string key and value, or a key with other characters, is refused', async () => {
  const env = { STORE: bucket() };
  assert.equal((await call(env, 'POST', '/', { key: 'QmA' })).status, 400);
  assert.equal((await call(env, 'POST', '/', { key: '../x', value: 'v' })).status, 400);
  assert.equal((await call(env, 'GET', '/?key=a/b')).status, 400);
  assert.equal((await call(env, 'GET', '/?key=..')).status, 400);
  assert.equal((await call(env, 'GET', '/object/%E0%A4%A')).status, 400);
});

test('the fallback gateway is followed only to an https url', async (t) => {
  const old = 'https://old-gateway.example';
  t.mock.method(globalThis, 'fetch', async (input) => {
    if (String(input) === `${old}/?key=QmA`) return Response.json({ url: 'http://169.254.169.254/latest' });
    throw new Error(`fetched ${input}`);
  });
  assert.equal((await call({ STORE: bucket(), FALLBACK_GATEWAY: old }, 'GET', '/object/QmA')).status, 404);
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
  // A key the fallback holds is now in this bucket, so it is not stored twice.
  assert.equal((await call(env, 'POST', '/', { key: 'meta-QmOld', value: 'x' })).status, 400);
});

test('without a fallback gateway, a missing key asks no other gateway', async (t) => {
  const fetched = t.mock.method(globalThis, 'fetch', async () => new Response('', { status: 500 }));
  assert.equal((await call({ STORE: bucket() }, 'GET', '/object/QmNone')).status, 404);
  assert.equal(fetched.mock.callCount(), 0);
});

test('a browser preflight is allowed from any origin', async () => {
  const answer = await call({ STORE: bucket() }, 'OPTIONS', '/');
  assert.equal(answer.status, 204);
  assert.equal(answer.headers.get('access-control-allow-origin'), '*');
});
