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
});

test('a browser preflight is allowed from any origin', async () => {
  const answer = await call({ STORE: bucket() }, 'OPTIONS', '/');
  assert.equal(answer.status, 204);
  assert.equal(answer.headers.get('access-control-allow-origin'), '*');
});
