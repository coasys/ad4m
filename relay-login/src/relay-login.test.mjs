// The relay-login contract, with a verifier and a minter that stand in for identity-wasm. No build
// needed. The real ones run in `wasm.test.mjs`.
import { test } from 'node:test';
import assert from 'node:assert/strict';
import { createRelayLogin } from './relay-login.js';

const origin = 'https://relay-dev.coasys.app';
const DID = 'did:scid:coasys:1:QmMember';
const NOW = 1_800_000_000;
const PASS_EXP = NOW + 3300;
const LOGIN_END = NOW + 12 * 60 * 60;
const ENV = {
  STORE_KEYS: 'z6MkStoreOne, z6MkStoreTwo',
  TURN_URLS: 'turn:turn.example.org:3478?transport=udp, turns:turn.example.org:443?transport=tcp',
  TURN_SECRET: 'the-shared-secret',
};
const MEMBRANE = 'x-coasys-membrane';

// A verifier that records what it was asked and passes, and one that refuses with a reason, as the
// verifier of identity-wasm does.
function accepting() {
  const asked = [];
  const verify = (...args) => {
    asked.push(args);
    return { did: DID, key: 'z6MkDevice', exp: PASS_EXP };
  };
  verify.asked = asked;
  return verify;
}
const refusing = (reason) => () => {
  throw { code: 'membrane-required', reason };
};
// A minter that shows its inputs in its output, so a test sees what the handler passed in.
const minting = (secret, member, expiry) => ({ username: `${expiry}:${member}`, credential: `mac(${secret})` });

const login = (verify = accepting(), mint = minting) => createRelayLogin(verify, mint, () => NOW);
const post = (service, env = ENV, { headers = { [MEMBRANE]: 'header' }, path = '/v1/login', method = 'POST', body } = {}) =>
  service.fetch(new Request(origin + path, { method, headers, body }), env);

test('a valid membrane gets the relay entry whose login lasts 12 hours, not as long as the pass', async () => {
  const answer = await post(login());
  assert.equal(answer.status, 200);
  assert.equal(answer.headers.get('content-type'), 'application/json');
  assert.equal(answer.headers.get('cache-control'), 'no-store');
  assert.deepEqual(await answer.json(), {
    iceServers: [
      {
        urls: ['turn:turn.example.org:3478?transport=udp', 'turns:turn.example.org:443?transport=tcp'],
        username: `${LOGIN_END}:${DID}`,
        credential: 'mac(the-shared-secret)',
      },
    ],
    expiresAt: LOGIN_END,
  });
  assert.notEqual(LOGIN_END, PASS_EXP);
});

test('the membrane is checked for this host, a POST to /v1/login, an empty body, the clock and the store keys', async () => {
  const verify = accepting();
  await post(login(verify), ENV, { body: 'ignored' });
  assert.equal(verify.asked.length, 1);
  const [header, aud, method, path, body, now, keys] = verify.asked[0];
  assert.equal(header, 'header');
  assert.equal(aud, 'relay-dev.coasys.app');
  assert.equal(method, 'POST');
  assert.equal(path, '/v1/login');
  assert.equal(body.length, 0);
  assert.equal(now, NOW);
  assert.deepEqual(keys, ['z6MkStoreOne', 'z6MkStoreTwo']);
});

test('the audience is the host with its port, as a client names it', async () => {
  const verify = accepting();
  await login(verify).fetch(new Request('http://127.0.0.1:8788/v1/login', { method: 'POST', headers: { [MEMBRANE]: 'h' } }), ENV);
  assert.equal(verify.asked[0][1], '127.0.0.1:8788');
});

test('a refused membrane answers 401 with the reason, and mints nothing', async () => {
  let minted = 0;
  const mint = (...args) => {
    minted += 1;
    return minting(...args);
  };
  for (const reason of ['pass-expired', 'audience', 'request-signature']) {
    const answer = await post(login(refusing(reason), mint));
    assert.equal(answer.status, 401);
    assert.deepEqual(await answer.json(), { error: 'membrane-required', reason });
  }
  assert.equal(minted, 0);
});

test('a missing or empty header is refused as missing, without a check', async () => {
  const verify = accepting();
  for (const headers of [{}, { [MEMBRANE]: '' }]) {
    const answer = await post(login(verify), ENV, { headers });
    assert.equal(answer.status, 401);
    assert.deepEqual(await answer.json(), { error: 'membrane-required', reason: 'missing' });
  }
  assert.equal(verify.asked.length, 0);
});

test('a verifier that throws something else is refused as malformed', async () => {
  const answer = await post(
    login(() => {
      throw new Error('boom');
    }),
  );
  assert.equal(answer.status, 401);
  assert.deepEqual(await answer.json(), { error: 'membrane-required', reason: 'malformed' });
});

test('without TURN_URLS or TURN_SECRET the service runs no relay and checks nothing', async () => {
  const verify = accepting();
  const without = [{ TURN_URLS: undefined }, { TURN_URLS: ' , ' }, { TURN_SECRET: undefined }, { TURN_SECRET: '' }];
  for (const missing of without) {
    const answer = await post(login(verify), { ...ENV, ...missing });
    assert.equal(answer.status, 404);
    assert.deepEqual(await answer.json(), { error: 'no-relay' });
  }
  assert.equal(verify.asked.length, 0);
});

test('a refusal and a missing relay never carry the secret', async () => {
  for (const answer of [
    await post(login(refusing('body'))),
    await post(login(), ENV, { headers: {} }),
    await post(login(), { ...ENV, TURN_URLS: '' }),
  ]) {
    assert.ok(!(await answer.text()).includes(ENV.TURN_SECRET));
  }
});

test('other routes and methods are refused, and OPTIONS answers the CORS preflight', async () => {
  const service = login();
  assert.equal((await post(service, ENV, { path: '/' })).status, 404);
  assert.equal((await post(service, ENV, { path: '/v1/turn' })).status, 404);
  const get = await post(service, ENV, { method: 'GET' });
  assert.equal(get.status, 405);
  assert.equal(get.headers.get('allow'), 'POST, OPTIONS');
  const preflight = await post(service, ENV, { method: 'OPTIONS' });
  assert.equal(preflight.status, 204);
  assert.match(preflight.headers.get('access-control-allow-headers'), /x-coasys-membrane/);
  assert.equal(preflight.headers.get('access-control-allow-origin'), '*');
  assert.match(preflight.headers.get('access-control-allow-methods'), /POST/);
});

test('every answer carries the CORS headers, so a web app reads a refusal too', async () => {
  for (const answer of [await post(login()), await post(login(refusing('body'))), await post(login(), { ...ENV, TURN_SECRET: '' })]) {
    assert.equal(answer.headers.get('access-control-allow-origin'), '*');
  }
});
