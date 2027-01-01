// Relay login: one per universe, the service that gives a vouched identity a login for the universe's
// TURN relay (coturn with `use-auth-secret`).
//   POST /v1/login   empty body, header `X-Coasys-Membrane`
//     -> 200 {"iceServers": [{"urls": [...], "username": "...", "credential": "..."}], "expiresAt": <unix s>}
//     -> 401 {"error": "membrane-required", "reason": "<reason>"}   no valid membrane
//     -> 404 {"error": "no-relay"}                                   TURN_URLS or TURN_SECRET not set
// The membrane (`X-Coasys-Membrane`) is a pass of the universe's identity store for a vouched identity,
// and a request signature by the device key the pass names (`ad4m_identity_core::membrane`). It is
// checked offline: no call to the store. STORE_KEYS (the identity store's keys, comma-separated
// multikeys, from the universe's seed) says whose pass counts. The request is signed for the empty body.
// The login is for the pass's DID and lasts LOGIN_LIFETIME_S from the request, not as long as the pass.
// The pass is the proof at the door; a banned identity (the store's DENY_DIDS) keeps its relay for 12 hours at most.
// TURN_URLS (comma-separated `turn:` and `turns:` URLs) and TURN_SECRET (coturn's `static-auth-secret`,
// a Worker secret the Relay workflow uploads, the value it gives coturn) make the relay. The secret goes into the HMAC and nowhere else.

const CORS = {
  'access-control-allow-origin': '*',
  'access-control-allow-headers': 'content-type, x-coasys-membrane',
  'access-control-allow-methods': 'POST, OPTIONS',
  'access-control-max-age': '86400',
};
const MEMBRANE_HEADER = 'x-coasys-membrane';
const LOGIN_PATH = '/v1/login';
const NO_BODY = new Uint8Array(0);
// How long a login lasts: 12 hours. coturn checks the expiry only when an allocation is made, so a call
// keeps the allocations it has past the end of its login; each new connection and ICE restart of a call
// reads the executor's current list. A login that ends with the pass (55 minutes at most) would leave a
// person who sits through a long call with no relay for any new connection. The pass is the proof at the
// door, not the length of the stay. A denied identity (the store's DENY_DIDS) keeps the relay for 12 hours at most,
// less than the 24 hours of the `sfu_ice_servers` logins.
const LOGIN_LIFETIME_S = 12 * 60 * 60;

const json = (value, status = 200, headers = {}) =>
  new Response(JSON.stringify(value), { status, headers: { ...CORS, 'content-type': 'application/json', ...headers } });

const refusal = (reason) => json({ error: 'membrane-required', reason }, 401);

const list = (value) =>
  String(value ?? '')
    .split(',')
    .map((item) => item.trim())
    .filter(Boolean);

/**
 * The relay-login handler. `verifyMembrane(header, aud, method, path, body, nowSeconds, storeKeys)` answers
 * the pass `{did, key, exp}` of a valid membrane and throws `{code: 'membrane-required', reason}` for another;
 * `turnCredential(secret, member, expirySeconds)` answers the coturn login `{username, credential}` (both
 * from `@coasys/identity-wasm`). `now` is the clock in unix seconds.
 */
export function createRelayLogin(verifyMembrane, turnCredential, now = () => Math.floor(Date.now() / 1000)) {
  function login(request, env, url) {
    const urls = list(env.TURN_URLS);
    const secret = env.TURN_SECRET;
    if (urls.length === 0 || typeof secret !== 'string' || secret === '') return json({ error: 'no-relay' }, 404);
    const header = request.headers.get(MEMBRANE_HEADER);
    if (!header) return refusal('missing');
    let pass;
    try {
      pass = verifyMembrane(header, url.host, request.method, url.pathname, NO_BODY, now(), list(env.STORE_KEYS));
    } catch (e) {
      return refusal(typeof e?.reason === 'string' ? e.reason : 'malformed');
    }
    const expiry = now() + LOGIN_LIFETIME_S;
    const { username, credential } = turnCredential(secret, pass.did, expiry);
    return json({ iceServers: [{ urls, username, credential }], expiresAt: expiry }, 200, { 'cache-control': 'no-store' });
  }

  return {
    async fetch(request, env) {
      const url = new URL(request.url);
      if (request.method === 'OPTIONS') return new Response(null, { status: 204, headers: CORS });
      if (url.pathname !== LOGIN_PATH) return json({ error: 'not-found' }, 404);
      if (request.method !== 'POST') return json({ error: 'method-not-allowed' }, 405, { allow: 'POST, OPTIONS' });
      return login(request, env, url);
    },
  };
}
