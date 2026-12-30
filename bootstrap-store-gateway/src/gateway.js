// Bootstrap store gateway: one per universe, over its own R2 bucket (binding STORE).
//   POST /            body {"key": string, "value": string}  -> 200 "Stored"; a key that exists -> 400 "Key already exists"
//   GET  /?key=<key>                                        -> 200 {"url": "<this gateway>/object/<key>"}
//   GET  /object/<key>                                      -> 200 the stored value, or 404
// A write carries a membrane (header `X-Coasys-Membrane`): a pass of the universe's identity store for an
// identity it admitted, and a request signature by the device key the pass names (`ad4m_identity_core::membrane`).
// STORE_KEYS (the identity store's keys, comma-separated multikeys, from the universe's seed) says whose
// pass counts. A write without a valid membrane is `401 {"error":"membrane-required","reason":...}`. The
// writer's DID is kept as the object's custom metadata `writer` and never served.
// Keys are content addresses, so a stored value never changes (write once): a key `bafk...` or `Qmz...`
// is the address of its value, or of the `data` of the signed expression that is its value (a neighbourhood
// or a file); a key `meta-<address>` holds the meta of the language at that address. No other key is stored.
// REPLACE_TOKEN (optional secret, set by a human): a POST with `authorization: Bearer <token>` replaces
// the value of an existing key without a membrane, so a key that someone stored before its publisher can
// be repaired. The key must still be the address of the value.
// FALLBACK_GATEWAY (optional, a gateway URL): a key this bucket does not hold is read from that gateway
// and kept here, so a universe that moves to this gateway still reads what the earlier one stored.
// The value comes only from the fallback's own host or an R2 presigned URL.
import { addresses, isContentAddress } from './content-hash.js';

const CORS = {
  'access-control-allow-origin': '*',
  'access-control-allow-headers': 'content-type, authorization, x-coasys-membrane',
  'access-control-allow-methods': 'GET, HEAD, POST, OPTIONS',
  'access-control-max-age': '86400',
};
// The largest value is a file that a person attaches in WE: at most 7 MiB (`MAX_FILE_BYTES` of WE's
// `fileTable.ts`), which reaches file storage as base64 (x 4/3, about 9.33 MiB) inside JSON. A language
// bundle is smaller (the largest bootstrap bundle is 1,444,938 bytes). The cap is 10 MiB.
export const MAX_VALUE_BYTES = 10 * 1024 * 1024;
// The body is JSON text of {key, value}. JSON can escape any character of the value as `\uXXXX`, so one
// byte of value (an ASCII character) takes at most 6 bytes of body; a character of 2 to 4 bytes takes at
// most 12 bytes for 4 or fewer, which is 3 per byte at most. So 6 times `MAX_VALUE_BYTES` is the least bound
// that never refuses a valid value. The key (at most 256 characters, each at most 6 bytes escaped) and the
// JSON syntax take the 2 KiB more. A larger body is refused before it is read.
export const MAX_BODY_BYTES = 6 * MAX_VALUE_BYTES + 2048;
// No leading dot, so `.` and `..` are not keys.
const KEY = /^[A-Za-z0-9_-][A-Za-z0-9._-]{0,255}$/;
const META = 'meta-';
const MEMBRANE_HEADER = 'x-coasys-membrane';

const sha256 = async (value) => new Uint8Array(await crypto.subtle.digest('SHA-256', new TextEncoder().encode(value))).join();

// Whether the request carries the replace token. Compares digests, so the time taken does not show how much matched.
async function mayReplace(request, env) {
  const given = request.headers.get('authorization');
  if (!env.REPLACE_TOKEN || !given) return false;
  return (await sha256(given)) === (await sha256(`Bearer ${env.REPLACE_TOKEN}`));
}

const text = (body, status = 200) => new Response(body, { status, headers: { ...CORS, 'content-type': 'text/plain' } });

const refusal = (error, reason, status) =>
  new Response(JSON.stringify({ error, reason }), { status, headers: { ...CORS, 'content-type': 'application/json' } });

const storeKeys = (env) =>
  String(env.STORE_KEYS ?? '')
    .split(',')
    .map((key) => key.trim())
    .filter(Boolean);

// Whether `key` is the address of `value`, or a `meta-` key of an address, or the address of the `data`
// of the signed expression `value`.
async function keyFits(key, value) {
  if (key.startsWith(META)) return isContentAddress(key.slice(META.length));
  if (!isContentAddress(key)) return false;
  if (await addresses(key, value)) return true;
  try {
    const data = JSON.parse(value)?.data;
    return data !== undefined && (await addresses(key, JSON.stringify(data)));
  } catch {
    return false;
  }
}

// Whether `url` is on the fallback's own host, or an R2 presigned URL (what the earlier gateway answers).
function fromFallback(env, url) {
  let parsed;
  try {
    parsed = new URL(url);
  } catch {
    return false;
  }
  return (
    parsed.protocol === 'https:' &&
    (parsed.host === new URL(env.FALLBACK_GATEWAY).host || parsed.host.endsWith('.r2.cloudflarestorage.com'))
  );
}

// The value the fallback gateway holds under `key`, kept in this bucket, or null (also when `key` is a
// content address and the value is not its content).
async function readThrough(env, key) {
  if (!env.FALLBACK_GATEWAY) return null;
  const located = await fetch(`${env.FALLBACK_GATEWAY.replace(/\/$/, '')}/?key=${encodeURIComponent(key)}`);
  if (!located.ok) return null;
  const url = await located.json().then((answer) => answer?.url, () => null);
  if (typeof url !== 'string' || !fromFallback(env, url)) return null;
  const object = await fetch(url);
  if (!object.ok || Number(object.headers.get('content-length')) > MAX_VALUE_BYTES) return null;
  const value = await object.text();
  if (new TextEncoder().encode(value).length > MAX_VALUE_BYTES) return null;
  // The earlier gateway checked no content address, so anyone could put any value under an address
  // that a publisher has not written yet: such a value is not taken. A key of an older form (a
  // classic `Qm` hash) passes as it is: the earlier gateway is write-once, and new writes use none.
  if (isContentAddress(key) && !(await keyFits(key, value))) return null;
  await env.STORE.put(key, value, { onlyIf: { etagDoesNotMatch: '*' }, customMetadata: { writer: 'fallback' } });
  return value;
}

/**
 * The gateway's handler. `verifyMembrane(header, aud, method, path, body, nowSeconds, storeKeys)` answers the
 * pass `{did, key, exp}` of a valid membrane and throws `{code: 'membrane-required', reason}` for another
 * (`@coasys/identity-wasm`). `now` is the clock in unix seconds.
 */
export function createGateway(verifyMembrane, now = () => Math.floor(Date.now() / 1000)) {
  async function write(request, env, url) {
    // Both refusals come before the body is read: a request with no right to write costs no memory.
    const replacing = await mayReplace(request, env);
    const header = request.headers.get(MEMBRANE_HEADER);
    if (!replacing && !header) return refusal('membrane-required', 'missing', 401);
    if (Number(request.headers.get('content-length')) > MAX_BODY_BYTES) return text('Value too large', 413);
    const raw = new Uint8Array(await request.arrayBuffer());
    if (raw.length > MAX_BODY_BYTES) return text('Value too large', 413);
    let writer = 'replace-token';
    if (!replacing) {
      try {
        const pass = verifyMembrane(header, url.host, request.method, url.pathname, raw, now(), storeKeys(env));
        writer = pass.did;
      } catch (e) {
        return refusal('membrane-required', typeof e?.reason === 'string' ? e.reason : 'malformed', 401);
      }
    }
    let body;
    try {
      body = JSON.parse(new TextDecoder().decode(raw));
    } catch {
      return text('Body must be JSON {key, value}', 400);
    }
    const { key, value } = body ?? {};
    if (typeof key !== 'string' || !KEY.test(key) || typeof value !== 'string') return text('Body must be JSON {key, value}', 400);
    if (new TextEncoder().encode(value).length > MAX_VALUE_BYTES) return text('Value too large', 413);
    if (!(await keyFits(key, value))) return text('Key is not the content address of the value', 400);
    // Write once: the put only succeeds when no object holds the key yet, unless the replace token is given.
    const options = { customMetadata: { writer } };
    if (!replacing) options.onlyIf = { etagDoesNotMatch: '*' };
    const put = await env.STORE.put(key, value, options);
    if (put === null) return text('Key already exists', 400);
    return text('Stored');
  }

  return {
    async fetch(request, env) {
      const url = new URL(request.url);
      if (request.method === 'OPTIONS') return new Response(null, { status: 204, headers: CORS });

      if (request.method === 'POST' && url.pathname === '/') return write(request, env, url);

      if ((request.method === 'GET' || request.method === 'HEAD') && url.pathname === '/') {
        const key = url.searchParams.get('key');
        if (!key || !KEY.test(key)) return text('Missing or invalid key', 400);
        return new Response(JSON.stringify({ url: `${url.origin}/object/${encodeURIComponent(key)}` }), {
          headers: { ...CORS, 'content-type': 'application/json' },
        });
      }

      if ((request.method === 'GET' || request.method === 'HEAD') && url.pathname.startsWith('/object/')) {
        let key;
        try {
          key = decodeURIComponent(url.pathname.slice('/object/'.length));
        } catch {
          return text('Invalid key', 400);
        }
        if (!KEY.test(key)) return text('Invalid key', 400);
        const object = await env.STORE.get(key);
        const body = object ? object.body : await readThrough(env, key);
        if (body === null) return text('Not found', 404);
        return new Response(request.method === 'HEAD' ? null : body, {
          headers: { ...CORS, 'content-type': 'text/plain;charset=UTF-8', 'cache-control': 'public, max-age=31536000, immutable' },
        });
      }

      return text('Not found', 404);
    },
  };
}
