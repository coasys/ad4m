// Bootstrap store gateway: one per universe, over its own R2 bucket (binding STORE).
//   POST /            body {"key": string, "value": string}  -> 200 "Stored"; a key that exists -> 400 "Key already exists"
//   GET  /?key=<key>                                        -> 200 {"url": "<this gateway>/object/<key>"}
//   GET  /object/<key>                                      -> 200 the stored value, or 404
// Keys are content hashes, so a stored value never changes (write once).
// FALLBACK_GATEWAY (optional, a gateway URL): a key this bucket does not hold is read from that gateway
// and kept here, so a universe that moves to this gateway still reads what the earlier one stored.
const CORS = {
  'access-control-allow-origin': '*',
  'access-control-allow-headers': 'content-type',
  'access-control-allow-methods': 'GET, HEAD, POST, OPTIONS',
  'access-control-max-age': '86400',
};
const MAX_VALUE_BYTES = 25 * 1024 * 1024;
// No leading dot, so `.` and `..` are not keys.
const KEY = /^[A-Za-z0-9_-][A-Za-z0-9._-]{0,255}$/;

const text = (body, status = 200) => new Response(body, { status, headers: { ...CORS, 'content-type': 'text/plain' } });

// The value the fallback gateway holds under `key`, kept in this bucket, or null.
async function readThrough(env, key) {
  if (!env.FALLBACK_GATEWAY) return null;
  const located = await fetch(`${env.FALLBACK_GATEWAY.replace(/\/$/, '')}/?key=${encodeURIComponent(key)}`);
  if (!located.ok) return null;
  const url = await located.json().then((answer) => answer?.url, () => null);
  if (typeof url !== 'string' || !url.startsWith('https://')) return null;
  const object = await fetch(url);
  if (!object.ok || Number(object.headers.get('content-length')) > MAX_VALUE_BYTES) return null;
  const value = await object.text();
  if (new TextEncoder().encode(value).length > MAX_VALUE_BYTES) return null;
  await env.STORE.put(key, value, { onlyIf: { etagDoesNotMatch: '*' } });
  return value;
}

export default {
  async fetch(request, env) {
    const url = new URL(request.url);
    if (request.method === 'OPTIONS') return new Response(null, { status: 204, headers: CORS });

    if (request.method === 'POST' && url.pathname === '/') {
      let body;
      try {
        body = await request.json();
      } catch {
        return text('Body must be JSON {key, value}', 400);
      }
      const { key, value } = body ?? {};
      if (typeof key !== 'string' || !KEY.test(key) || typeof value !== 'string') return text('Body must be JSON {key, value}', 400);
      if (new TextEncoder().encode(value).length > MAX_VALUE_BYTES) return text('Value too large', 413);
      // Write once: the put only succeeds when no object holds the key yet.
      const put = await env.STORE.put(key, value, { onlyIf: { etagDoesNotMatch: '*' } });
      if (put === null) return text('Key already exists', 400);
      return text('Stored');
    }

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
