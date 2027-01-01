// The two small HTTP servers the identity services need next to the Worker.
//
// `createSiteServer`: the identity site as Cloudflare Pages serves it on the same origin as the Worker.
// `/api/*` goes to the Worker with the request's own `Host` header, everything else is a file of the site's build with
// the rules of its `_headers` file.
// `createHostProxy`: forwards every request to the Worker and keeps the request's own `Host`
// header. The Worker serves its captcha widget page only on the host `CAPTCHA_PAGE_ORIGIN` names, so
// that page needs a port of its own.
import { existsSync, readFileSync, statSync } from 'node:fs';
import http from 'node:http';
import path from 'node:path';

import { headersFor, parseHeaders } from './headers.mjs';

const TYPES = {
  '.html': 'text/html; charset=utf-8',
  '.js': 'text/javascript; charset=utf-8',
  '.mjs': 'text/javascript; charset=utf-8',
  '.css': 'text/css; charset=utf-8',
  '.json': 'application/json',
  '.wasm': 'application/wasm',
  '.svg': 'image/svg+xml',
  '.png': 'image/png',
  '.jpg': 'image/jpeg',
  '.ico': 'image/x-icon',
  '.txt': 'text/plain; charset=utf-8',
  '.woff': 'font/woff',
  '.woff2': 'font/woff2',
  '.webmanifest': 'application/manifest+json',
  '.map': 'application/json',
};

/**
 * The file of the build that answers `pathname`, or null. `/x` finds `/x`, then `/x/index.html`
 * (as Pages does). A path that leaves the folder finds nothing.
 */
export function resolveFile(dist, pathname) {
  let decoded;
  try {
    decoded = decodeURIComponent(pathname);
  } catch {
    return null;
  }
  if (decoded.includes('\0')) return null;
  const root = path.resolve(dist);
  for (const candidate of [decoded, path.posix.join(decoded, 'index.html')]) {
    const file = path.resolve(root, `.${candidate}`);
    if (file !== root && !file.startsWith(root + path.sep)) return null;
    if (existsSync(file) && statSync(file).isFile()) return file;
  }
  return null;
}

/**
 * The URL to fetch for a request target: the origin of `upstream` plus the target's path and query only, so the
 * destination host never comes from the request (`//other.example/x` is a path, not a host).
 */
export function upstreamUrl(upstream, requestUrl) {
  const origin = new URL(upstream).origin;
  const target = String(requestUrl ?? '/').split('#')[0];
  const query = target.indexOf('?');
  const pathname = (query >= 0 ? target.slice(0, query) : target).replace(/^\/*/, '/');
  return new URL(`${origin}${pathname}${query >= 0 ? target.slice(query) : ''}`);
}

/** Forwards `request` to `upstream` (a `http://127.0.0.1:<port>` origin). `host` is the Host header to send. */
function forward(request, response, upstream, host) {
  const target = upstreamUrl(upstream, request.url);
  const proxied = http.request(
    target,
    { method: request.method, headers: { ...request.headers, host } },
    (answer) => {
      response.writeHead(answer.statusCode ?? 502, answer.headers);
      answer.pipe(response);
    },
  );
  proxied.on('error', () => {
    if (!response.headersSent) response.writeHead(502, { 'content-type': 'text/plain' });
    response.end('The identity services do not answer.');
  });
  request.pipe(proxied);
}

/** The identity site server (not yet listening). `dist` holds the build with its `_headers`. */
export function createSiteServer({ dist, upstream }) {
  const headersFile = path.join(dist, '_headers');
  const rules = existsSync(headersFile) ? parseHeaders(readFileSync(headersFile, 'utf8')) : [];
  const upstreamHost = new URL(upstream).host;
  // The Worker sees the site's own host, as on Pages, where both share one origin: the membrane of a request and the
  // audience of a Unyt join bind the host the caller sent to.
  return http.createServer((request, response) => {
    // A request target no URL parser takes (`http://[`) gets a 400 instead of ending the server.
    if (!URL.canParse(request.url ?? '/', 'http://127.0.0.1')) {
      response.writeHead(400, { 'content-type': 'text/plain' });
      return response.end('Bad request');
    }
    const url = new URL(request.url ?? '/', 'http://127.0.0.1');
    if (url.pathname === '/api' || url.pathname.startsWith('/api/')) return forward(request, response, upstream, request.headers.host ?? upstreamHost);
    const file = resolveFile(dist, url.pathname);
    const notFound = path.join(dist, '404.html');
    const body = file ?? (existsSync(notFound) ? notFound : null);
    const headers = { ...headersFor(rules, url.pathname) };
    if (!body) {
      response.writeHead(404, { ...headers, 'content-type': 'text/plain' });
      return response.end('Not found');
    }
    headers['content-type'] = TYPES[path.extname(body)] ?? 'application/octet-stream';
    response.writeHead(file ? 200 : 404, headers);
    response.end(request.method === 'HEAD' ? undefined : readFileSync(body));
  });
}

/** The captcha-page proxy (not yet listening): every request to `upstream`, `Host` as sent. */
export function createHostProxy({ upstream }) {
  return http.createServer((request, response) => forward(request, response, upstream, request.headers.host ?? new URL(upstream).host));
}
