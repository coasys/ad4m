import assert from 'node:assert/strict';
import http from 'node:http';
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import net from 'node:net';
import os from 'node:os';
import path from 'node:path';
import { after, before, test } from 'node:test';

import { createHostProxy, createSiteServer, resolveFile, upstreamUrl } from './site-server.mjs';

let dir;
let upstream;
let site;
let proxy;
const listen = (server) => new Promise((resolve) => server.listen(0, '127.0.0.1', () => resolve(`http://127.0.0.1:${server.address().port}`)));
const close = (server) => {
  server.closeAllConnections();
  return new Promise((resolve) => server.close(resolve));
};

before(async () => {
  dir = mkdtempSync(path.join(os.tmpdir(), 'lu-site-test-'));
  mkdirSync(path.join(dir, 'dist', 'email'), { recursive: true });
  writeFileSync(path.join(dir, 'dist', 'index.html'), '<h1>home</h1>');
  writeFileSync(path.join(dir, 'dist', 'email', 'index.html'), '<h1>email</h1>');
  writeFileSync(path.join(dir, 'dist', '404.html'), 'gone');
  writeFileSync(path.join(dir, 'secret.txt'), 'outside');
  writeFileSync(path.join(dir, 'dist', '_headers'), "/*\n  X-Frame-Options: DENY\n/email\n  Content-Security-Policy: default-src 'self'\n/email/\n  Content-Security-Policy: default-src 'self'\n");
  upstream = http.createServer((request, response) => {
    response.writeHead(200, { 'content-type': 'application/json' });
    response.end(JSON.stringify({ host: request.headers.host, url: request.url, method: request.method }));
  });
  const upstreamUrl = await listen(upstream);
  site = createSiteServer({ dist: path.join(dir, 'dist'), upstream: upstreamUrl });
  proxy = createHostProxy({ upstream: upstreamUrl });
  site.url = await listen(site);
  proxy.url = await listen(proxy);
  upstream.url = upstreamUrl;
});

after(async () => {
  await Promise.all([close(site), close(proxy), close(upstream)]);
  rmSync(dir, { recursive: true, force: true });
});

test('resolveFile finds a file or the index of a folder and nothing outside the folder', () => {
  const dist = path.join(dir, 'dist');
  assert.equal(resolveFile(dist, '/'), path.join(dist, 'index.html'));
  assert.equal(resolveFile(dist, '/email'), path.join(dist, 'email', 'index.html'));
  assert.equal(resolveFile(dist, '/missing'), null);
  assert.equal(resolveFile(dist, '/../secret.txt'), null);
  assert.equal(resolveFile(dist, '/%2e%2e/secret.txt'), null);
  assert.equal(resolveFile(dist, '/%00'), null);
  assert.equal(resolveFile(dist, '/%E0%A4%A'), null);
});

test('the site serves its pages with the headers of _headers, each once', async () => {
  const home = await fetch(`${site.url}/`);
  assert.equal(await home.text(), '<h1>home</h1>');
  assert.equal(home.headers.get('x-frame-options'), 'DENY');
  for (const p of ['/email', '/email/']) {
    const response = await fetch(`${site.url}${p}`);
    assert.equal(response.headers.get('content-security-policy'), "default-src 'self'");
    assert.equal(response.headers.get('content-type'), 'text/html; charset=utf-8');
  }
});

test('a request target no URL parser takes answers 400, and the site lives on', async () => {
  const answer = await new Promise((resolve, reject) => {
    const socket = net.connect(Number(new URL(site.url).port), '127.0.0.1', () =>
      socket.end('GET http://[ HTTP/1.1\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n'),
    );
    let text = '';
    socket.on('data', (chunk) => (text += chunk));
    socket.on('end', () => resolve(text));
    socket.on('error', reject);
  });
  assert.match(answer, /^HTTP\/1\.1 400/);
  assert.equal((await fetch(`${site.url}/email`)).status, 200);
});

test('an unknown path answers 404 with the 404 page', async () => {
  const response = await fetch(`${site.url}/nothing`);
  assert.equal(response.status, 404);
  assert.equal(await response.text(), 'gone');
});

test('/api goes to the Worker with the site as Host, as on the one origin of Pages', async () => {
  const seen = await (await fetch(`${site.url}/api/vouch/email/start?a=1`, { method: 'POST' })).json();
  assert.deepEqual([seen.url, seen.method, seen.host], ['/api/vouch/email/start?a=1', 'POST', new URL(site.url).host]);
  assert.notEqual(seen.host, new URL(upstream.url).host);
});

test('the host proxy keeps the Host header it was sent', async () => {
  const seen = await new Promise((resolve, reject) => {
    http.get(`${proxy.url}/x`, { headers: { host: 'captcha.example.test:8083' } }, (response) => {
      let body = '';
      response.on('data', (c) => (body += c));
      response.on('end', () => resolve(JSON.parse(body)));
    }).on('error', reject);
  });
  assert.equal(seen.host, 'captcha.example.test:8083');
});

test('a proxy with no upstream answers 502', async () => {
  const dead = http.createServer();
  await new Promise((resolve) => dead.listen(0, '127.0.0.1', resolve));
  const port = dead.address().port;
  await close(dead);
  const lone = createHostProxy({ upstream: `http://127.0.0.1:${port}` });
  const url = await listen(lone);
  try {
    assert.equal((await fetch(`${url}/`)).status, 502);
  } finally {
    await close(lone);
  }
});

test('the destination of a proxied request never comes from the request', async () => {
  const origin = new URL(upstream.url).origin;
  for (const target of ['//other.example:1234/api/x', '///other.example/api/x', '/\\other.example/api/x']) {
    assert.equal(new URL(upstreamUrl(upstream.url, target)).origin, origin, target);
  }
  assert.equal(upstreamUrl(upstream.url, '//other.example:1234/api/x?a=1#f').href, `${origin}/other.example:1234/api/x?a=1`);
  // A request over the wire with a `//host` target reaches the upstream, with that path, and no other host.
  const seen = await new Promise((resolve, reject) => {
    http.get({ host: '127.0.0.1', port: new URL(site.url).port, path: '//other.example:1234/api/x' }, (response) => {
      let body = '';
      response.on('data', (c) => (body += c));
      response.on('end', () => resolve(JSON.parse(body)));
    }).on('error', reject);
  });
  assert.equal(seen.url, '/other.example:1234/api/x');
  const viaProxy = await new Promise((resolve, reject) => {
    http.get({ host: '127.0.0.1', port: new URL(proxy.url).port, path: '//other.example:1234/y' }, (response) => {
      let body = '';
      response.on('data', (c) => (body += c));
      response.on('end', () => resolve(JSON.parse(body)));
    }).on('error', reject);
  });
  assert.equal(viaProxy.url, '/other.example:1234/y');
});
