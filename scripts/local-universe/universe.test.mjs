import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { test } from 'node:test';

import { ROOT, loopbackPort, readLocalUniverse } from './universe.mjs';

const local = {
  identityStore: { url: 'http://127.0.0.1:8080' },
  identityServices: 'http://127.0.0.1:8082/',
  hostingIndex: 'http://127.0.0.1:8081',
  linkServer: 'http://127.0.0.1:3456',
  bootstrapStoreGateway: 'http://127.0.0.1:8787',
  holochainBootstrap: 'http://127.0.0.1:4433',
  webApp: 'http://127.0.0.1:5173',
};

function withFile(universes, body) {
  const dir = mkdtempSync(path.join(os.tmpdir(), 'lu-universe-test-'));
  try {
    const file = path.join(dir, 'universes.json');
    writeFileSync(file, JSON.stringify({ universes }));
    return body(file);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('reads each service of the local universe', () => {
  withFile({ local }, (file) => {
    const services = readLocalUniverse(file);
    assert.deepEqual(Object.fromEntries(Object.entries(services).map(([k, v]) => [k, v.port])), {
      store: 8080, 'identity-services': 8082, 'hosting-index': 8081, 'link-server': 3456, gateway: 8787, holochain: 4433, 'web-app': 5173,
    });
    assert.equal(services['identity-services'].url, 'http://127.0.0.1:8082');
  });
});

test('a missing service or universe is an error', () => {
  const { identityServices: _, ...partial } = local;
  withFile({ local: partial }, (file) => assert.throws(() => readLocalUniverse(file), /names no identity-services/));
  withFile({}, (file) => assert.throws(() => readLocalUniverse(file), /no "local" universe/));
});

test('only http://127.0.0.1:<port> is a local address', () => {
  assert.equal(loopbackPort('http://127.0.0.1:9'), 9);
  assert.equal(loopbackPort('http://127.0.0.1:80'), 80);
  assert.throws(() => loopbackPort('http://127.0.0.1\\app:80'), /127\.0\.0\.1:<port>/);
  for (const bad of ['https://127.0.0.1:9', 'http://localhost:9', 'http://127.0.0.1', 'nope']) assert.throws(() => loopbackPort(bad), /universes.json/);
});

test('the checked-in universes.json names every service the launcher starts', () => {
  const services = readLocalUniverse(path.join(ROOT, 'universes.json'));
  assert.equal(services['identity-services'].port, 8082);
  assert.equal(services.store.port, 8080);
});
