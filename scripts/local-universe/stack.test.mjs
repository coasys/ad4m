import assert from 'node:assert/strict';
import { test } from 'node:test';

import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import path from 'node:path';

import { CAPTCHA_MODES, SERVICE_ORDER, captchaMode, createContext, executorLaunch, executorWithIdentity, freePorts, linkServerArgs, localCaptcha, readState, reservedPorts, stopFromState, universeSeed } from './stack.mjs';

test('captchaMode: the default is the self-hosted captcha', () => {
  assert.equal(captchaMode(undefined), 'local');
  assert.equal(captchaMode(true), 'local');
  assert.equal(captchaMode(false), 'off');
  for (const mode of CAPTCHA_MODES) assert.equal(captchaMode(mode), mode);
  assert.throws(() => captchaMode('recaptcha'), /captcha/i);
});

test('every service has a place in the start order once', () => {
  assert.equal(new Set(SERVICE_ORDER).size, SERVICE_ORDER.length);
  assert.ok(SERVICE_ORDER.includes('mail'));
});

test('createContext: no identity services checkout is needed when none of their services start', () => {
  const missing = path.join(tmpdir(), 'local-universe-no-such-identity-services');
  const base = { stateDir: tmpdir(), identityServices: missing };
  assert.throws(() => createContext(base), /No identity-services checkout/);
  const ctx = createContext({ ...base, skip: ['identity-services-worker', 'identity-site', 'captcha-page'] });
  assert.deepEqual(ctx.checkouts, {});
});

test('createContext: a port option moves a port, the rest come from universes.json', () => {
  const services = mkdtempSync(path.join(tmpdir(), 'local-universe-services-'));
  writeFileSync(path.join(services, 'wrangler.toml'), '');
  const options = { stateDir: tmpdir(), identityServices: services };
  const fixed = createContext(options);
  assert.equal(fixed.ports['web-app'], fixed.universe['web-app'].port);
  const moved = createContext({ ...options, ports: { 'web-app': 4100, store: 4101 } });
  assert.equal(moved.ports['web-app'], 4100);
  assert.equal(moved.ports.store, 4101);
  assert.equal(moved.ports.gateway, fixed.ports.gateway);
  rmSync(services, { recursive: true, force: true });
});

test('freePorts: a distinct free port for every service but the gateway, and one for an executor; a moved port stays', async () => {
  const { ports, executorPort } = await freePorts({ store: 4101 });
  assert.equal(ports.store, 4101);
  // The gateway keeps the port of universes.json: the seed's languages name it.
  assert.equal(ports.gateway, undefined);
  for (const name of ['identity-services', 'mail', 'captcha-page', 'link-server', 'holochain', 'web-app']) assert.ok(Number.isInteger(ports[name]), name);
  const all = [...Object.values(ports), executorPort];
  assert.equal(new Set(all).size, all.length);
  const ctx = createContext({ stateDir: tmpdir(), skip: ['identity-services-worker', 'identity-site', 'captcha-page'], ports, executorPort });
  assert.equal(ctx.ports['link-server'], ports['link-server']);
  assert.equal(ctx.ports.gateway, ctx.universe.gateway.port);
  assert.equal(ctx.executorPort, executorPort);
});

test('executorWithIdentity: without an ad4m-custody it fails before it starts an executor', async () => {
  const ctx = createContext({ stateDir: tmpdir(), skip: ['identity-services-worker', 'identity-site', 'captcha-page'] });
  const saved = process.env.AD4M_CUSTODY;
  process.env.AD4M_CUSTODY = path.join(tmpdir(), 'local-universe-no-such-custody');
  try {
    await assert.rejects(executorWithIdentity({ ctx, services: ctx.running }, { name: 'one' }), /No ad4m-custody found/);
    assert.deepEqual(ctx.running, {});
  } finally {
    if (saved === undefined) delete process.env.AD4M_CUSTODY;
    else process.env.AD4M_CUSTODY = saved;
  }
});

test('localCaptcha binds the token request to the nonce and the did', async () => {
  const http = await import('node:http');
  let received;
  const server = http.createServer((request, response) => {
    let body = '';
    request.on('data', (c) => (body += c));
    request.on('end', () => {
      received = { url: request.url, body: JSON.parse(body) };
      response.writeHead(200, { 'content-type': 'application/json' });
      response.end(JSON.stringify({ token: 'tok', expiresAt: 1 }));
    });
  });
  await new Promise((resolve) => server.listen(0, '127.0.0.1', resolve));
  try {
    const { token, nonce } = await localCaptcha(`http://127.0.0.1:${server.address().port}`, 'did:key:z6Mk');
    const { createHash } = await import('node:crypto');
    assert.equal(token, 'tok');
    assert.equal(received.url, '/api/captcha/local/token');
    assert.equal(received.body.binding, createHash('sha256').update(`coasys:captcha:v1\n${nonce}\ndid:key:z6Mk`).digest('base64url'));
  } finally {
    server.closeAllConnections();
    await new Promise((resolve) => server.close(resolve));
  }
});

test('startGateway retries once with the newest compatibility date its wrangler knows', async () => {
  const { chmodSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } = await import('node:fs');
  const os = await import('node:os');
  const path = await import('node:path');
  const { freePort, stopGroup } = await import('./processes.mjs');
  const { startGateway } = await import('./stack.mjs');
  const dir = mkdtempSync(path.join(os.tmpdir(), 'local-universe-gateway-'));
  const gatewayPackage = path.join(dir, 'bootstrap-store-gateway');
  const calls = path.join(dir, 'calls');
  mkdirSync(path.join(gatewayPackage, 'node_modules', '.bin'), { recursive: true });
  // A wrangler that refuses the date of wrangler.toml, and serves when it is given a date.
  const wrangler = path.join(gatewayPackage, 'node_modules', '.bin', 'wrangler');
  writeFileSync(
    wrangler,
    `#!${process.execPath}\n` +
      `const args = process.argv.slice(2);\n` +
      `require('node:fs').appendFileSync(${JSON.stringify(calls)}, args.join(' ') + '\\n');\n` +
      `if (!args.includes('--compatibility-date')) { console.log('This Worker requires compatibility date "2026-12-01", but the newest date supported by this server binary is "2026-11-26".'); process.exit(1); }\n` +
      `require('node:http').createServer((q, r) => r.end('ok')).listen(Number(args[args.indexOf('--port') + 1]), '127.0.0.1');\n`,
  );
  chmodSync(wrangler, 0o755);
  // The worker's WASM verifier is built already.
  mkdirSync(path.join(dir, 'identity-wasm', 'pkg'), { recursive: true });
  writeFileSync(path.join(dir, 'identity-wasm', 'pkg', 'identity_bg.wasm'), '');
  const port = await freePort();
  const lines = [];
  const ctx = { root: dir, stateDir: path.join(dir, 'state'), checkouts: {}, ports: { gateway: port }, running: { store: { key: 'z6MkStore' } }, skip: new Set(), log: (line) => lines.push(line) };
  let service;
  try {
    service = await startGateway(ctx);
    assert.equal(service.port, port);
    const started = readFileSync(calls, 'utf8').trim().split('\n');
    assert.equal(started.length, 2);
    assert.ok(!started[0].includes('--compatibility-date'));
    assert.ok(started[0].includes('--var STORE_KEYS:z6MkStore'), 'the worker trusts the local identity store');
    assert.ok(started[1].endsWith('--compatibility-date 2026-11-26'));
    assert.ok(lines.some((line) => line.includes('2026-11-26')));
  } finally {
    if (service) await stopGroup(service.pgid);
    rmSync(dir, { recursive: true, force: true });
  }
});

test('startGateway puts the local languages in the gateway, and stops it when it refuses them', async () => {
  const { chmodSync, mkdirSync, readFileSync } = await import('node:fs');
  const { freePort, stopGroup } = await import('./processes.mjs');
  const { startGateway } = await import('./stack.mjs');
  const { readLocalLanguages } = await import('../../bootstrap-languages/local/languages.mjs');
  const dir = mkdtempSync(path.join(tmpdir(), 'local-universe-gateway-'));
  const gatewayPackage = path.join(dir, 'bootstrap-store-gateway');
  const posts = path.join(dir, 'posts');
  const refuse = path.join(dir, 'refuse');
  mkdirSync(path.join(gatewayPackage, 'node_modules', '.bin'), { recursive: true });
  // The worker's WASM verifier is built already.
  mkdirSync(path.join(dir, 'identity-wasm', 'pkg'), { recursive: true });
  writeFileSync(path.join(dir, 'identity-wasm', 'pkg', 'identity_bg.wasm'), '');
  // A gateway as the one with STORE_KEYS: it takes a POST only with `Bearer <REPLACE_TOKEN>` (the `--var` it is started with),
  // records the key of every POST it takes, and answers 500 to every POST while the file `refuse` exists.
  const wrangler = path.join(gatewayPackage, 'node_modules', '.bin', 'wrangler');
  writeFileSync(
    wrangler,
    `#!${process.execPath}\n` +
      `const fs = require('node:fs');\n` +
      `const args = process.argv.slice(2);\n` +
      `const token = args.find((a) => a.startsWith('REPLACE_TOKEN:')).slice('REPLACE_TOKEN:'.length);\n` +
      `require('node:http').createServer((q, r) => {\n` +
      `  if (q.method !== 'POST') return r.end('ok');\n` +
      `  let body = '';\n` +
      `  q.on('data', (c) => (body += c)).on('end', () => {\n` +
      `    if (q.headers.authorization !== 'Bearer ' + token) { r.writeHead(401); return r.end('membrane-required'); }\n` +
      `    if (fs.existsSync(${JSON.stringify(refuse)})) { r.writeHead(500); return r.end('no'); }\n` +
      `    fs.appendFileSync(${JSON.stringify(posts)}, JSON.parse(body).key + '\\n');\n` +
      `    r.end('Stored');\n` +
      `  });\n` +
      `}).listen(Number(args[args.indexOf('--port') + 1]), '127.0.0.1');\n`,
  );
  chmodSync(wrangler, 0o755);
  const context = async () => ({ root: dir, stateDir: path.join(dir, 'state'), checkouts: {}, ports: { gateway: await freePort() }, running: { store: { key: 'z6MkStore' } }, skip: new Set(), log: () => {} });
  let service;
  try {
    service = await startGateway(await context());
    const keys = readFileSync(posts, 'utf8').trim().split('\n');
    assert.deepEqual(keys.sort(), readLocalLanguages().entries.map((entry) => entry.key).sort());
    await stopGroup(service.pgid);
    service = undefined;
    writeFileSync(refuse, '');
    const refused = await context();
    await assert.rejects(() => startGateway(refused), /cannot put the local languages in it: .*500 no/);
    assert.equal(refused.running.gateway, undefined);
  } finally {
    if (service) await stopGroup(service.pgid);
    rmSync(dir, { recursive: true, force: true });
  }
});

test('readState: a missing record is null, an unreadable one is an error', () => {
  const dir = mkdtempSync(path.join(tmpdir(), 'local-universe-state-'));
  try {
    assert.equal(readState(dir), null);
    writeFileSync(path.join(dir, 'universe.json'), '{ not json');
    assert.throws(() => readState(dir), /not valid JSON/);
    writeFileSync(path.join(dir, 'universe.json'), '{"services":[]}');
    assert.deepEqual(readState(dir), { services: [] });
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});

test('stopFromState stops a group whose leader exited while a child of it lives', async () => {
  const { alive, bootTime, groupAlive, processStart, sleep, spawnService } = await import('./processes.mjs');
  const dir = mkdtempSync(path.join(tmpdir(), 'local-universe-orphan-'));
  // The leader starts a child in its group, then exits: the way a wrapper (wrangler) dies with its `workerd` alive.
  const started = spawnService({ command: 'sh', args: ['-c', 'sleep 60 & sleep 0.5; exit 0'], log: path.join(dir, 'log') });
  const record = { name: 'mail', port: 1, pid: started.pid, pgid: started.pgid, startTime: processStart(started.pid), bootTime: bootTime() };
  try {
    assert.ok(record.startTime);
    for (let i = 0; i < 50 && alive(started.pid); i++) await sleep(100);
    assert.ok(!alive(started.pid), 'the leader exited');
    assert.ok(groupAlive(started.pgid), 'its child lives on in the group');
    await stopFromState({ stateDir: dir, services: [record] });
    assert.ok(!groupAlive(started.pgid), 'down stopped the child');
  } finally {
    if (groupAlive(started.pgid)) process.kill(-started.pgid, 'SIGKILL');
    rmSync(dir, { recursive: true, force: true });
  }
});

test('stopFromState keeps the state record while a recorded port is still held', async () => {
  const { existsSync } = await import('node:fs');
  const net = await import('node:net');
  const dir = mkdtempSync(path.join(tmpdir(), 'local-universe-held-'));
  const server = net.createServer();
  await new Promise((resolve) => server.listen(0, '127.0.0.1', resolve));
  const { port } = server.address();
  try {
    const record = { name: 'mail', port, pid: 2 ** 22 + 99, pgid: 2 ** 22 + 99, startTime: 'x' };
    writeFileSync(path.join(dir, 'universe.json'), JSON.stringify({ stateDir: dir, services: [record] }));
    const held = await stopFromState({ stateDir: dir, services: [record] });
    assert.deepEqual(held.map((h) => h.port), [port]);
    assert.ok(existsSync(path.join(dir, 'universe.json')), 'the record stays');
    await new Promise((resolve) => server.close(resolve));
    assert.deepEqual(await stopFromState({ stateDir: dir, services: [record] }), []);
    assert.ok(!existsSync(path.join(dir, 'universe.json')), 'the record goes once the ports are free');
  } finally {
    server.close();
    rmSync(dir, { recursive: true, force: true });
  }
});

const launchOptions = {
  data: '/state/executor/data', port: 12345, origin: 'http://127.0.0.1:12345', holochain: false, multiUser: false,
  adminCredential: 'admin-secret', storageSecretFile: '/state/executor/storage-secret', store: { url: 'http://127.0.0.1:8080', key: 'store-key' },
};

/** The environment the executor gets: the process environment with the launcher's settings over it (`spawnService`), `undefined` removes a variable. */
const effectiveEnv = (given, env) => Object.fromEntries(Object.entries({ ...given, ...env }).filter(([, value]) => value !== undefined));
const flagValue = (args, flag) => args[args.indexOf(flag) + 1];

test('executorLaunch: the executor binds loopback for its API and its SFU, on the universe local', () => {
  const { args } = executorLaunch(launchOptions);
  assert.equal(args[0], 'run');
  assert.equal(flagValue(args, '--universe'), 'local');
  assert.equal(flagValue(args, '--port'), '12345');
  assert.equal(flagValue(args, '--public-origin'), 'http://127.0.0.1:12345');
  assert.equal(flagValue(args, '--run-holochain'), 'false');
  assert.equal(flagValue(args, '--localhost'), 'true');
  assert.equal(flagValue(args, '--sfu-bind-addr'), '127.0.0.1');
  assert.ok(!args.includes('--enable-multi-user'));
  assert.equal(flagValue(executorLaunch({ ...launchOptions, multiUser: true }).args, '--enable-multi-user'), 'true');
});

test('executorLaunch: the admin credential is the only one, whatever the process environment holds', () => {
  const given = { AD4M_LOCALHOST: 'false', AD4M_ADMIN_CREDENTIAL_FILE: '/home/someone/credential', AD4M_ADMIN_CREDENTIAL: 'inherited', AD4M_SFU_BIND_ADDR: '0.0.0.0', PATH: '/usr/bin' };
  const { args, env } = executorLaunch(launchOptions);
  const effective = effectiveEnv(given, env);
  assert.equal(effective.AD4M_ADMIN_CREDENTIAL, 'admin-secret');
  assert.ok(!('AD4M_ADMIN_CREDENTIAL_FILE' in effective));
  assert.equal(effective.PATH, '/usr/bin');
  // A flag beats the environment variable of its setting, so the loopback flags hold against AD4M_LOCALHOST=false.
  assert.equal(flagValue(args, '--localhost'), 'true');
  assert.equal(flagValue(args, '--sfu-bind-addr'), '127.0.0.1');
  assert.equal(effective.AD4M_STORAGE_SECRET_FILE, '/state/executor/storage-secret');
  assert.equal(effective.AD4M_IDENTITY_STORE_URL, 'http://127.0.0.1:8080');
  assert.equal(effective.AD4M_IDENTITY_STORE_KEYS, 'store-key');
  assert.ok(!('AD4M_CUSTODY_CHANNEL' in effective));
  assert.equal(effectiveEnv(given, executorLaunch({ ...launchOptions, custodyCredential: 'c' }).env).AD4M_CUSTODY_CHANNEL, 'true');
});

test('linkServerArgs: loopback only, every agent that proves its key is admitted, and a room needs a pass of the local store', () => {
  const args = linkServerArgs({ entry: '/x/dist/index.js', port: 3456, dir: '/state/link-server', storeKey: 'z6MkStore' });
  assert.equal(flagValue(args, '--membrane-store-keys'), 'z6MkStore');
  assert.equal(args[0], '/x/dist/index.js');
  assert.equal(flagValue(args, '--host'), '127.0.0.1');
  assert.equal(flagValue(args, '--port'), '3456');
  assert.equal(flagValue(args, '--data'), '/state/link-server');
  assert.ok(args.includes('--auto-admit'));
});

test('reservedPorts: every planned port and the executor port, so the Worker and its inspector take none of them', async () => {
  const { freePort } = await import('./processes.mjs');
  const services = mkdtempSync(path.join(tmpdir(), 'local-universe-services-'));
  writeFileSync(path.join(services, 'wrangler.toml'), '');
  const ctx = createContext({ stateDir: tmpdir(), identityServices: services, executorPort: 4242, ports: { store: 4101, 'services-worker': 4102 } });
  rmSync(services, { recursive: true, force: true });
  const taken = reservedPorts(ctx);
  for (const port of Object.values(ctx.ports).filter(Number.isInteger)) assert.ok(taken.has(port), `port ${port}`);
  assert.ok(taken.has(4242));
  assert.ok(taken.has(4101));
  const before = taken.size;
  const inspector = await freePort(taken);
  assert.ok(!Object.values(ctx.ports).includes(inspector) && inspector !== 4242);
  assert.equal(taken.size, before + 1);
});

test('universeSeed: the seed names this universe\'s link server, and keeps the gateway its bundles post to', () => {
  const builtIn = { linkServer: 'http://127.0.0.1:3456', bootstrapStoreGateway: 'http://127.0.0.1:8787', webApp: 'http://127.0.0.1:5173' };
  const seed = universeSeed(builtIn, { 'identity-services': 41001, 'link-server': 41002, gateway: 41003 });
  assert.equal(seed.identityServices, 'http://127.0.0.1:41001');
  assert.equal(seed.linkServer, 'http://127.0.0.1:41002');
  assert.equal(seed.bootstrapStoreGateway, 'http://127.0.0.1:8787');
  assert.equal(seed.webApp, builtIn.webApp);
});

test('universeSeed: the seed names this universe\'s kitsune2 bootstrap and trusts the joining stand-in\'s signer', () => {
  const builtIn = { holochainBootstrap: 'http://127.0.0.1:4433', holochainRelay: 'http://127.0.0.1:4433', unytTrustedSigners: ['PLACEHOLDER-local-trusts-no-signer'] };
  const ports = { 'identity-services': 41001, 'link-server': 41002, holochain: 41004 };
  const plain = universeSeed(builtIn, ports);
  assert.equal(plain.holochainBootstrap, 'http://127.0.0.1:41004');
  assert.equal(plain.holochainRelay, 'http://127.0.0.1:41004');
  assert.deepEqual(plain.unytTrustedSigners, builtIn.unytTrustedSigners);
  const signer = 'uhCAkTestSigner';
  assert.deepEqual(universeSeed(builtIn, ports, { unytSigner: signer }).unytTrustedSigners, [signer]);
});

test('createContext: the Unyt joining stand-in brings the Holochain bootstrap with it', () => {
  const skip = ['identity-services-worker', 'identity-site', 'captcha-page'];
  assert.equal(createContext({ stateDir: tmpdir(), skip }).unytJoining, false);
  const ctx = createContext({ stateDir: tmpdir(), skip, unytJoining: true, ports: { 'unyt-joining': 41005 } });
  assert.equal(ctx.unytJoining, true);
  assert.equal(ctx.holochain, true);
  assert.equal(ctx.ports['unyt-joining'], 41005);
  assert.ok(SERVICE_ORDER.indexOf('unyt-joining') < SERVICE_ORDER.indexOf('identity-services-worker'), 'the Worker is started with its URL');
});
