// The built wasm package under Node, against a real identity store and a holder (the cargo example
// `fixture`): makes a device key, joins an identity a test master device made, signs a session
// statement, and has the Rust side verify it with `ad4m_identity_core::verify_signed`.
//
//   node ad4m-browser-custody/scripts/build.mjs && node --test ad4m-browser-custody/tests-js/
//
// Node has no IndexedDB: the key file and the sealing key are the in-memory ports below (the
// sealer is real WebCrypto AES-GCM, non-extractable, as in a page). `js/storage.js` and
// `js/sealer.js` need a browser: `AGENTS.md` says how to run the package in Chrome against the
// same fixture.
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { readFileSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { createInterface } from 'node:readline';
import { after, before, test } from 'node:test';
import { fileURLToPath } from 'node:url';

const here = dirname(fileURLToPath(import.meta.url));
const pkg = join(here, '..', 'pkg');
const { openDeviceKey, BrowserCustody } = await import(join(pkg, 'index.js'));
const wasm = readFileSync(join(pkg, 'browser_custody_bg.wasm'));

function memoryStorage() {
  const files = new Map();
  return {
    files,
    async get(key) {
      return files.has(key) ? new Uint8Array(files.get(key)) : null;
    },
    async put(key, value) {
      files.set(key, new Uint8Array(value));
    },
  };
}

async function cryptoSealer() {
  const key = await crypto.subtle.generateKey({ name: 'AES-GCM', length: 256 }, false, ['encrypt', 'decrypt']);
  const aad = (label) => new TextEncoder().encode(label);
  return {
    async seal(label, plain) {
      const iv = crypto.getRandomValues(new Uint8Array(12));
      const body = new Uint8Array(await crypto.subtle.encrypt({ name: 'AES-GCM', iv, additionalData: aad(label) }, key, plain));
      return new Uint8Array([...iv, ...body]);
    },
    async open(label, sealed) {
      return new Uint8Array(
        await crypto.subtle.decrypt({ name: 'AES-GCM', iv: sealed.slice(0, 12), additionalData: aad(label) }, key, sealed.slice(12)),
      );
    },
  };
}

// The fixture's stdout, one JSON line at a time.
let fixture;
let lines;
const next = () =>
  new Promise((resolve, reject) => {
    const timer = setTimeout(() => reject(new Error('the fixture said nothing')), 60_000);
    lines.next().then(({ value, done }) => {
      clearTimeout(timer);
      if (done) reject(new Error('the fixture exited'));
      else resolve(JSON.parse(value));
    });
  });

let ready;
before(async () => {
  fixture = spawn('cargo', ['run', '-q', '-p', 'ad4m-browser-custody', '--example', 'fixture'], {
    cwd: join(here, '..', '..'),
    stdio: ['pipe', 'pipe', 'inherit'],
  });
  lines = createInterface({ input: fixture.stdout })[Symbol.asyncIterator]();
  ready = await next();
});
// The fixture may still wait for a claim (a failed test never made one): stop it.
after(() => {
  fixture?.stdin.end();
  fixture?.kill();
});

test('a browser makes a key, joins an identity, and signs a session the identity core verifies', async () => {
  const storage = memoryStorage();
  const config = { storeUrl: ready.url, storeKeys: ready.storeKeys, storage, sealer: await cryptoSealer(), wasm };
  const deviceKey = await openDeviceKey(config);

  assert.deepEqual(await deviceKey.pageReady(), { ready: true });
  assert.deepEqual(await deviceKey.status(), { keys: null, identity: null, pending: null, protection: 'none' });
  await assert.rejects(deviceKey.identityStatus(), { code: 'NoKeys' });

  const made = await deviceKey.create();
  await assert.rejects(deviceKey.identityStatus(), { code: 'NoIdentity' });
  assert.match(made.sign, /^z6Mk/);
  assert.match(made.enc, /^z6LS/);
  assert.equal(made.didKey, `did:key:${made.sign}`);
  assert.equal(made.protection, 'software');
  await assert.rejects(deviceKey.create(), { code: 'KeysExist' });

  // The key file names the public keys and no identity yet.
  const file = Buffer.from(storage.files.get('device-keys')).toString();
  assert.ok(file.includes(made.sign));
  assert.ok(!file.includes('"identity"'));

  const joining = await deviceKey.join({ link: ready.link, hint: 'Chrome on Linux' });
  assert.equal(joining.did, ready.did);
  const confirmed = await next();
  assert.equal(confirmed.matchCode, joining.matchCode);
  assert.equal(confirmed.canKeepMaster, false);
  assert.equal(confirmed.hint, 'Chrome on Linux');

  const { progress } = await deviceKey.waitJoined({ seconds: 20 });
  assert.equal(progress.state, 'joined');
  assert.equal(progress.did, ready.did);

  const status = await deviceKey.status();
  assert.equal(status.identity.did, ready.did);
  assert.equal(status.pending, null);

  const view = await deviceKey.identityStatus();
  assert.equal(view.did, ready.did);
  assert.equal(view.keyId, confirmed.keyId);
  assert.equal(view.masterIndex, null);
  assert.equal(view.biometrics, false);

  const { devices } = await deviceKey.devices();
  assert.equal(devices.length, 2);
  const me = devices.find((d) => d.thisDevice);
  assert.equal(me.keyId, confirmed.keyId);
  assert.equal(me.name, 'Browser');
  assert.equal(me.holdsMaster, 'no');
  assert.equal(devices.find((d) => !d.thisDevice).holdsMaster, 'yes');

  // A page load later, over the same file and sealing key, is still in the identity.
  const again = await openDeviceKey(config);
  assert.equal((await again.status()).identity.did, ready.did);

  // A session statement, verified on the Rust side with `verify_signed`.
  const challenge = Buffer.from(crypto.getRandomValues(new Uint8Array(32))).toString('base64url');
  const signed = await deviceKey.signSession({
    purpose: 'login',
    executor: 'did:key:z6MkExecutor',
    url: 'https://Node.Example:443/graphql',
    challenge,
  });
  assert.equal(signed.statement.scid, ready.did);
  assert.equal(signed.statement.key, made.sign);
  assert.equal(signed.statement.audience, 'https://node.example');
  fixture.stdin.write(`${JSON.stringify(signed)}\n`);
  assert.deepEqual(await next(), { verified: true });

  signed.statement.audience = 'https://elsewhere.example';
  fixture.stdin.write(`${JSON.stringify(signed)}\n`);
  assert.deepEqual(await next(), { verified: false });

  await assert.rejects(deviceKey.signSession({ purpose: 'login', executor: 'x', url: 'https://a.test', challenge }), {
    code: 'Invalid',
  });
});

test('the wasm class refuses a config without its ports, as an Error with a code', async () => {
  await assert.rejects(BrowserCustody.open({ storeUrl: 'http://x.test', storeKeys: [] }), { code: 'Invalid' });
});
