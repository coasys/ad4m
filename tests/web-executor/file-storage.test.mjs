// The centralized file-storage language in the web executor (S13): the
// real published bundle (tests/web-executor/centralized-file-storage.bundle.js,
// the gateway's bytes) with its `PROXY_URL` pointed at a stub gateway this
// test runs — the same module code, the same axiod/fetch path, only the
// endpoint local. The store path is language-install's: a shared on-disk
// `bundle-<address>.js` + `meta-<address>.json` the local language-language
// reads, so `language.get` installs by address and `expression.create`
// reaches `expressionCreate` over the host channel.
//
//   bash scripts/web-executor/build.sh         # once: web-executor/pkg/node
//   (cd core && pnpm run build)                # once: core/lib
//   (cd link-server && npm run build)          # once: dist/
//   node tests/web-executor/file-storage.test.mjs
//
// Red-first evidence: on the base this file is absent — and on it
// `expression.create` to an address with no registered runtime answered
// "language not registered" inside a RuntimeError rather than native's
// "Language not found", while a running call's own caller waited without a
// bound (the stub gateway's black-hole case is bounded by
// `LANGUAGE_CALL_DEADLINE`; web-executor-link-test/tests/language_host.rs
// `a_running_call_errors_at_the_deadline_and_still_holds_the_order` pins
// that at a test deadline, since the deadline is not JS-reachable).
//
// The cases:
//   * `language.get` installs the patched bundle by address.
//   * `expression.create` posts to the stub gateway and answers the content
//     hash of the file metadata in a few seconds — the call the We preview
//     saw hang (`RPC 408 'expression.create' timed out after 30000ms`).
//   * `expression.get` reads the expression back through the stub's
//     presigned-url contract (`GET /?key=` → `{url}` → `GET <url>`).
//   * `expression.create` on an address nobody registered fails fast with
//     native's "Language not found", never a timeout.

import { createServer } from 'node:http';
import { mkdtempSync, readFileSync, writeFileSync, rmSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { tmpdir } from 'node:os';
import path from 'node:path';
import { languageHash, makeSigner } from './language-test-helpers.mjs';

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(here, '../..');
const fail = (msg) => { throw new Error(msg); };

const URL_ = 'http://web-executor.invalid';
const languageMetaData = (address, author, name) => ({
  address,
  author,
  description: `test language ${name}`,
  name,
  possibleTemplateParams: ['name', 'uid'],
  templated: false,
});

// ── The shared language store ──
const makeStore = () => {
  const dir = mkdtempSync(path.join(tmpdir(), 'ad4m-fs-store-'));
  return {
    dir,
    putBundle: (address, source) =>
      writeFileSync(path.join(dir, `bundle-${address}.js`), source),
    putMeta: (address, expression) =>
      writeFileSync(path.join(dir, `meta-${address}.json`), JSON.stringify(expression)),
  };
};

// ── The stub gateway ──
// bootstrap-store-gateway's contract, what the bundle's axiod calls see:
//   POST / {key, value}     → 200
//   GET  /?key=<address>    → { url: <presigned> }
//   GET  <presigned>        → the stored expression JSON
// `objects` is the gateway's KV; `posted` counts POSTs so a case can prove
// the call reached it.
const startGateway = async () => {
  const objects = new Map();
  const state = { posted: 0 };
  const server = createServer((req, res) => {
    const send = (code, body, type = 'application/json') => {
      res.writeHead(code, { 'content-type': type });
      res.end(typeof body === 'string' ? body : JSON.stringify(body));
    };
    const u = new URL(req.url, 'http://stub.invalid');
    if (req.method === 'POST' && u.pathname === '/') {
      state.posted += 1;
      let body = '';
      req.on('data', (chunk) => { body += chunk; });
      req.on('end', () => {
        try {
          const { key, value } = JSON.parse(body);
          if (objects.has(key)) {
            send(400, 'Key already exists', 'text/plain');
            return;
          }
          objects.set(key, value);
          send(200, { ok: true });
        } catch (e) {
          send(500, String(e));
        }
      });
      return;
    }
    if (req.method === 'GET' && u.pathname === '/' && u.searchParams.has('key')) {
      const key = u.searchParams.get('key');
      if (!objects.has(key)) return send(404, { error: 'no such key' });
      return send(200, { url: `http://127.0.0.1:${port}/object/${encodeURIComponent(key)}` });
    }
    if (req.method === 'GET' && u.pathname.startsWith('/object/')) {
      const key = decodeURIComponent(u.pathname.slice('/object/'.length));
      if (!objects.has(key)) return send(404, { error: 'no such object' });
      return send(200, objects.get(key));
    }
    send(404, { error: 'no such route' });
  });
  await new Promise((resolve) => server.listen(0, '127.0.0.1', resolve));
  const port = server.address().port;
  return {
    objects,
    state,
    url: `http://127.0.0.1:${port}/`,
    close: () => new Promise((resolve) => server.close(resolve)),
  };
};

let Ad4mClient, startWebExecutor;
let store, gateway, publisher;
let ad4m, stop;
let fsAddress, fsSource, languageLanguageAddress;
const rmDirs = [];

async function setUp() {
  ({ Ad4mClient } = await import(path.join(root, 'core/lib/index.js')));
  ({ startWebExecutor } = await import(path.join(root, 'web-executor/js/node.ts')));

  publisher = await makeSigner(root);
  gateway = await startGateway();

  // The published bundle with PROXY_URL repointed: everything else is the
  // published module — its imports, its axiod, its expression code — and
  // the address is the patched source's own hash.
  const published = readFileSync(path.join(here, 'centralized-file-storage.bundle.js'), 'utf8');
  fsSource = published.replaceAll(
    'https://bootstrap-store-gateway.perspect3vism.workers.dev/',
    gateway.url,
  );
  if (fsSource === published) fail('PROXY_URL did not patch');
  fsAddress = languageHash(fsSource);

  // The system language + the shared store that serves the file-storage
  // meta and bundle by address.
  const localDir = path.join(root, 'bootstrap-languages/local');
  const languageLanguage = readFileSync(path.join(localDir, 'language-language.js'), 'utf8');
  const agentLanguage = readFileSync(path.join(localDir, 'agent-language.js'), 'utf8');
  const perspectiveLanguage = readFileSync(path.join(localDir, 'perspective-language.js'), 'utf8');
  languageLanguageAddress = languageHash(languageLanguage);
  const addresses = {
    agentLanguage: languageHash(agentLanguage),
    perspectiveLanguage: languageHash(perspectiveLanguage),
  };

  store = makeStore();
  rmDirs.push(store.dir);
  for (const [address, source, name] of [
    [addresses.agentLanguage, agentLanguage, 'local-agentLanguage'],
    [addresses.perspectiveLanguage, perspectiveLanguage, 'local-perspectiveLanguage'],
    [fsAddress, fsSource, 'centralized-file-storage'],
  ]) {
    store.putBundle(address, source);
    store.putMeta(address, await publisher.sign(languageMetaData(address, publisher.did, name)));
  }

  const seed = {
    languageLanguageBundle: languageLanguage,
    agentLanguage: addresses.agentLanguage,
    perspectiveLanguage: addresses.perspectiveLanguage,
    trustedAgents: [publisher.did],
    knownLinkLanguages: [],
    languageSettings: {
      [languageLanguageAddress]: { storagePath: store.dir },
    },
  };

  const executor = await startWebExecutor({ config: { seed }, logLevel: process.env.FS_TEST_LOG || 'error' });
  stop = () => executor.terminate();
  ad4m = new Ad4mClient(URL_, '', { webSocketImpl: executor.WorkerSocket });
  const did = (await ad4m.agent.generate('fs-test-pass')).did
    ?? (await ad4m.agent.status()).did;
  if (!did?.startsWith('did:key:')) fail(`agent did: ${did}`);
}

const withDeadline = async (what, promise, ms) => {
  let timer;
  try {
    return await Promise.race([
      promise,
      new Promise((_, reject) => { timer = setTimeout(() => reject(new Error(`${what} took longer than ${ms} ms`)), ms); }),
    ]);
  } finally {
    clearTimeout(timer);
  }
};

const cases = [
  ['language.get installs the patched file-storage bundle by address', async () => {
    const handle = await withDeadline('language.get', ad4m.languages.byAddress(fsAddress), 20000);
    if (!handle) fail('no handle');
    if (handle.address !== fsAddress) fail(`address ${handle.address}`);
    return `installed ${fsAddress.slice(0, 16)}…`;
  }],
  ['expression.create posts to the stub gateway and answers the file hash', async () => {
    const fileData = {
      name: 'avatar.png',
      file_type: 'image/png',
      data_base64: Buffer.from('a small profile image').toString('base64'),
    };
    const before = Date.now();
    const url = await withDeadline(
      'expression.create',
      ad4m.expression.create(fileData, fsAddress),
      15000,
    );
    const ms = Date.now() - before;
    // The answer is the expression URL "<language>://<content hash>"; the
    // hash is the CIDv1 ("bafk…") host_hash computes on this branch.
    const prefix = `${fsAddress}://`;
    if (typeof url !== 'string' || !url.startsWith(prefix)) {
      fail(`expression.create answered ${JSON.stringify(url)}`);
    }
    const address = url.slice(prefix.length);
    if (!address.startsWith('bafk')) fail(`expression address ${address}`);
    if (gateway.state.posted !== 1) fail(`the stub saw ${gateway.state.posted} POSTs`);
    const [key, value] = [...gateway.objects.entries()][0];
    if (key !== address) fail(`stored key ${key} != address ${address}`);
    const stored = JSON.parse(value);
    // size is the decoded byte length ("a small profile image" is 21 bytes)
    if (stored.data.name !== 'avatar.png' || stored.data.size !== 21) {
      fail(`stored metadata ${JSON.stringify(stored.data)}`);
    }
    if (stored.author !== (await ad4m.agent.status()).did) {
      fail(`author ${stored.author}`);
    }
    return `address ${address.slice(0, 16)}… in ${ms} ms`;
  }],
  ['expression.get reads the file expression back through the stub', async () => {
    const fileData = {
      name: 'second.png',
      file_type: 'image/png',
      data_base64: Buffer.from('a second image').toString('base64'),
    };
    const url = await withDeadline(
      'expression.create (2)',
      ad4m.expression.create(fileData, fsAddress),
      15000,
    );
    const expression = await withDeadline(
      'expression.get',
      ad4m.expression.get(url),
      15000,
    );
    if (!expression) fail('expression.get answered null');
    const data = typeof expression.data === 'string' ? JSON.parse(expression.data) : expression.data;
    if (data.name !== 'second.png') fail(`data ${JSON.stringify(data)}`);
    return `read back "${data.name}"`;
  }],
  ['expression.create on an unregistered language fails fast with Language not found', async () => {
    // The fix for "cannot work must fail fast": an address with no
    // registered runtime gets native's NotFound, not a timeout.
    const missing = languageHash('export const name = "nobody-registered-this";\n');
    const before = Date.now();
    const error = await ad4m.expression
      .create({}, missing)
      .then(() => fail('an unregistered language created an expression'))
      .catch((e) => e);
    const ms = Date.now() - before;
    const message = error?.message ?? String(error);
    if (!message.includes('Language not found')) {
      fail(`expected "Language not found", got: ${message}`);
    }
    if (ms > 10000) fail(`the refusal took ${ms} ms`);
    return `"${message.split(':')[0]}" in ${ms} ms`;
  }],
];

let only = process.argv[2];

console.log('file-storage (centralized, stub gateway) — web executor');
try {
  await setUp();
  for (const [name, run] of cases) {
    if (only && !name.includes(only)) continue;
    const t0 = Date.now();
    const detail = await run();
    console.log(`  ok  ${name}  (${Date.now() - t0} ms)${detail ? `  — ${detail}` : ''}`);
  }
  console.log('all file-storage cases passed');
} finally {
  if (stop) await stop();
  if (gateway) await gateway.close();
  for (const dir of rmDirs) rmSync(dir, { recursive: true, force: true });
}
// The client's WorkerSocket keeps the loop alive past `terminate`.
process.exit(0);
