// Phase A1: the web executor's agent survives a restart. The core's files (`rt::fs`: agent
// file, profiles) write through to a file store and come back at the next boot; the agent comes
// back locked and opens only with its passphrase. The Node entry's store is a directory
// (`startWebExecutor({ files: dir })`, node-file-store.ts); the browser's is IndexedDB
// (file-store.ts), same interface. One line per case; exit 0 when all pass.
//
//   bash scripts/web-executor/build.sh         # once: web-executor/pkg/node
//   (cd core && pnpm run build)                # once: core/lib
//   node tests/web-executor/persistence.test.mjs

import { fileURLToPath } from 'node:url';
import { chmod, mkdtemp, readdir, rm, stat } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import path from 'node:path';

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(here, '../..');
const fail = (msg) => { throw new Error(msg); };
const URL_ = 'http://web-executor.invalid';
const PASSPHRASE = 'a1-passphrase';

let Ad4mClient, startWebExecutor, dir, host, ad4m, did;
async function setUp() {
  ({ Ad4mClient } = await import(path.join(root, 'core/lib/index.js')));
  ({ startWebExecutor } = await import(path.join(root, 'web-executor/js/node.ts')));
  dir = await mkdtemp(path.join(tmpdir(), 'ad4m-web-a1-'));
}
const start = async (files, extra = {}) => {
  host = await startWebExecutor({ files: files ?? undefined, quiet: true, logLevel: 'error', ...extra });
  ad4m = new Ad4mClient(URL_, '', { webSocketImpl: host.WorkerSocket });
};

const cases = [
  ['first boot: no agent, the files persist', async () => {
    await start(dir);
    const status = await ad4m.agent.status();
    if (status.isInitialized) fail(`initialized on an empty store: ${JSON.stringify(status)}`);
    const { persistent } = await host.call('files.status');
    if (!persistent) fail('files.status: not persistent');
    const generated = await ad4m.agent.generate(PASSPHRASE);
    if (!generated.isUnlocked) fail(`generate: ${JSON.stringify(generated)}`);
    did = generated.did;
    await host.call('files.flush');
    const stored = (await readdir(dir)).map(decodeURIComponent);
    if (!stored.some((p) => p.endsWith('agent.json'))) fail(`stored: ${stored}`);
    const dirMode = (await stat(dir)).mode & 0o777;
    if (dirMode !== 0o700) fail(`dir mode ${dirMode.toString(8)}, want 700`);
    for (const name of await readdir(dir)) {
      const mode = (await stat(path.join(dir, name))).mode & 0o777;
      if (mode !== 0o600) fail(`${name} mode ${mode.toString(8)}, want 600`);
    }
    await host.terminate();
    return `generated ${did.slice(0, 20)}…, stored ${stored.length} file(s)`;
  }],
  ['restart: the agent is back, locked', async () => {
    await start(dir);
    const status = await ad4m.agent.status();
    if (!status.isInitialized) fail(`not initialized after restart: ${JSON.stringify(status)}`);
    if (status.isUnlocked) fail('unlocked without a passphrase');
    if (status.did !== did) fail(`did ${status.did}, want ${did}`);
    return `${status.did.slice(0, 20)}… locked`;
  }],
  ['a wrong passphrase does not open it', async () => {
    const status = await ad4m.agent.unlock('not-the-passphrase', false).catch((e) => ({ error: e.message }));
    if (!status.error && status.isUnlocked) fail('unlocked with a wrong passphrase');
    return 'refused';
  }],
  ['the passphrase opens it and it signs', async () => {
    const status = await ad4m.agent.unlock(PASSPHRASE, false);
    if (!status.isUnlocked) fail(`unlock: ${JSON.stringify(status)}`);
    if (status.did !== did) fail(`did ${status.did}`);
    // A signing call needs the unlocked key: a perspective with a link signs it.
    const p = await ad4m.perspective.add('a1');
    const link = await ad4m.perspective.addLink(p.uuid, { source: 'test://a1/s', predicate: 'test://a1/p', target: 'test://a1/t' });
    if (link.author !== did) fail(`link author ${link.author}`);
    await host.terminate();
    return 'unlocked, signed a link';
  }],
  ['a restart restores the stored perspective, counted in the boot progress', async () => {
    const seen = [];
    await start(dir, { onProgress: (p) => seen.push(p) });
    // The restore runs after the Worker's ready — wait for its closing emit
    // (the detail line the boot log shows), then read the counted steps back.
    const steps = () => seen.filter((p) => p.phase === 'perspective a1');
    for (let i = 0; i < 400 && !steps().some((p) => p.detail != null); i++)
      await new Promise((r) => setTimeout(r, 50));
    // The boot plan's "n of m" step…
    if (!steps().some((p) => p.index === 1 && p.total === 1))
      fail(`no "perspective a1" step in ${JSON.stringify(seen.map((p) => p.phase))}`);
    // …and its row count while the links restore.
    if (!steps().some((p) => p.status === 'restoring' && (p.total ?? 0) >= 1))
      fail(`no counted restore in ${JSON.stringify(steps())}`);
    await host.terminate();
    return `restored in ${steps().length} updates`;
  }],
  ['a replaced file keeps a stricter mode', async () => {
    const { directoryFileStore } = await import(path.join(root, 'web-executor/js/node-file-store.ts'));
    const d = await mkdtemp(path.join(tmpdir(), 'ad4m-web-a1-mode-'));
    try {
      const store = await directoryFileStore(path.join(d, 'files'));
      const enc = (t) => new TextEncoder().encode(t);
      await store.put('/w/agent.json', enc('a'));
      const file = path.join(d, 'files', encodeURIComponent('/w/agent.json'));
      await chmod(file, 0o400);
      await store.put('/w/agent.json', enc('b'));
      const mode = (await stat(file)).mode & 0o777;
      if (mode !== 0o400) fail(`replaced mode ${mode.toString(8)}, want 400`);
      const [[, bytes]] = await store.load();
      if (new TextDecoder().decode(bytes) !== 'b') fail('content not replaced');
      const dirMode = (await stat(path.join(d, 'files'))).mode & 0o777;
      if (dirMode !== 0o700) fail(`dir mode ${dirMode.toString(8)}`);
      return 'kept 400';
    } finally {
      await rm(d, { recursive: true, force: true });
    }
  }],
  ['terminate reports a write that failed', async () => {
    const ro = await mkdtemp(path.join(tmpdir(), 'ad4m-web-a1-ro-'));
    try {
      await start(ro);
      await chmod(ro, 0o500);
      await ad4m.agent.generate(PASSPHRASE);
      const error = await host.terminate().then(() => null, (e) => e);
      if (!error) fail('terminate resolved although the write failed');
      return `rejected: ${String(error.message ?? error).slice(0, 60)}`;
    } finally {
      await chmod(ro, 0o700);
      await rm(ro, { recursive: true, force: true });
    }
  }],
  ['no store starts empty', async () => {
    await start(null);
    const status = await ad4m.agent.status();
    if (status.isInitialized) fail('an executor without a store saw an agent');
    const { persistent } = await host.call('files.status');
    if (persistent) fail('persistent without a store');
    await host.terminate();
    return 'in memory only';
  }],
];

let passed = 0;
let setUpError = null;
try { await setUp(); } catch (e) { setUpError = e; }
for (const [name, run] of cases) {
  if (setUpError) {
    console.log(`${name}: FAIL set-up: ${setUpError.message.split('\n')[0]}`);
    continue;
  }
  try {
    console.log(`${name}: ${await run()} ok`);
    passed++;
  } catch (e) {
    console.log(`${name}: FAIL ${e.message}`);
  }
}
console.log(`${passed} passed${passed === cases.length ? '' : `, ${cases.length - passed} failed`}`);
await host?.terminate().catch(() => {});
if (dir) await rm(dir, { recursive: true, force: true });
process.exit(passed === cases.length ? 0 : 1);
