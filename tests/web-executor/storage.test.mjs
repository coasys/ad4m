// Phase A2: the web executor's SQLite database survives a Worker restart. Node has no OPFS and
// no IndexedDB, so with a file store (`startWebExecutor({ files: dir })`) the database is an
// in-memory SQLite whose snapshot is a file of that store; without one it is memory. The
// browser's OPFS / IndexedDB rungs run the same Ad4mDb code on another VFS (spike:
// planning, A2). What persists here is what lives in SQLite: a perspective's record
// (its links are in Oxigraph, in memory until A3). One line per case; exit 0 when all pass.
//
//   bash scripts/web-executor/build.sh         # once: web-executor/pkg/node
//   (cd core && pnpm run build)                # once: core/lib
//   node tests/web-executor/storage.test.mjs

import { fileURLToPath } from 'node:url';
import { mkdtemp, readdir, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import path from 'node:path';

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(here, '../..');
const fail = (msg) => { throw new Error(msg); };
const URL_ = 'http://web-executor.invalid';
const PASSPHRASE = 'a2-passphrase';

let Ad4mClient, startWebExecutor, dir, host, ad4m, uuid;
async function setUp() {
  ({ Ad4mClient } = await import(path.join(root, 'core/lib/index.js')));
  ({ startWebExecutor } = await import(path.join(root, 'web-executor/js/node.ts')));
  dir = await mkdtemp(path.join(tmpdir(), 'ad4m-web-a2-'));
}
const start = async (files) => {
  host = await startWebExecutor({ files: files ?? undefined, quiet: true, logLevel: 'error' });
  ad4m = new Ad4mClient(URL_, '', { webSocketImpl: host.WorkerSocket });
};
const backends = (status) => status.skipped.map((s) => s.backend).join(',');

const cases = [
  ['with a file store: the database is its snapshot', async () => {
    await start(dir);
    const status = await host.call('storage.status');
    if (status.backend !== 'file-store' || !status.persistent) fail(`storage: ${JSON.stringify(status)}`);
    // Fallback order: OPFS, then IndexedDB, were tried first and said why not.
    if (backends(status) !== 'opfs,indexeddb') fail(`skipped: ${JSON.stringify(status.skipped)}`);
    await ad4m.agent.generate(PASSPHRASE);
    const p = await ad4m.perspective.add('kept across restarts');
    uuid = p.uuid;
    await host.terminate(); // flushes: snapshot + file store
    const stored = (await readdir(dir)).map(decodeURIComponent);
    if (!stored.some((f) => f.endsWith('ad4m_db.sqlite'))) fail(`stored: ${stored}`);
    return `perspective ${uuid.slice(0, 8)}…, ${stored.length} file(s) stored`;
  }],
  ['restart: the perspective is back from SQLite', async () => {
    await start(dir);
    const all = await ad4m.perspective.all();
    const kept = all.find((p) => p.uuid === uuid);
    if (!kept) fail(`not back: ${JSON.stringify(all.map((p) => p.uuid))}`);
    if (kept.name !== 'kept across restarts') fail(`name ${kept.name}`);
    await host.terminate();
    return `${all.length} perspective(s)`;
  }],
  ['without a file store: memory, and nothing from before', async () => {
    await start(null);
    const status = await host.call('storage.status');
    if (status.backend !== 'memory' || status.persistent) fail(`storage: ${JSON.stringify(status)}`);
    const all = await ad4m.perspective.all();
    if (all.length) fail(`an in-memory executor saw ${all.length} perspective(s)`);
    await host.terminate();
    return 'memory';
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
