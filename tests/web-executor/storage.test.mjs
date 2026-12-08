// Phase A2: the web executor's SQLite database survives a Worker restart. Node has no OPFS and
// no IndexedDB, so with a file store (`startWebExecutor({ files: dir })`) the database is an
// in-memory SQLite whose snapshot is a file of that store; without one it is memory. The
// browser's OPFS rung runs the same Ad4mDb code on another VFS (spike:
// planning, A2). What persists here is what lives in SQLite: a perspective's record and,
// since A3, its links (Oxigraph is in memory on wasm32 and is rebuilt from the link rows at
// boot). One line per case; exit 0 when all pass.
//
//   bash scripts/web-executor/build.sh         # once: web-executor/pkg/node
//   (cd core && pnpm run build)                # once: core/lib
//   node tests/web-executor/storage.test.mjs

import { fileURLToPath } from 'node:url';
import { mkdtemp, readdir, rm, writeFile } from 'node:fs/promises';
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
    // OPFS was tried first and said why not (no IndexedDB VFS: no owner guard, no barrier).
    if (backends(status) !== 'opfs') fail(`skipped: ${JSON.stringify(status.skipped)}`);
    await ad4m.agent.generate(PASSPHRASE);
    const p = await ad4m.perspective.add('kept across restarts');
    uuid = p.uuid;
    // A3: links written one by one, in a batch, and one removed again.
    await ad4m.perspective.addLink(uuid, { source: 'test://a3/s', predicate: 'test://a3/p', target: 'test://a3/one' });
    await ad4m.perspective.addLinks(uuid, [
      { source: 'test://a3/s', predicate: 'test://a3/p', target: 'test://a3/two' },
      { source: 'test://a3/s', predicate: 'test://a3/p', target: 'test://a3/three' },
    ]);
    const gone = await ad4m.perspective.addLink(uuid, { source: 'test://a3/s', predicate: 'test://a3/p', target: 'test://a3/gone' });
    await ad4m.perspective.removeLink(uuid, gone);
    // Lal P1 (#2092): the same expression handed in again, then with a bad signature. The
    // store keeps the agent's proof and verdict; so must the row.
    const resubmitted = await ad4m.perspective.addLink(uuid, { source: 'test://a3/s', predicate: 'test://a3/p', target: 'test://a3/four' });
    await ad4m.perspective.addLinkExpression(uuid, resubmitted);
    await ad4m.perspective.addLinkExpression(uuid, { ...resubmitted, proof: { ...resubmitted.proof, signature: '00' } });
    // Lal P2 (#2092): a link signed with a non-canonical target, removed by the spelling the
    // store reads it back with.
    const spaced = await ad4m.perspective.addLink(uuid, { source: 'test://a3/s', predicate: 'test://a3/p', target: 'literal:string:a b' });
    await ad4m.perspective.removeLink(uuid, { ...spaced, data: { ...spaced.data, target: 'literal:string:a%20b' } });
    await host.terminate(); // flushes: snapshot + file store
    const stored = (await readdir(dir)).map(decodeURIComponent);
    if (!stored.some((f) => f.endsWith('ad4m_db.sqlite'))) fail(`stored: ${stored}`);
    return `perspective ${uuid.slice(0, 8)}…, ${stored.length} file(s) stored`;
  }],
  ['restart: the perspective and its links are back from SQLite', async () => {
    await start(dir);
    const all = await ad4m.perspective.all();
    const kept = all.find((p) => p.uuid === uuid);
    if (!kept) fail(`not back: ${JSON.stringify(all.map((p) => p.uuid))}`);
    if (kept.name !== 'kept across restarts') fail(`name ${kept.name}`);
    // A3: the links are back in Oxigraph, the removed one stays removed.
    const links = await ad4m.perspective.queryLinks(uuid, { source: 'test://a3/s' });
    const targets = links.map((l) => l.data.target).sort().join(',');
    if (targets !== 'test://a3/four,test://a3/one,test://a3/three,test://a3/two') fail(`links after restart: ${targets}`);
    // The agent signed them: they come back with the verdict they were stored with.
    const verdicts = [...new Set(links.map((l) => l.verdict?.kind ?? JSON.stringify(l.verdict)))].join(',');
    if (verdicts !== 'valid') fail(`verdicts after restart: ${verdicts}`);
    await host.terminate();
    return `${all.length} perspective(s), ${links.length} link(s)`;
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
  ['recorded in OPFS, OPFS unavailable: the boot fails, no empty memory database', async () => {
    // Node has no OPFS: a store whose owner record says `opfs` is a persistent owner this
    // Worker cannot open. Serving an empty memory database in its place would lose it.
    const recorded = await mkdtemp(path.join(tmpdir(), 'ad4m-web-a2-opfs-'));
    try {
      await writeFile(path.join(recorded, encodeURIComponent('/ad4m-web/db-backend')), 'opfs');
      let started = null;
      try {
        started = await startWebExecutor({ files: recorded, quiet: true, logLevel: 'error' });
      } catch (error) {
        if (!/recorded in OPFS/.test(error.message)) fail(`boot failed for another reason: ${error.message}`);
        return 'boot refused';
      }
      const status = await started.call('storage.status').catch((e) => ({ error: e.message }));
      await started.terminate();
      fail(`booted anyway: ${JSON.stringify(status)}`);
    } finally {
      await rm(recorded, { recursive: true, force: true });
    }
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
