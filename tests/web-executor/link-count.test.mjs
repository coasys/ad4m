// The `perspective.linkCount` test (S-perf): Connect's "ADAM status" panel used to take a
// whole `perspective.snapshot` per perspective per refresh — hundreds of MB of serialised
// links across the Worker boundary — to read `links.length`. `linkCount` answers that
// number from the store's index: no link is materialised or sent. These cases pin that the
// count is exactly what a snapshot's `links.length` would show — the same links, the same
// shown/invalid filtering — through adds, a removal and a second perspective.
//
//   bash scripts/web-executor/build.sh         # once: web-executor/pkg/node
//   (cd core && pnpm run build)                # once: core/lib
//   node tests/web-executor/link-count.test.mjs
//
// Red-first evidence: on the base every case after `setup` fails — `perspective.linkCount`
// is not registered, so the call answers method-not-found.

import { fileURLToPath } from 'node:url';
import path from 'node:path';

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(here, '../..');
const fail = (msg) => { throw new Error(msg); };

const URL_ = 'http://web-executor.invalid';
let host, ad4m, persp, other;

async function setUp() {
  const { Ad4mClient } = await import(path.join(root, 'core/lib/index.js'));
  const { startWebExecutor } = await import(path.join(root, 'web-executor/js/node.ts'));
  host = await startWebExecutor({ logLevel: process.env.LINKCOUNT_TEST_LOG || 'error' });
  ad4m = new Ad4mClient(URL_, '', { webSocketImpl: host.WorkerSocket });
  await ad4m.agent.generate('linkcount-passphrase');
  persp = await ad4m.perspective.add('counted');
}

const link = (n) => ({
  source: 'test://count/source',
  predicate: 'test://count/predicate',
  target: `test://count/target-${n}`,
});

// The invariant the method exists for: the number is a snapshot's `links.length`.
const both = async (perspective) => [
  await ad4m.perspective.linkCountByUUID(perspective.uuid),
  (await perspective.snapshot()).links.length,
];

const cases = [
  ['an empty perspective counts 0', async () => {
    const [count, snapshotLength] = await both(persp);
    if (count !== 0) fail(`count ${count}`);
    if (snapshotLength !== 0) fail(`snapshot ${snapshotLength}`);
    return '0 = snapshot 0';
  }],
  ['added links count the same as a snapshot lists', async () => {
    await persp.add(link('a'));
    await persp.add(link('b'));
    await persp.add(link('c'));
    const [count, snapshotLength] = await both(persp);
    if (count !== 3) fail(`count ${count}`);
    if (snapshotLength !== 3) fail(`snapshot ${snapshotLength}`);
    return `3 = snapshot ${snapshotLength}`;
  }],
  ['a removed link leaves the count', async () => {
    const stored = (await persp.get({ source: 'test://count/source' }))
      .find((l) => l.data.target === 'test://count/target-b');
    if (!stored) fail('the link to remove is gone');
    await persp.removeLinks([stored]);
    const [count, snapshotLength] = await both(persp);
    if (count !== 2) fail(`count ${count}`);
    if (snapshotLength !== 2) fail(`snapshot ${snapshotLength}`);
    return `2 = snapshot ${snapshotLength}`;
  }],
  ['another perspective counts its own', async () => {
    other = await ad4m.perspective.add('counted-other');
    await other.add(link('one-only'));
    const [mine, mineSnapshot] = await both(persp);
    const [theirs, theirSnapshot] = await both(other);
    if (mine !== 2 || mineSnapshot !== 2) fail(`first: ${mine} vs ${mineSnapshot}`);
    if (theirs !== 1 || theirSnapshot !== 1) fail(`second: ${theirs} vs ${theirSnapshot}`);
    return 'perspectives count independently';
  }],
  ['the proxy linkCount() is the same number', async () => {
    const viaProxy = await persp.linkCount();
    const viaClient = await ad4m.perspective.linkCountByUUID(persp.uuid);
    if (viaProxy !== 2 || viaProxy !== viaClient) {
      fail(`proxy ${viaProxy}, client ${viaClient}`);
    }
    return `${viaProxy} both ways`;
  }],
  ['an unknown uuid answers null', async () => {
    const count = await ad4m.perspective.linkCountByUUID('00000000-0000-0000-0000-000000000000');
    if (count !== null) fail(`unknown uuid: ${JSON.stringify(count)}`);
    return 'null';
  }],
  ['teardown', async () => {
    await host?.terminate();
    return 'worker gone';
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
await host?.terminate();
process.exit(passed === cases.length ? 0 : 1);
