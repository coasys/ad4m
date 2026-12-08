// The built-in abstract classes (#1446) on the web executor. Their shapes are read back from
// compiled-in SHACL through a scratch store, signed by a throwaway key; the wasm identity stub
// counts a good unanchored signature only for this executor's own signer, so that key must be
// counted as the executor's own there. Before the fix the first query over `ad4m://TextContent`
// (We's "Create Space") panicked the core: "built-in class TextContent: shape did not load".
// One line per case; exit 0 when all pass.
//
//   bash scripts/web-executor/build.sh         # once: web-executor/pkg/node
//   (cd core && pnpm run build)                # once: core/lib
//   node tests/web-executor/builtin-classes.test.mjs

import { fileURLToPath } from 'node:url';
import path from 'node:path';

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(here, '../..');
const fail = (msg) => { throw new Error(msg); };

const { Ad4mClient } = await import(path.join(root, 'core/lib/index.js'));
const { startWebExecutor } = await import(path.join(root, 'web-executor/js/node.ts'));
const host = await startWebExecutor({ quiet: true, logLevel: 'error' });
const ad4m = new Ad4mClient('http://web-executor.invalid', '', { webSocketImpl: host.WorkerSocket });
let uuid;

const cases = [
  ['boot and a perspective', async () => {
    const agent = await ad4m.agent.generate('builtin-classes');
    if (!agent.isUnlocked) fail(`generate: ${JSON.stringify(agent)}`);
    uuid = (await ad4m.perspective.add('builtin')).uuid;
    return uuid;
  }],
  ...['TextContent', 'Mentioning', 'Container'].map((name) => [`query ad4m://${name}`, async () => {
    const rows = await ad4m.perspective.modelQuery(uuid, `ad4m://${name}`, '{}');
    if (!Array.isArray(rows?.instances)) fail(`rows: ${JSON.stringify(rows)}`);
    return 'ok';
  }]),
  ['the core is still alive', async () => {
    const status = await ad4m.agent.status();
    if (!status.isUnlocked) fail(JSON.stringify(status));
    return 'ok';
  }],
];

let failed = 0;
for (const [name, run] of cases) {
  try { console.log(`PASS ${name}: ${await run()}`); }
  catch (e) { failed++; console.log(`FAIL ${name}: ${e.message}`); }
}
await host.terminate();
process.exit(failed ? 1 : 0);
