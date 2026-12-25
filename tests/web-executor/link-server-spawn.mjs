// Spawns the repo's link-server for a web-executor test: a free port, a temp
// data dir, `--auto-admit` (a DID that signs the auth challenge joins the
// room's ACL — the test's two executors are the only users), readiness on
// `/health`. `close()` ends it and removes the data dir.
//
//   const linkServer = await spawnLinkServer();   // { url, port, close }
//
// Needs `link-server/dist` built once (`pnpm --filter @coasys/link-server
// install && pnpm --filter @coasys/link-server build` from the repo root).

import { spawn } from 'node:child_process';
import { createServer } from 'node:net';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const here = dirname(fileURLToPath(import.meta.url));
const LINK_SERVER = join(here, '..', '..', 'link-server', 'dist', 'index.js');

const freePort = () =>
  new Promise((resolve, reject) => {
    const probe = createServer();
    probe.once('error', reject);
    probe.listen(0, '127.0.0.1', () => {
      const { port } = probe.address();
      probe.close(() => resolve(port));
    });
  });

export async function spawnLinkServer({ startTimeoutMs = 15000 } = {}) {
  const port = await freePort();
  const dataDir = await mkdtemp(join(tmpdir(), 'ad4m-link-server-'));
  const child = spawn(
    process.execPath,
    [LINK_SERVER, '--port', String(port), '--data', dataDir, '--auto-admit'],
    { stdio: ['ignore', 'pipe', 'pipe'] },
  );
  const output = [];
  const record = (chunk) => {
    output.push(chunk.toString());
    if (output.length > 200) output.shift();
  };
  child.stdout.on('data', record);
  child.stderr.on('data', record);

  const url = `http://127.0.0.1:${port}`;
  const deadline = Date.now() + startTimeoutMs;
  for (;;) {
    if (child.exitCode !== null) {
      throw new Error(`link-server exited ${child.exitCode} before readiness:\n${output.join('')}`);
    }
    try {
      if ((await fetch(`${url}/health`)).ok) break;
    } catch {
      /* not listening yet */
    }
    if (Date.now() > deadline) {
      child.kill('SIGKILL');
      throw new Error(`link-server did not answer /health in ${startTimeoutMs} ms:\n${output.join('')}`);
    }
    await new Promise((r) => setTimeout(r, 100));
  }

  return {
    url,
    port,
    output,
    async close() {
      if (child.exitCode === null) {
        child.kill('SIGTERM');
        await Promise.race([
          new Promise((r) => child.once('exit', r)),
          new Promise((r) => setTimeout(r, 5000)).then(() => child.kill('SIGKILL')),
        ]);
      }
      await rm(dataDir, { recursive: true, force: true });
    },
  };
}
