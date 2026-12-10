// The status ops Connect's "ADAM status" panel and unlock prompt call (`agent.peek`,
// `executor.status`, `log.tail`): they answer while the boot still queues every RPC frame —
// a locked reload's `agent.status` waits out the whole boot, `agent.peek` does not. The
// Node entry serves the same ops, so the ordering is tested here against the real Worker.
//
//   bash scripts/web-executor/build.sh         # once: web-executor/pkg/node
//   (cd core && pnpm run build)                # once: core/lib
//   node tests/web-executor/status-ops.test.mjs

import { Worker } from 'node:worker_threads';
import { fileURLToPath } from 'node:url';
import { readFileSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import path from 'node:path';

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(here, '../..');
const fail = (msg) => { throw new Error(msg); };
const URL_ = 'http://web-executor.invalid';
const PASSPHRASE = 'status-ops-pass';
const AGENT_FILE = '/ad4m-web/ad4m/agent.json';

let Ad4mClient, startWebExecutor, WorkerHost, plannedStop, mainnetSeed, dir, did;

async function setUp() {
  ({ Ad4mClient } = await import(path.join(root, 'core/lib/index.js')));
  ({ startWebExecutor } = await import(path.join(root, 'web-executor/js/node.ts')));
  ({ WorkerHost } = await import(path.join(root, 'web-executor/js/WorkerSocket.ts')));
  ({ plannedStop } = await import(path.join(root, 'web-executor/js/stop.ts')));
  mainnetSeed = JSON.parse(readFileSync(path.join(root, 'rust-executor/src/mainnet_seed.json'), 'utf8'));
  dir = await mkdtemp(path.join(tmpdir(), 'ad4m-web-status-'));
}

/**
 * A Worker the test drives itself (node.ts does this inside `startWebExecutor`): `boot` is
 * sent but not awaited, so calls land while the boot still runs — `startWebExecutor` would
 * resolve only once the Worker answers `ready`.
 */
function startWorker(files) {
  const worker = new Worker(new URL('../../web-executor/js/node-worker.ts', import.meta.url), {
    workerData: { files, quiet: true },
  });
  const host = new WorkerHost((message) => worker.postMessage(message));
  worker.on('message', (message) => host.receive(message));
  worker.on('error', (error) => host.died(`web executor Worker failed: ${error.message}`));
  worker.on('exit', (code) => host.died(`web executor Worker exited with code ${code}`));
  host.boot({}, 'error');
  return { worker, host };
}

const cases = [
  ['agent.peek answers while the boot still queues RPC frames', async () => {
    const { worker, host } = startWorker(dir);
    try {
      let ready = false;
      host.ready.then(() => { ready = true; });
      // agent.status on a socket cannot answer before the boot; agent.peek reads the stored
      // agent file ahead of it — that is what shows the unlock prompt at once.
      const order = [];
      const peekP = host.call('agent.peek').then((r) => { order.push('peek'); return r; });
      const statusP = (async () => {
        const ad4m = new Ad4mClient(URL_, '', { webSocketImpl: host.WorkerSocket });
        return ad4m.agent.status().then((s) => { order.push('status'); return s; });
      })();
      const peek = await peekP;
      if (ready) fail('agent.peek answered only once the boot was done');
      if (order[0] !== 'peek') fail('agent.status answered before agent.peek');
      if (!peek.initialized) fail(`peek saw no stored agent: ${JSON.stringify(peek)}`);
      if (peek.did !== did) fail(`peek did ${peek.did}, want ${did}`);
      const status = await statusP;
      if (status.isUnlocked) fail('a reloaded agent came back unlocked');
      return `peek first (did ${String(did).slice(0, 20)}…), then locked status`;
    } finally {
      await plannedStop(host, () => worker.terminate()).catch(() => {});
    }
  }],

  ['agent.peek on an empty store says uninitialized, without a store too', async () => {
    const empty = await mkdtemp(path.join(tmpdir(), 'ad4m-web-status-empty-'));
    try {
      const host = await startWebExecutor({ files: empty, quiet: true, logLevel: 'error' });
      try {
        const peek = await host.call('agent.peek');
        if (peek.initialized || peek.did !== null) fail(`empty store: ${JSON.stringify(peek)}`);
      } finally {
        await host.terminate();
      }
      const noStore = await startWebExecutor({ quiet: true, logLevel: 'error' });
      try {
        const peek = await noStore.call('agent.peek');
        if (peek.initialized || peek.did !== null) fail(`no store: ${JSON.stringify(peek)}`);
      } finally {
        await noStore.terminate();
      }
      return 'both uninitialized';
    } finally {
      await rm(empty, { recursive: true, force: true });
    }
  }],

  ['executor.status reports version, commit and the languages', async () => {
    const host = await startWebExecutor({
      files: dir,
      quiet: true,
      logLevel: 'error',
      config: { seed: mainnetSeed, languageLanguageOnly: true },
    });
    try {
      const ad4m = new Ad4mClient(URL_, '', { webSocketImpl: host.WorkerSocket });
      const status = await host.call('executor.status');
      if (typeof status.version !== 'string' || !status.version) fail(`version: ${JSON.stringify(status)}`);
      if (typeof status.commit !== 'string') fail(`commit: ${JSON.stringify(status)}`);
      if (!Array.isArray(status.languages)) fail(`languages: ${JSON.stringify(status)}`);
      // The boot plan's one entry (languageLanguageOnly) appears once the system load starts.
      let planned;
      for (let i = 0; i < 200 && !planned; i++) {
        const now = await host.call('executor.status');
        planned = now.languages.find((l) => l.address);
        if (!planned) await new Promise((r) => setTimeout(r, 100));
      }
      if (!planned) fail(`the seed's language is not listed: ${JSON.stringify(status.languages)}`);
      if (!['pending', 'loading', 'ready', 'failed'].includes(planned.state)) {
        fail(`state: ${JSON.stringify(planned)}`);
      }
      const generated = await ad4m.agent.unlock(PASSPHRASE, false);
      if (!generated.isUnlocked) fail(`unlock: ${JSON.stringify(generated)}`);
      // The plan's first entry is the language language, and the unlock waited it out:
      // `ready` for sure. The rest (pending/loading) is the plan it would install without
      // languageLanguageOnly — the panel lists them all.
      let done;
      for (let i = 0; i < 200; i++) {
        done = await host.call('executor.status');
        if (done.languages[0]?.state === 'ready' || done.languages[0]?.state === 'failed') break;
        await new Promise((r) => setTimeout(r, 100));
      }
      if (done.languages[0]?.state !== 'ready') {
        fail(`after unlock: ${JSON.stringify(done.languages)}`);
      }
      for (const l of done.languages) {
        if (typeof l.address !== 'string' || !['pending', 'loading', 'ready', 'failed'].includes(l.state)) {
          fail(`entry: ${JSON.stringify(l)}`);
        }
      }
      const byState = (s) => done.languages.filter((l) => l.state === s).length;
      return `v${done.version} (${done.commit || 'no commit'}): ${done.languages.length} languages — ${byState('ready')} ready, ${byState('loading')} loading, ${byState('pending')} pending, ${byState('failed')} failed`;
    } finally {
      await host.terminate();
    }
  }],

  ['log.tail caps each line, so 300 lines stay a bounded reply', async () => {
    const { consoleTail, TAIL_LINE_CHARS } = await import(path.join(root, 'web-executor/js/worker.ts'));
    const saved = Object.fromEntries(['debug', 'log', 'info', 'warn', 'error'].map((l) => [l, console[l]]));
    try {
      for (const level of Object.keys(saved)) console[level] = () => {};
      const lines = consoleTail(3);
      console.log('x'.repeat(TAIL_LINE_CHARS * 10));
      console.log('short');
      if (lines.length !== 2) fail(`${lines.length} lines`);
      if (lines[0].length > TAIL_LINE_CHARS + 40) fail(`a ${lines[0].length}-char line kept`);
      if (!/more chars\]$/.test(lines[0])) fail(`no truncation marker: ${lines[0].slice(-40)}`);
      if (lines[1] !== '[log] short') fail(`short line ${lines[1]}`);
      return `long line kept as ${lines[0].length} chars`;
    } finally {
      Object.assign(console, saved);
    }
  }],

  ['log.tail keeps the boot phase timings', async () => {
    const host = await startWebExecutor({ quiet: true, logLevel: 'warn' });
    try {
      const { lines } = await host.call('log.tail');
      if (!Array.isArray(lines)) fail(`lines: ${JSON.stringify(lines)}`);
      const timing = lines.filter((line) => /\[ad4m boot\] phase \w+ took \d+ ms/.test(line));
      if (timing.length === 0) fail(`no phase timing in the tail: ${JSON.stringify(lines.slice(0, 5))}`);
      return `${lines.length} lines, timings: ${timing.length}`;
    } finally {
      await host.terminate();
    }
  }],
];

// Run 1 makes the stored agent run 2's peek then reads back (the case order matters).
const prepare = async () => {
  const host = await startWebExecutor({
    files: dir, quiet: true, logLevel: 'error',
    config: { seed: mainnetSeed, languageLanguageOnly: true },
  });
  try {
    const ad4m = new Ad4mClient(URL_, '', { webSocketImpl: host.WorkerSocket });
    const generated = await ad4m.agent.generate(PASSPHRASE);
    if (!generated.isUnlocked) fail(`generate: ${JSON.stringify(generated)}`);
    did = generated.did;
    await host.call('files.flush');
  } finally {
    await host.terminate();
  }
  const stored = await readFileSync(path.join(dir, encodeURIComponent(AGENT_FILE)));
  if (!stored.length) fail('the agent file was not written');
};

let passed = 0;
let setUpError = null;
try {
  await setUp();
  await prepare();
} catch (e) {
  setUpError = e;
}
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
if (dir) await rm(dir, { recursive: true, force: true });
process.exit(passed === cases.length ? 0 : 1);
