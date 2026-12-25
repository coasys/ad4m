// Phase A4: one leader tab per origin runs the Worker; the other tabs reach it over a
// BroadcastChannel through the same WorkerSocket surface, so the unchanged Ad4mClient runs on
// them. Node has Web Locks (`navigator.locks`) and BroadcastChannel in one process, so each
// "tab" here is one `startTab` in this process: its own channel object, its own lock request.
// Closing a tab = `tab.close()`: it lets go of the lock as the browser does at unload.
//
// Part 1 (no Wasm): the leader's backend is a fake Worker (echo core), so the election, the
// transport, a leader change and stale-leader traffic are tested without a build.
// Part 2 (needs the build): the leader runs the real web executor (node.ts); a follower's
// Ad4mClient generates an agent, the leader closes, the follower becomes leader, boots from
// the same file store and sees the agent again.
//
// Not covered here: two real browser tabs (separate event loops, the lock released by a tab
// kill rather than a call), OPFS SAHPool ownership. That is A5 (Playwright).
//
//   node tests/web-executor/multitab.test.mjs                  # part 2 fails without the build
//   bash scripts/web-executor/build.sh && (cd core && pnpm run build)   # for part 2

import { fileURLToPath } from 'node:url';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import path from 'node:path';

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(here, '../..');
const fail = (msg) => { throw new Error(msg); };
const within = (ms, promise, what) => Promise.race([
  promise,
  new Promise((_, reject) => setTimeout(() => reject(new Error(`no ${what} within ${ms} ms`)), ms)),
]);
const tick = (ms = 20) => new Promise((resolve) => setTimeout(resolve, ms));
// No fixed sleeps: a wait is an observable — a reply, a close event, or `cond`
// polled at 20 ms until it shows (`ms` bounds the poll).
const until = async (cond, ms = 2000) => {
  const end = Date.now() + ms;
  while (!(await cond())) {
    if (Date.now() > end) throw new Error('condition not met in time');
    await new Promise((r) => setTimeout(r, 20));
  }
};

const { startTab } = await import(path.join(root, 'web-executor/js/multitab.ts'));
const { WorkerHost } = await import(path.join(root, 'web-executor/js/WorkerSocket.ts'));

let origin = 0;
/** A fresh lock + channel name per case, as if each case were its own origin. */
const names = () => { origin++; return { lockName: `ad4m-a4-test-${origin}`, channelName: `ad4m-a4-test-${origin}` }; };

/** A fake Worker: a WorkerHost whose core echoes every frame back as `echo:<boot n>:<text>`. */
let boots = 0;
async function echoLeader() {
  const n = ++boots;
  let host;
  host = new WorkerHost((message) => queueMicrotask(() => {
    switch (message.op) {
      case 'boot': host.receive({ op: 'ready' }); break;
      case 'send': host.receive({ op: 'frame', cid: message.cid, text: `echo:${n}:${message.text}` }); break;
      case 'call': host.receive({ op: 'reply', id: message.id, ok: true, result: { call: message.call, boot: n } }); break;
      // The real core answers a `close` with the connection's `closed` — the fake does too.
      case 'close': host.receive({ op: 'closed', cid: message.cid, code: 1000, reason: 'closed' }); break;
    }
  }));
  host.boot();
  await host.ready;
  return { host, stop: () => host.shutDown() };
}

const opened = (socket) => new Promise((resolve, reject) => {
  socket.addEventListener('open', resolve);
  socket.addEventListener('close', (e) => reject(new Error(`closed ${e.code} ${e.reason}`)));
});
const nextMessage = (socket) => new Promise((resolve) => socket.addEventListener('message', (e) => resolve(e.data), { once: true }));
const closeOf = (socket) => new Promise((resolve) => socket.addEventListener('close', resolve));

const cases = [];
const test = (name, fn) => cases.push([name, fn]);

test('the first tab leads; a second follows', async () => {
  const n = names();
  const a = startTab({ ...n, startLeader: echoLeader });
  await within(2000, a.leading, 'leader A');
  const b = startTab({ ...n, startLeader: echoLeader });
  // B's call reaching A's Worker proves it saw the leader's announce and follows.
  await within(2000, b.call('storage.status'), 'B reached the leader');
  if (a.role !== 'leader') fail(`A is ${a.role}`);
  if (b.role !== 'follower') fail(`B is ${b.role}`);
  if (boots !== 1) fail(`${boots} Workers booted, want 1`);
  a.close(); b.close();
});

test("a follower's socket reaches the leader's Worker", async () => {
  const n = names();
  const a = startTab({ ...n, startLeader: echoLeader });
  await a.leading;
  const b = startTab({ ...n, startLeader: echoLeader });
  const socket = new b.WorkerSocket('ws://x');
  await within(2000, opened(socket), 'open');
  socket.send('hi'); // sent at once: buffered until the leader took the connection
  const reply = await within(2000, nextMessage(socket), 'echo');
  if (!/^echo:\d+:hi$/.test(reply)) fail(`reply ${reply}`);
  const result = await within(2000, b.call('storage.status'), 'call reply');
  if (result.call !== 'storage.status') fail(`call ${JSON.stringify(result)}`);
  a.close(); b.close();
});

/** A fake Worker that honours tokens: `good` opens a session and greets it, others are refused (1008). */
const connects = [];
async function tokenLeader() {
  let host;
  host = new WorkerHost((message) => queueMicrotask(() => {
    switch (message.op) {
      case 'boot': host.receive({ op: 'ready' }); break;
      case 'connect':
        connects.push(message.token);
        if (message.token === 'good') host.receive({ op: 'frame', cid: message.cid, text: `session:${message.token}` });
        else host.receive({ op: 'closed', cid: message.cid, code: 1008, reason: 'no session for this token' });
        break;
    }
  }));
  host.boot();
  await host.ready;
  return { host, stop: () => host.shutDown() };
}

test("a follower's socket carries its URL token to the leader, which honours it", async () => {
  const n = names();
  const a = startTab({ ...n, startLeader: tokenLeader });
  await a.leading;
  const b = startTab({ ...n, startLeader: tokenLeader });
  connects.length = 0;
  const socket = new b.WorkerSocket('ws://x/graphql?token=good');
  const greeting = nextMessage(socket);
  await within(2000, opened(socket), 'open');
  const text = await within(2000, greeting, 'session greeting');
  if (text !== 'session:good') fail(`greeting ${text}`);
  if (connects.length !== 1 || connects[0] !== 'good') fail(`leader saw tokens ${JSON.stringify(connects)}`);
  const refused = new b.WorkerSocket('ws://x/graphql?token=bad');
  const close = await within(2000, closeOf(refused), 'refusal');
  if (close.code !== 1008) fail(`refused close ${close.code} ${close.reason}`);
  if (connects[1] !== 'bad') fail(`leader saw tokens ${JSON.stringify(connects)}`);
  a.close(); b.close();
});

test('the leader closes: the follower leads, boots, its old sockets close 1012, a new one works', async () => {
  const n = names();
  const a = startTab({ ...n, startLeader: echoLeader });
  await a.leading;
  const b = startTab({ ...n, startLeader: echoLeader });
  const socket = new b.WorkerSocket('ws://x');
  await opened(socket);
  socket.send('one');
  await nextMessage(socket);
  const before = boots;
  const closed = closeOf(socket);
  // An in-flight call fails with the leader change, it does not hang.
  const inFlight = b.call('files.flush').then(() => 'answered', (e) => e.message);
  a.close();
  const close = await within(2000, closed, 'close on leader change');
  if (close.code !== 1012) fail(`close code ${close.code} ${close.reason}`);
  const callOutcome = await within(2000, inFlight, 'in-flight call outcome');
  if (callOutcome === 'answered') fail('a call across a leader change answered');
  await within(2000, b.leading, 'B leading');
  if (boots !== before + 1) fail('B did not boot its own Worker');
  const again = new b.WorkerSocket('ws://x');
  await opened(again);
  again.send('two');
  const reply = await within(2000, nextMessage(again), 'echo from new leader');
  if (reply !== `echo:${boots}:two`) fail(`reply ${reply}`);
  b.close();
});

test('three tabs: the leader closes, one follower leads, the other reconnects to it', async () => {
  const n = names();
  const a = startTab({ ...n, startLeader: echoLeader });
  await a.leading;
  const b = startTab({ ...n, startLeader: echoLeader });
  const c = startTab({ ...n, startLeader: echoLeader });
  // Both calls reaching A's Worker prove both tabs follow before A closes.
  await within(2000, Promise.all([b.call('storage.status'), c.call('storage.status')]), 'B and C reached A');
  const before = boots;
  a.close();
  await within(2000, Promise.race([b.leading, c.leading]), 'a new leader');
  const roles = [b.role, c.role].sort().join(',');
  if (roles !== 'follower,leader') fail(`roles ${roles}`);
  if (boots !== before + 1) fail(`${boots - before} Workers booted, want 1`);
  const follower = b.role === 'follower' ? b : c;
  // A call answered by the winner proves the loser saw its announce and follows
  // it — a call sent during the change is refused and retried by the poll.
  await within(2000, until(async () => {
    try { await follower.call('storage.status'); return true; } catch { return false; }
  }), 'follower reached the new leader');
  const socket = new follower.WorkerSocket('ws://x');
  await within(2000, opened(socket), 'open');
  socket.send('x');
  const reply = await within(2000, nextMessage(socket), 'echo');
  if (reply !== `echo:${boots}:x`) fail(`reply ${reply}`);
  b.close(); c.close();
});

test('a follower opened before any leader waits for one', async () => {
  const n = names();
  // Hold the lock elsewhere so no tab leads yet.
  let release;
  const held = new Promise((resolve) => { release = resolve; });
  const gotLock = new Promise((resolve) => navigator.locks.request(n.lockName, () => { resolve(); return held; }));
  await gotLock;
  const b = startTab({ ...n, startLeader: echoLeader });
  const socket = new b.WorkerSocket('ws://x');
  await opened(socket);
  socket.send('early');
  release();
  // B itself gets the lock: its follower socket closes 1012, the client redials locally.
  const close = await within(2000, closeOf(socket), 'close');
  if (close.code !== 1012) fail(`close ${close.code}`);
  await within(2000, b.leading, 'B leading');
  b.close();
});

test("a closed follower's connections end on the leader", async () => {
  const n = names();
  const a = startTab({ ...n, startLeader: echoLeader });
  await a.leading;
  const b = startTab({ ...n, startLeader: echoLeader });
  const socket = new b.WorkerSocket('ws://x');
  await opened(socket);
  socket.send('x');
  await nextMessage(socket);
  if (a.served !== 1) fail(`leader serves ${a.served}`);
  b.close();
  await within(2000, until(() => a.served === 0), 'leader drop of the closed follower');
  if (a.served !== 0) fail(`leader still serves ${a.served} after the follower closed`);
  a.close();
});

/** A probe tab: whether it got the lock (its fake Worker booted) by now. */
const probe = (n) => {
  let led = false;
  const tab = startTab({ ...n, startLeader: async () => { led = true; return echoLeader(); } });
  return { tab, get led() { return led; } };
};

test('a close during boot keeps the lock until the booting Worker stopped', async () => {
  const n = names();
  let booted;
  const boot = new Promise((resolve) => { booted = resolve; });
  let stopDone;
  const stopping = new Promise((resolve) => { stopDone = resolve; });
  let stopCalled = false;
  let startCalled = false;
  const a = startTab({ ...n, startLeader: async () => {
    startCalled = true;
    await boot;
    const leader = await echoLeader();
    return { host: leader.host, stop: () => { stopCalled = true; return stopping; } };
  } });
  await within(2000, until(() => startCalled), 'A\'s startLeader invoked');
  a.close(); // while startLeader is pending
  a.leading.catch(() => {});
  booted();
  const c = probe(n);
  // The probe's lock request queued behind A's is the sentinel: while the stop is
  // still pending the lock cannot pass, so led must stay false at that point.
  await within(2000, until(async () =>
    (await navigator.locks.query()).pending.some((l) => l.name === n.lockName)), 'probe lock queued');
  await within(2000, until(() => stopCalled), 'the Worker was stopped');
  if (c.led) fail('another tab led while the closed tab\'s Worker was still stopping');
  stopDone();
  await within(2000, c.tab.leading, 'probe leading after the stop');
  c.tab.close();
});

test('boot progress reaches the leading tab while its Worker still boots', async () => {
  const n = names();
  let finish;
  const gate = new Promise((resolve) => { finish = resolve; });
  const a = startTab({ ...n, startLeader: async (attach) => {
    const host = new WorkerHost(() => {});
    attach(host);
    host.receive({ op: 'progress', progress: { phase: 'wasm' } });
    await gate;
    host.receive({ op: 'progress', progress: { phase: 'storage' } });
    return { host, stop: () => host.shutDown() };
  } });
  const seen = [];
  a.onProgress = (update) => seen.push(update.phase);
  await tick(30);
  if (a.role !== 'follower') fail(`A is ${a.role} before its boot finished`);
  if (a.progress?.phase !== 'wasm') fail(`progress during boot is ${JSON.stringify(a.progress)}`);
  if (seen.join() !== 'wasm') fail(`listener saw ${seen.join()} during boot, want wasm`);
  finish();
  await within(2000, a.leading, 'leader A');
  if (seen.join() !== 'wasm,storage') fail(`listener saw ${seen.join()}`);
  a.close();
});

test('a tab that opens mid-boot gets the latest progress and then live updates', async () => {
  const n = names();
  let finish, host;
  const gate = new Promise((resolve) => { finish = resolve; });
  const a = startTab({ ...n, startLeader: async (attach) => {
    host = new WorkerHost(() => {});
    attach(host);
    host.receive({ op: 'progress', progress: { phase: 'wasm' } });
    await gate;
    return { host, stop: () => host.shutDown() };
  } });
  await tick(30);
  const b = startTab({ ...n, startLeader: echoLeader });
  const seen = [];
  b.onProgress = (update) => seen.push(update.phase);
  await tick(30);
  if (seen.join() !== 'wasm') fail(`B saw ${seen.join()} on open, want wasm`);
  host.receive({ op: 'progress', progress: { phase: 'storage' } });
  await tick(30);
  if (seen.join() !== 'wasm,storage') fail(`B saw ${seen.join()} during boot, want wasm,storage`);
  if (b.progress?.phase !== 'storage') fail(`B progress is ${JSON.stringify(b.progress)}`);
  finish();
  await within(2000, a.leading, 'leader A');
  a.close(); b.close();
});

test('close() inside onRoleChange releases the lock', async () => {
  const n = names();
  const a = startTab({ ...n, startLeader: echoLeader });
  a.onRoleChange = (role) => { if (role === 'leader') a.close(); };
  a.leading.catch(() => {});
  await within(2000, until(() => a.role === 'closed'), 'A closed');
  if (a.role !== 'closed') fail(`A is ${a.role}`);
  const c = probe(n);
  await within(2000, c.tab.leading, 'probe leading after A closed in onRoleChange');
  c.tab.close();
});

test('a throw in onRoleChange does not release the lock around a live Worker', async () => {
  const n = names();
  const reported = [];
  const savedReport = globalThis.reportError;
  globalThis.reportError = (e) => reported.push(e);
  try {
    const a = startTab({ ...n, startLeader: echoLeader });
    a.onRoleChange = () => { throw new Error('listener bug'); };
    await within(2000, a.leading, 'A leading');
    const c = probe(n);
    // The probe's request queued behind A's held lock is the sentinel: it cannot
    // have been granted — and so it cannot have led — while A's Worker runs.
    await within(2000, until(async () =>
      (await navigator.locks.query()).pending.some((l) => l.name === n.lockName)), 'probe lock queued');
    if (a.role !== 'leader') fail(`A is ${a.role}`);
    if (c.led) fail('a second tab led while A\'s Worker runs');
    if (!reported.some((e) => e?.message === 'listener bug')) fail('the listener error was not reported');
    a.onRoleChange = null;
    a.close();
    await within(2000, c.tab.leading, 'probe leading after A closed');
    c.tab.close();
  } finally {
    globalThis.reportError = savedReport;
  }
});

test('a leader whose Worker dies releases the lock and follows the next leader', async () => {
  const n = names();
  let kill;
  const a = startTab({ ...n, startLeader: async () => {
    const leader = await echoLeader();
    kill = () => leader.host.died('the core panicked');
    return leader;
  } });
  await within(2000, a.leading, 'A leading');
  const b = startTab({ ...n, startLeader: echoLeader });
  const socket = new b.WorkerSocket('ws://x');
  await opened(socket);
  // The Worker's death: the lock must pass to B — it must not stay with a Worker
  // that answers nothing — and A must follow again on a fresh remote.
  const closed = closeOf(socket);
  kill();
  await within(2000, b.leading, 'B leading after A\'s Worker died');
  if (a.role !== 'follower') fail(`A is ${a.role}`);
  await within(2000, closed, 'B\'s socket closed at the change');
  const again = new a.WorkerSocket('ws://x');
  await within(2000, opened(again), 'A socket on B');
  again.send('hi');
  const reply = await within(2000, nextMessage(again), 'echo from B');
  if (!/^echo:\d+:hi$/.test(reply)) fail(`reply ${reply}`);
  b.close(); a.close();
});

test('a crashed follower: the leader drops its connections when its lock goes', async () => {
  const n = names();
  const a = startTab({ ...n, startLeader: echoLeader });
  await within(2000, a.leading, 'leader A');
  // B's lifetime lock is real, but its release is test-driven: `crash()` is the
  // tab dying — the lock goes without `gone` or a channel close.
  let crash;
  const locks = {
    request: (name, options, callback) => name.includes(':f:')
      ? navigator.locks.request(name, options, () => new Promise((resolve) => { crash = resolve; }))
      : navigator.locks.request(name, options, callback),
  };
  const b = startTab({ ...n, startLeader: echoLeader, locks });
  const socket = new b.WorkerSocket('ws://x');
  await within(2000, opened(socket), 'open');
  socket.send('x');
  await nextMessage(socket);
  if (a.served !== 1) fail(`leader serves ${a.served}`);
  const closed = closeOf(socket);
  crash();
  await within(2000, until(() => a.served === 0), 'leader drops the dead follower');
  const close = await within(2000, closed, 'follower socket closed');
  if (!close.code) fail('the follower\'s socket did not close');
  b.close(); a.close();
});

// The browser entry's stop (browser.ts), on a fake `Worker` global: a planned stop flushes the
// database and the files, waits for the Worker's closed ack, and only then terminates.
test('browser stop: flush, closed ack, then terminate; a flush error surfaces', async () => {
  const log = [];
  let flushFails = false;
  let ackClose;
  const saved = globalThis.Worker;
  globalThis.Worker = class {
    #listeners = [];
    addEventListener(type, fn) { if (type === 'message') this.#listeners.push(fn); }
    #send(data) { queueMicrotask(() => { for (const fn of this.#listeners) fn({ data }); }); }
    postMessage(m) {
      if (m.op === 'boot') return this.#send({ op: 'ready' });
      if (m.op !== 'call') return;
      log.push(m.call);
      if (m.call === 'storage.status') return this.#send({ op: 'reply', id: m.id, ok: true, result: { backend: 'memory', persistent: false, skipped: [] } });
      if (m.call === 'files.flush') return this.#send(flushFails
        ? { op: 'reply', id: m.id, ok: false, error: 'disk full' }
        : { op: 'reply', id: m.id, ok: true });
      if (m.call === 'worker.close') { ackClose = () => this.#send({ op: 'reply', id: m.id, ok: true, result: { closed: true } }); }
    }
    terminate() { log.push('terminate'); }
  };
  try {
    const { startWebExecutor } = await import(path.join(root, 'web-executor/js/browser.ts'));
    const exec = await startWebExecutor({ files: null });
    log.length = 0;
    const stopped = exec.terminate();
    await within(2000, until(() => log.join(',') === 'files.flush,worker.close'), 'flush then close call');
    if (log.join(',') !== 'files.flush,worker.close') fail(`before the ack: ${log.join(',')}`);
    ackClose();
    await within(2000, stopped, 'stop');
    if (log.join(',') !== 'files.flush,worker.close,terminate') fail(`order ${log.join(',')}`);

    flushFails = true;
    const second = await startWebExecutor({ files: null });
    log.length = 0;
    const outcome = second.terminate().then(() => 'ok', (e) => e.message);
    await within(2000, until(() => log.includes('worker.close')), 'close call');
    ackClose();
    const result = await within(2000, outcome, 'failing stop');
    if (!/disk full/.test(result)) fail(`flush error not surfaced: ${result}`);
    if (!log.includes('terminate')) fail('the Worker was not terminated after a failed flush');
  } finally {
    globalThis.Worker = saved;
  }
});

// Part 2: the real core behind the leader. The build is a precondition: missing it
// fails the case (a missing prerequisite is a failure, not a skip).
const built = existsSync(path.join(root, 'web-executor/pkg/node')) && existsSync(path.join(root, 'core/lib/index.js'));
{
  test('real core: a follower generates an agent, the leader closes, the follower leads and sees it', async () => {
    if (!built) fail('needs web-executor/pkg/node and core/lib (`build.sh node` and `cd core && pnpm run build`)');
    const { Ad4mClient } = await import(path.join(root, 'core/lib/index.js'));
    const { startWebExecutor } = await import(path.join(root, 'web-executor/js/node.ts'));
    const dir = await mkdtemp(path.join(tmpdir(), 'ad4m-web-a4-'));
    const realLeader = async () => {
      const exec = await startWebExecutor({ logLevel: 'off', quiet: true, files: dir });
      return { host: exec.host, stop: () => exec.terminate() };
    };
    const n = names();
    try {
      const a = startTab({ ...n, startLeader: realLeader });
      await within(60000, a.leading, 'leader A');
      const b = startTab({ ...n, startLeader: realLeader });
      const ad4m = new Ad4mClient('http://web-executor.invalid', '', { webSocketImpl: b.WorkerSocket });
      const status = await within(30000, ad4m.agent.generate('a4-passphrase'), 'agent.generate');
      if (!status.did) fail('no DID');
      // No explicit flush: the leader's planned stop must flush the files and the database.
      a.close();
      await within(60000, b.leading, 'B leading');
      // The same client redials (backoff) and lands on B's own Worker, which rebuilt from storage.
      const after = await within(30000, ad4m.agent.status(), 'agent.status after the change');
      if (after.did !== status.did) fail(`DID ${after.did} != ${status.did}`);
      ad4m.close?.();
      b.close();
    } finally {
      await rm(dir, { recursive: true, force: true });
    }
  });
}

let failed = 0;
for (const [name, fn] of cases) {
  try {
    await fn();
    console.log(`${name}: ok`);
  } catch (e) {
    failed++;
    console.log(`${name}: FAIL ${e.message.split('\n')[0]}`);
  }
}
console.log(`${cases.length - failed} passed${failed ? `, ${failed} failed` : ''}`);
process.exit(failed ? 1 : 0);
