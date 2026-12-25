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
const { plannedStop } = await import(path.join(root, 'web-executor/js/stop.ts'));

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

/** Polls `check` (the only deterministic signal some states have), 10 ms or less between tries. */
const untilTrue = async (check, ms, what) => {
  const end = Date.now() + ms;
  while (Date.now() < end) {
    if (await check()) return;
    await tick(10);
  }
  fail(`no ${what} within ${ms} ms`);
};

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

test('a tab whose Worker died leads again: alone, and after another tab lost its Worker too', async () => {
  const n = names();
  const hosts = {};
  const leader = (name) => async (attach) => {
    const started = await echoLeader();
    hosts[name] = started.host;
    attach?.(started.host);
    return started;
  };
  const a = startTab({ ...n, startLeader: leader('a') });
  await within(2000, a.leading, 'A leading');
  const first = hosts.a;
  first.died('the test killed it');
  await untilTrue(() => a.role === 'leader' && hosts.a !== first, 5000, 'second lead of A');
  await within(2000, a.call('storage.status'), 'a call on the new Worker of A');
  const b = startTab({ ...n, startLeader: leader('b') });
  await within(2000, b.call('storage.status'), 'B follows');
  hosts.a.died('the test killed it');
  await untilTrue(() => b.role === 'leader', 5000, 'lead of B');
  await untilTrue(() => a.role === 'follower', 5000, 'A following');
  hosts.b.died('the test killed it');
  await untilTrue(() => a.role === 'leader', 5000, 'third lead of A');
  await within(2000, a.call('storage.status'), 'a call after both lost a Worker');
  a.close(); b.close();
});

test('a socket that moves to this tab\'s own Worker before it connected keeps its own token', async () => {
  let attach;
  const tab = startTab({ ...names(), startLeader: (hook) => { attach = hook; return new Promise(() => {}); } });
  await untilTrue(() => attach !== undefined, 2000, 'lock grant');
  const posted = [];
  const host = new WorkerHost((message) => posted.push(message));
  // In one turn: the sockets register, and the Worker's host attaches before their timers run.
  const scoped = new tab.WorkerSocket('ws://x/?token=good');
  const operator = new tab.WorkerSocket('ws://x/');
  const malformed = new tab.WorkerSocket('ws://x/?token=%');
  const closed = new tab.WorkerSocket('ws://x/?token=gone');
  const refusal = closeOf(malformed);
  closed.close();
  attach(host);
  if (posted.some((m) => m.op === 'connect')) fail(`connected with no token: ${JSON.stringify(posted)}`);
  await within(2000, Promise.all([opened(scoped), opened(operator)]), 'open');
  if ((await within(2000, refusal, 'refusal')).code !== 1008) fail('a malformed URL was not refused');
  scoped.send('after');
  const connected = posted.filter((m) => m.op === 'connect');
  if (JSON.stringify(connected.map((m) => m.token)) !== JSON.stringify(['good', ''])) fail(`connects ${JSON.stringify(connected)}`);
  const sent = posted.find((m) => m.op === 'send');
  if (sent?.cid !== connected[0].cid || sent.text !== 'after') fail(`send ${JSON.stringify(sent)}`);
  tab.close();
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
    // Answers worker ops (the leader's executor.status probe before it announces).
    let host;
    host = new WorkerHost((message) => queueMicrotask(() => {
      if (message.op === 'call') host.receive({ op: 'reply', id: message.id, ok: true, result: {} });
    }));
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

test("the early ops reach this tab's booting Worker before it leads; others wait there for ready", async () => {
  const n = names();
  let finish;
  const gate = new Promise((resolve) => { finish = resolve; });
  const calls = [];
  const a = startTab({ ...n, startLeader: async (attach) => {
    let host;
    host = new WorkerHost((message) => queueMicrotask(() => {
      if (message.op !== 'call') return;
      calls.push(message.call);
      // As worker.ts: only the early ops answer before ready.
      const reply = () => host.receive({ op: 'reply', id: message.id, ok: true, result: { call: message.call } });
      if (['agent.peek', 'executor.status', 'log.tail'].includes(message.call)) reply();
      else gate.then(reply);
    }));
    attach(host);
    await gate;
    return { host, stop: () => host.shutDown() };
  } });
  await tick(30);
  for (const op of ['agent.peek', 'executor.status', 'log.tail']) {
    const reply = await within(500, a.call(op), `${op} while booting`);
    if (reply.call !== op) fail(`${op} answered ${JSON.stringify(reply)}`);
  }
  let storage = false;
  void a.call('storage.status').then(() => { storage = true; }, () => {});
  await tick(30);
  if (storage) fail('storage.status skipped the boot');
  if (!calls.includes('storage.status')) fail('storage.status did not reach this tab\'s own Worker');
  if (a.role !== 'follower') fail(`A is ${a.role}`);
  finish();
  await within(2000, a.leading, 'leader A');
  await tick(10);
  if (!storage) fail('storage.status was not answered after the boot');
  a.close();
});

test('an early op called right after startTab, before the lock grant, is answered by the booting Worker', async () => {
  const n = names();
  let finish;
  const gate = new Promise((resolve) => { finish = resolve; });
  const a = startTab({ ...n, startLeader: async (attach) => {
    let host;
    host = new WorkerHost((message) => queueMicrotask(() => {
      if (message.op === 'call') host.receive({ op: 'reply', id: message.id, ok: true, result: { call: message.call } });
    }));
    attach(host);
    await gate;
    return { host, stop: () => host.shutDown() };
  } });
  // No tick: the grant has not landed, so nothing boots and no leader announced yet.
  const flushed = a.call('files.flush');
  const reply = await within(500, a.call('agent.peek'), 'agent.peek before the lock grant');
  if (reply.call !== 'agent.peek') fail(`agent.peek answered ${JSON.stringify(reply)}`);
  if (a.role !== 'follower') fail(`A is ${a.role}: the peek waited for boot`);
  finish();
  await within(2000, a.leading, 'leader A');
  // A non-early op from before the grant ran on this tab's Worker, not rejected at the lead.
  const flush = await within(500, flushed, 'files.flush from before the lock grant');
  if (flush.call !== 'files.flush') fail(`files.flush answered ${JSON.stringify(flush)}`);
  a.close();
});

/** A booting fake Worker: early ops answer at once, the rest run (counted) once `storage` resolves, unless terminated. */
function gatedWorker(storage) {
  const executed = [];
  const replies = [];
  let terminated = false;
  let host;
  host = new WorkerHost((message) => queueMicrotask(() => {
    if (terminated) return;
    if (message.op === 'send') {
      storage.then(() => { if (!terminated) executed.push(`frame:${message.text}`); });
      return;
    }
    if (message.op !== 'call') return;
    const run = () => {
      if (terminated) return;
      executed.push(message.call);
      replies.push(message.id);
      host.receive({ op: 'reply', id: message.id, ok: true, result: { call: message.call } });
    };
    if (['agent.peek', 'executor.status', 'log.tail'].includes(message.call)) run();
    else storage.then(run);
  }));
  const abort = () => { terminated = true; host.died('aborted'); };
  return { host, abort, executed, replies, get terminated() { return terminated; } };
}

test('a mutation queued before the lock grant runs once on promotion, with one reply', async () => {
  const n = names();
  let finish;
  const storage = new Promise((resolve) => { finish = resolve; });
  let w;
  const a = startTab({ ...n, startLeader: async (attach) => {
    w = gatedWorker(storage);
    attach(w.host, w.abort);
    await storage;
    return { host: w.host, stop: () => w.host.shutDown() };
  } });
  // No tick: queued on the relay before the grant, then moved to the booting Worker.
  let settled = 0;
  const loaded = a.call('language.load', { address: 'x' }).then((r) => { settled++; return r; });
  await tick(30);
  finish();
  await within(2000, a.leading, 'leader A');
  const reply = await within(500, loaded, 'language.load reply');
  await tick(30);
  if (reply.call !== 'language.load') fail(`language.load answered ${JSON.stringify(reply)}`);
  const runs = w.executed.filter((c) => c === 'language.load').length;
  if (runs !== 1) fail(`language.load executed ${runs} times, want 1`);
  if (w.replies.length !== w.executed.length) fail(`${w.replies.length} replies for ${w.executed.length} ops`);
  if (settled !== 1) fail(`settled ${settled} times`);
  a.close();
});

test('close during an attached boot fences it: nothing runs after close, the lock waits for the stop', async () => {
  const n = names();
  let finish;
  const storage = new Promise((resolve) => { finish = resolve; });
  let w;
  let stopped = false;
  const a = startTab({ ...n, startLeader: async (attach) => {
    w = gatedWorker(storage);
    attach(w.host, w.abort);
    await storage;
    return { host: w.host, stop: () => { stopped = true; w.host.shutDown(); } };
  } });
  const early = a.call('language.load', { address: 'early' }).then(() => 'ok', (e) => e.message);
  await tick(30);
  if (!w) fail('no boot');
  const late = a.call('perspective.add', {}).then(() => 'ok', (e) => e.message);
  const socket = new a.WorkerSocket('ws://x');
  const closed = closeOf(socket);
  await within(500, new Promise((resolve) => socket.addEventListener('open', resolve)), 'socket open on the booting Worker');
  socket.send('frame-before-close');
  await tick(10);
  a.close();
  a.leading.catch(() => {});
  if (!w.terminated) fail('close did not abort the attached boot');
  const results = await within(500, Promise.all([early, late]), 'queued ops settled at close');
  if (results.some((r) => r === 'ok')) fail(`ops answered after close: ${results}`);
  await within(500, closed, 'socket closed at close');
  const c = probe(n);
  await tick(30);
  if (c.led) fail('another tab led before the closed tab\'s boot settled');
  finish();
  await tick(50);
  if (w.executed.length) fail(`executed after close: ${w.executed}`);
  await within(2000, c.tab.leading, 'probe leading after the boot settled');
  c.tab.close();
});

test('close while only the build probe is out: the ready Worker flushes, then closes, then terminates; the lock waits', async () => {
  const n = names();
  const events = [];
  const pending = [];
  const persisted = [];
  let host;
  host = new WorkerHost((message) => queueMicrotask(() => {
    if (events.includes('terminate')) return;
    if (message.op === 'boot') { host.receive({ op: 'ready' }); return; }
    if (message.op !== 'call') return;
    events.push(message.call);
    const reply = (result) => host.receive({ op: 'reply', id: message.id, ok: true, result });
    switch (message.call) {
      case 'executor.status': return; // never answers: the probe stays out (no storage gate)
      case 'perspective.add': pending.push('p1'); return reply({ ok: true });
      case 'files.flush': persisted.push(...pending.splice(0)); return reply(null);
      case 'worker.close': return reply('closed');
      default: return reply(null);
    }
  }));
  let terminated;
  const terminatedP = new Promise((resolve) => { terminated = resolve; });
  const a = startTab({ ...n, startLeader: async (attach) => {
    attach(host, () => { events.push('abort'); host.died('aborted'); });
    host.boot();
    await host.ready;
    return { host, stop: () => plannedStop(host, () => { events.push('terminate'); terminated(); }) };
  } });
  await untilTrue(() => events.includes('executor.status'), 1000, 'build probe sent');
  // A mutation completes on the ready Worker while the probe is still out.
  await within(500, a.call('perspective.add', {}), 'mutation reply');
  const c = probe(n);
  a.close();
  a.leading.catch(() => {});
  await within(1000, terminatedP, 'Worker terminated');
  const order = events.filter((e) => ['files.flush', 'worker.close', 'terminate', 'abort'].includes(e)).join(',');
  if (order !== 'files.flush,worker.close,terminate') fail(`stop order ${order}`);
  if (persisted.join() !== 'p1') fail(`write not persisted before terminate: ${persisted}`);
  await within(2000, c.tab.leading, 'probe leading after the stop');
  c.tab.close();
});

test('a socket opened right after startTab moves to the booting Worker, unclosed, with its frames', async () => {
  const n = names();
  let finish;
  const gate = new Promise((resolve) => { finish = resolve; });
  const a = startTab({ ...n, startLeader: async (attach) => {
    let host;
    host = new WorkerHost((message) => queueMicrotask(() => {
      if (message.op === 'boot') gate.then(() => host.receive({ op: 'ready' }));
      if (message.op === 'send') host.receive({ op: 'frame', cid: message.cid, text: `own:${message.text}` });
      if (message.op === 'call') host.receive({ op: 'reply', id: message.id, ok: true, result: { call: message.call } });
    }));
    attach(host);
    host.boot();
    await host.ready;
    return { host, stop: () => host.shutDown() };
  } });
  // No tick: the socket opens on the relay, before the lock grant.
  const socket = new a.WorkerSocket('ws://ad4m');
  const frames = [];
  let closed = null;
  socket.addEventListener('message', (e) => frames.push(e.data));
  socket.addEventListener('close', (e) => { closed = e.code; });
  socket.addEventListener('open', () => socket.send('early'));
  await tick(30);
  if (a.role !== 'follower') fail(`A is ${a.role} before its boot finished`);
  finish();
  await within(2000, a.leading, 'leader A');
  await tick(30);
  if (closed !== null) fail(`the early socket closed ${closed}`);
  if (frames.join() !== 'own:early') fail(`frames ${frames.join()}`);
  a.close();
});

test('a tab that opens mid-boot gets the latest progress and then live updates', async () => {
  const n = names();
  let finish, host;
  const gate = new Promise((resolve) => { finish = resolve; });
  const a = startTab({ ...n, startLeader: async (attach) => {
    host = new WorkerHost((message) => queueMicrotask(() => {
      if (message.op === 'call') host.receive({ op: 'reply', id: message.id, ok: true, result: { call: message.call } });
    }));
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

// --- Fakes for the takeover cases ----------------------------------------------------------
// Node's navigator.locks has no `steal` and no `clientId` on the lock object, and a real
// BroadcastChannel cannot freeze one member — the frozen-leader cases inject both.

/**
 * A `LocksLike` stand-in: exclusive grants in request order, `steal` rips the current grant
 * away and jumps the queue, `query` reports `clientId`s — Chromium's real semantics.
 */
function fakeLocks() {
  const held = new Map();   // name -> { clientId }
  const waits = new Map();  // name -> [{ clientId, signal, callback, resolve, reject }]
  let seq = 0;
  const grant = (name, clientId, callback, resolve, reject) => {
    held.set(name, { clientId, reject });
    const release = () => {
      if (held.get(name)?.clientId !== clientId) return;  // a steal already took it over
      held.delete(name);
      drain(name);
    };
    try {
      Promise.resolve(callback({ name, clientId })).then(
        (value) => { release(); resolve(value); },
        (error) => { release(); reject(error); },
      );
    } catch (error) { release(); reject(error); }
  };
  const drain = (name) => {
    if (held.has(name)) return;
    const q = waits.get(name) ?? [];
    while (q.length) {
      const job = q.shift();
      if (job.signal?.aborted) { job.reject(new DOMException('The request was aborted.', 'AbortError')); continue; }
      grant(name, job.clientId, job.callback, job.resolve, job.reject);
      return;
    }
  };
  return {
    request(name, options, callback) {
      const clientId = `client-${++seq}`;
      return new Promise((resolve, reject) => {
        if (options?.signal?.aborted) return reject(new DOMException('The request was aborted.', 'AbortError'));
        // Web Locks spec: `signal` and `steal` exclude each other — a steal is unabortable.
        if (options?.steal && options?.signal) {
          return reject(new DOMException("The 'signal' and 'steal' options cannot be used together.", 'NotSupportedError'));
        }
        if (options?.steal) {
          // The holder's request rejects with AbortError (Chromium); its callback runs on.
          const stolen = held.get(name);
          held.delete(name);
          stolen?.reject(new DOMException('The lock was stolen.', 'AbortError'));
          grant(name, clientId, callback, resolve, reject);
          return;
        }
        const job = { name, clientId, signal: options?.signal, callback, resolve, reject };
        job.signal?.addEventListener('abort', () => {
          const q = waits.get(name) ?? [];
          const i = q.indexOf(job);
          if (i !== -1) { q.splice(i, 1); job.reject(new DOMException('The request was aborted.', 'AbortError')); }
        }, { once: true });
        (waits.get(name) ?? waits.set(name, []).get(name)).push(job);
        drain(name);
      });
    },
    query: async () => ({
      held: [...held.entries()].map(([name, lock]) => ({ name, clientId: lock.clientId })),
      pending: [...waits.values()].flat().map((job) => ({ name: job.name, clientId: job.clientId })),
    }),
  };
}

/**
 * A hub of fake BroadcastChannels, one per `startTab` call in creation order
 * (`channels[0]` is the first tab's). `muted` models a frozen page: every message to it
 * queues, and `unmute` drains them — as a thawed page's event loop does.
 */
function fakeChannelHub() {
  const channels = [];
  const deliver = (channel, message) => {
    if (channel.closed) return;
    if (channel.muted) { channel.queued.push(message); return; }
    queueMicrotask(() => channel.onmessage?.({ data: message }));
  };
  const makeChannel = () => {
    const channel = {
      onmessage: null,
      muted: false,
      closed: false,
      queued: [],
      postMessage: (message) => {
        for (const other of channels) if (other !== channel) deliver(other, message);
      },
      close() { channel.closed = true; channel.queued.length = 0; },
    };
    channels.push(channel);
    return channel;
  };
  const unmute = (channel) => {
    channel.muted = false;
    for (const message of channel.queued.splice(0)) queueMicrotask(() => channel.onmessage?.({ data: message }));
  };
  return { channels, makeChannel, unmute };
}

test('frozen leader: flagged unresponsive, lock stolen, leader demotes as it drains', async () => {
  const n = names();
  const locks = fakeLocks();
  const hub = fakeChannelHub();
  // Short knobs: the silence-to-steal span must fit the `within` budgets.
  const opts = { ...n, locks, makeChannel: hub.makeChannel, pingMs: 30, silentMs: 90, takeoverMs: 250, startLeader: echoLeader };
  const a = startTab(opts);
  await within(2000, a.leading, 'leader A');
  const b = startTab(opts);
  await untilTrue(() => b.leader?.id !== null, 2000, 'B knowing the leader');
  hub.channels[0].muted = true;   // freeze A: it keeps the lock, answers nothing
  await untilTrue(() => b.leader?.unresponsive === true, 3000, 'unresponsive flag');
  const before = boots;
  await within(4000, b.leading, 'B leading after the takeover');
  if (b.role !== 'leader') fail(`B is ${b.role}`);
  if (boots !== before + 1) fail('B did not boot its own Worker');
  // A learns it lost either from its stolen lock request (the fake rejects it at once; a
  // really frozen page runs that rejection on thaw) or, on thaw, from the queued 'stepdown'
  // and B's announce checked against the lock table. Either way it stops its Worker and
  // follows B.
  hub.unmute(hub.channels[0]);
  await untilTrue(() => a.role === 'follower', 3000, 'A demoted after the drain');
  await untilTrue(() => a.leader?.id !== null && a.leader.unresponsive === false, 2000, 'A following B');
  const socket = new a.WorkerSocket('ws://x');
  await within(2000, opened(socket), 'A socket on the new leader');
  socket.send('via-b');
  const reply = await within(2000, nextMessage(socket), 'echo');
  if (reply !== `echo:${boots}:via-b`) fail(`reply ${reply}, want echo:${boots}:via-b (B's Worker)`);
  a.close(); b.close();
});

test('a follower that joins under a frozen leader: its queued call lands on its own Worker', async () => {
  const n = names();
  const locks = fakeLocks();
  const hub = fakeChannelHub();
  const opts = { ...n, locks, makeChannel: hub.makeChannel, pingMs: 30, silentMs: 90, takeoverMs: 250, startLeader: echoLeader };
  const a = startTab(opts);
  await within(2000, a.leading, 'leader A');
  hub.channels[0].muted = true;   // freeze before B joins: B never hears an announce
  const b = startTab(opts);
  const queuedCall = b.call('storage.status');   // no leader known yet: queued, unsent
  await untilTrue(() => b.leader?.unresponsive === true, 3000, 'unresponsive without a known leader');
  await within(4000, b.leading, 'B leading');
  // The call was never sent to the dead leader: the takeover re-issues it on B's own Worker.
  const result = await within(2000, queuedCall, 'queued call');
  if (result.call !== 'storage.status' || result.boot !== boots) {
    fail(`queued call answered by ${JSON.stringify(result)}, want boot ${boots}`);
  }
  a.close(); b.close();
});

test('manual takeover(): a live leader steps down, stops, follows the new leader', async () => {
  const n = names();
  const locks = fakeLocks();
  const hub = fakeChannelHub();
  const opts = { ...n, locks, makeChannel: hub.makeChannel, pingMs: 30, silentMs: 90, takeoverMs: 250, startLeader: echoLeader };
  const a = startTab(opts);
  await within(2000, a.leading, 'leader A');
  const b = startTab(opts);
  await untilTrue(() => b.leader?.id !== null, 2000, 'B knowing the leader');
  b.takeover();
  await within(4000, b.leading, 'B leading');
  await untilTrue(() => a.role === 'follower', 2000, 'A demoted on stepdown');
  await untilTrue(() => a.leader?.id !== null && a.leader.unresponsive === false, 2000, 'A following B');
  const socket = new a.WorkerSocket('ws://x');
  await within(2000, opened(socket), 'A socket on B');
  socket.send('again');
  const reply = await within(2000, nextMessage(socket), 'echo');
  if (reply !== `echo:${boots}:again`) fail(`reply ${reply}, want echo:${boots}:again`);
  a.close(); b.close();
});

test("a stale 'leader' announce does not depose the lock holder", async () => {
  const n = names();
  const locks = fakeLocks();
  const hub = fakeChannelHub();
  const opts = { ...n, locks, makeChannel: hub.makeChannel, pingMs: 30, silentMs: 90, takeoverMs: 250, startLeader: echoLeader };
  const a = startTab(opts);
  await within(2000, a.leading, 'leader A');
  const b = startTab(opts);
  await untilTrue(() => b.leader?.id !== null, 2000, 'B knowing the leader');
  // A claim with no lock behind it: the leader checks the lock table, stays, re-announces.
  const ghost = hub.makeChannel();
  ghost.postMessage({ t: 'leader', from: 'ghost' });
  await tick(100);
  if (a.role !== 'leader') fail(`a stale announce made A ${a.role}`);
  // A's re-announce puts B back on the real leader.
  await untilTrue(() => b.leader?.id !== null && b.leader.id !== 'ghost', 2000, 'B back on A');
  a.close(); b.close();
});

// A tab whose lock is stolen while its Worker boots goes no further: the boot is aborted, it
// never announces, and the thief leads alone.
test('a lock stolen mid-boot aborts that boot; the stolen tab never announces', async () => {
  const n = names();
  const locks = fakeLocks();
  const hub = fakeChannelHub();
  let finishA;
  const gateA = new Promise((resolve) => { finishA = resolve; });
  let abortedA = false;
  const announces = [];
  const spy = hub.makeChannel();
  spy.onmessage = (e) => { if (e.data?.t === 'leader') announces.push(e.data.from); };
  const a = startTab({ ...n, locks, makeChannel: hub.makeChannel, autoTakeover: false, startLeader: async (attach) => {
    const host = new WorkerHost((message) => queueMicrotask(() => {
      if (message.op === 'call') host.receive({ op: 'reply', id: message.id, ok: true, result: {} });
    }));
    attach(host, () => { abortedA = true; });
    await gateA;
    return { host, stop: () => host.shutDown() };
  } });
  await tick(30);
  if (a.role !== 'follower') fail(`A is ${a.role} while booting`);
  const b = startTab({ ...n, locks, makeChannel: hub.makeChannel, autoTakeover: false, startLeader: echoLeader });
  b.takeover();
  await within(2000, b.leading, 'leader B');
  if (!abortedA) fail("A's booting Worker was not aborted when its lock went");
  finishA();
  await tick(50);
  if (a.role !== 'follower') fail(`A is ${a.role} after its boot ended`);
  if (b.role !== 'leader') fail(`B is ${b.role}`);
  if (announces.length === 0) fail('B never announced');
  if (new Set(announces).size !== 1) fail(`two tabs announced: ${JSON.stringify(announces)}`);
  a.close(); b.close();
});

// The Worker's own stop (worker.ts `served.stop`): the stepdown path's other half. It closes
// every connection, waits for them to end, flushes the database, posts `dead` and calls the
// entry's `closed` (which ends the Worker — the storage lock and OPFS handles go with it).
test("the Worker's stop: connections closed, flush, 'dead' then the close callback", async () => {
  const { serveCore } = await import(path.join(root, 'web-executor/js/worker.ts'));
  const events = [];
  const closedConns = [];
  const core = {
    on_panic: () => {},
    boot: () => {},
    flush_database: async () => { events.push('flush'); },
    connect: (token, onFrame, onClosed) => ({
      send: () => true,
      close: () => { closedConns.push(true); onClosed(); },
    }),
    register_language_host: () => {},
    register_language_loader: () => {},
    register_boot_progress: () => {},
  };
  let handler;
  let closeWorker;
  const closed = new Promise((resolve) => { closeWorker = resolve; });
  const served = serveCore(core, {
    post: (message) => events.push(message.op),
    listen: (h) => { handler = h; },
  }, undefined, closeWorker);
  handler({ op: 'boot', config: '{}' });
  await untilTrue(() => events.includes('ready'), 2000, 'boot');
  handler({ op: 'connect', cid: 7 });
  await tick(20);
  await served.stop('the leader tab was taken over');
  if (closedConns.length !== 1) fail(`connections closed: ${closedConns.length}`);
  const order = events.join(',');
  if (!/ready.*closed.*flush.*dead/.test(order)) fail(`event order ${order}`);
  await within(2000, closed, 'the entry close callback');
  // A connection after the stop closes at once with the stop's reason.
  handler({ op: 'connect', cid: 8 });
  const dead = events.lastIndexOf('dead');
  if (!events.slice(dead).includes('closed')) fail('a late connect was not refused');
});

// The stepdown's flush comes after the writers stopped: a frame whose call is still running
// when the stop begins commits before the flush; a frame or a worker op after it is refused.
test("the Worker's stop quiesces writers, then flushes", async () => {
  const { serveCore } = await import(path.join(root, 'web-executor/js/worker.ts'));
  const events = [];
  let committed = 0;
  let flushedAt = -1;
  const replies = [];
  const core = {
    on_panic: () => {},
    boot: () => {},
    flush_database: async () => { flushedAt = committed; events.push('flush'); },
    connect: (token, onFrame, onClosed) => {
      let running = Promise.resolve();
      return {
        // Each frame is a write that commits 50 ms later; on_closed waits for it, as the core's
        // loop answers its in-flight calls before it ends.
        send: () => { running = running.then(() => tick(50)).then(() => { committed++; }); return true; },
        close: () => { void running.then(() => onClosed()); },
      };
    },
    register_language_host: () => {},
    register_language_loader: () => {},
    register_boot_progress: () => {},
  };
  let handler;
  const served = serveCore(core, {
    post: (message) => { events.push(message.op); if (message.op === 'reply') replies.push(message); },
    listen: (h) => { handler = h; },
  }, undefined, () => {});
  handler({ op: 'boot', config: '{}' });
  await untilTrue(() => events.includes('ready'), 2000, 'boot');
  handler({ op: 'connect', cid: 1 });
  handler({ op: 'send', cid: 1, text: '{"id":"w1"}' });
  const stopping = served.stop('the leader tab was taken over');
  // After the stop began: no new frame, no new op; a flush joins the stop's own.
  handler({ op: 'send', cid: 1, text: '{"id":"w2"}' });
  handler({ op: 'call', id: 9, call: 'files.flush', args: {} });
  handler({ op: 'call', id: 10, call: 'storage.status', args: {} });
  await within(3000, stopping, 'the stop');
  if (flushedAt !== 1) fail(`flush saw ${flushedAt} commits, want 1 (the in-flight write, not the late one)`);
  if (committed !== 1) fail(`${committed} commits: a frame after the stop ran`);
  if (events.filter((e) => e === 'flush').length !== 1) fail(`${events.filter((e) => e === 'flush').length} flushes, want the one shared`);
  const joined = replies.find((r) => r.id === 9);
  if (!joined?.ok) fail(`files.flush during the stop: ${JSON.stringify(joined)}`);
  const refused = replies.find((r) => r.id === 10);
  if (!refused || refused.ok) fail(`a worker op after the stop: ${JSON.stringify(refused)}`);
});

// A takeover's stepdown (the Worker's own stop) and the demoted page's planned stop run at
// once: the page's `files.flush` and `worker.close` join the one stop, so the page terminates
// the Worker only after the drain and the final flush, never in the middle.
test('a stepdown stop and the page\'s planned stop share one stop; terminate waits for the flush', async () => {
  const { serveCore } = await import(path.join(root, 'web-executor/js/worker.ts'));
  const { plannedStop } = await import(path.join(root, 'web-executor/js/stop.ts'));
  const log = [];
  const core = {
    on_panic: () => {},
    boot: () => {},
    flush_database: async () => { log.push('flush:start'); await tick(100); log.push('flush:end'); },
    connect: (token, onFrame, onClosed) => ({
      send: () => true,
      // The connection's in-flight call answers 100 ms after the close: the drain takes time.
      close: () => { setTimeout(() => { log.push('drained'); onClosed(); }, 100); },
    }),
    register_language_host: () => {},
    register_language_loader: () => {},
    register_boot_progress: () => {},
  };
  let handler;
  let host;
  host = new WorkerHost((message) => queueMicrotask(() => handler(message)));
  const served = serveCore(core, {
    post: (message) => queueMicrotask(() => host.receive(message)),
    listen: (h) => { handler = h; },
  }, undefined, () => {});
  host.boot();
  await within(2000, host.ready, 'boot');
  const cid = host._register({ deliver: () => {}, ended: () => {} });
  host._connect(cid, '');
  await tick(10);
  const stepdown = served.stop('the leader tab was taken over');
  await tick(0);
  const page = plannedStop(host, () => { log.push('terminate'); });
  await within(3000, Promise.all([stepdown, page.catch((e) => log.push(`page:${e.message}`))]), 'both stops');
  const order = log.join(',');
  if (order.indexOf('terminate') < order.indexOf('flush:end')) fail(`terminated before the flush ended: ${order}`);
  if (log.filter((e) => e === 'flush:start').length !== 1) fail(`more than one final flush: ${order}`);
  if (log.some((e) => e.startsWith('page:'))) fail(`the page's stop failed: ${order}`);
});

// A writer still running past QUIESCE_MS: the flush goes ahead, but that writer never reports
// success (it may commit after the snapshot): its op replies an error, its frames are dropped
// and its connection closes.
test('a quiesce timeout fences the writers still running: no success reported after the flush', async () => {
  const { serveCore, QUIESCE_MS } = await import(path.join(root, 'web-executor/js/worker.ts'));
  const posted = [];
  let release;
  const stuck = new Promise((resolve) => { release = resolve; });
  let onFrameOf;
  const core = {
    on_panic: () => {},
    boot: () => {},
    flush_database: async () => { posted.push({ op: 'flush' }); },
    connect: (token, onFrame, onClosed) => { onFrameOf = onFrame; return { send: () => true, close: () => {} }; },
    // A worker op that waits on a language callback past the stop.
    attach_link_language: () => stuck,
    register_language_host: () => {},
    register_language_loader: () => {},
    register_boot_progress: () => {},
  };
  let handler;
  const served = serveCore(core, {
    post: (message) => posted.push(message),
    listen: (h) => { handler = h; },
  }, undefined, () => {});
  handler({ op: 'boot', config: '{}' });
  await untilTrue(() => posted.some((m) => m.op === 'ready'), 2000, 'boot');
  // A worker op stuck on a language callback, and a connection whose call never answers.
  handler({ op: 'connect', cid: 3 });
  handler({ op: 'call', id: 21, call: 'linkLanguage.attach', args: { perspectiveUuid: 'p', languageAddress: 'l' } });
  await tick(10);
  const stopping = served.stop('stop');
  await within(QUIESCE_MS + 2000, stopping, 'the stop');
  const flushAt = posted.findIndex((m) => m.op === 'flush');
  if (flushAt < 0) fail('no flush after the timeout');
  if (!posted.some((m) => m.op === 'closed' && m.cid === 3)) fail('the stuck connection was not closed');
  onFrameOf('{"id":"late","result":"ok"}');
  release();
  await tick(20);
  if (posted.slice(flushAt).some((m) => m.op === 'frame')) fail('a frame after the fence went out');
  const late = posted.find((m) => m.op === 'reply' && m.id === 21);
  if (late?.ok) fail(`the fenced op reported success: ${JSON.stringify(late)}`);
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

test("the Worker's progress posts reach tab.onProgress from the first one", async () => {
  const n = names();
  // As the real Worker posts them: 'wasm' before {op:'ready'}, 'ready' right after — while
  // `startLeader` has not resolved yet. Without the attach hook they would be dropped.
  const startLeader = async (attach) => {
    let host;
    host = new WorkerHost((message) => queueMicrotask(() => {
      if (message.op === 'boot') {
        host.receive({ op: 'progress', progress: { phase: 'wasm' } });
        host.receive({ op: 'ready' });
        host.receive({ op: 'progress', progress: { phase: 'ready' } });
      }
    }));
    attach(host);
    host.boot();
    await host.ready;
    return { host, stop: () => host.shutDown() };
  };
  const a = startTab({ ...n, startLeader });
  const seen = [];
  a.onProgress = (u) => seen.push(u.phase);
  await within(2000, a.leading, 'leader A');
  await tick(50);
  if (JSON.stringify(seen) !== JSON.stringify(['wasm', 'ready'])) fail(`progress ${JSON.stringify(seen)}`);
  if (a.progress?.phase !== 'ready') fail(`tab.progress ${JSON.stringify(a.progress)}`);
  a.close();
});

// Last: it swaps globals and leaves a pending persist() behind.
test('close with persist() pending forever: one flush, then the ordinary successor gets the lock', async () => {
  const log = [];
  const savedWorker = globalThis.Worker;
  const savedStorage = Object.getOwnPropertyDescriptor(globalThis.navigator, 'storage');
  Object.defineProperty(globalThis.navigator, 'storage', {
    configurable: true,
    value: { persisted: () => new Promise(() => {}), persist: () => new Promise(() => {}) },
  });
  globalThis.Worker = class {
    #listeners = [];
    addEventListener(type, fn) { if (type === 'message') this.#listeners.push(fn); }
    #send(data) { queueMicrotask(() => { for (const fn of this.#listeners) fn({ data }); }); }
    postMessage(m) {
      if (m.op === 'boot') return this.#send({ op: 'ready' });
      if (m.op !== 'call') return;
      log.push(m.call);
      if (m.call === 'storage.status') return; // never answers either: the abort must not wait on it
      this.#send({ op: 'reply', id: m.id, ok: true, result: m.call === 'worker.close' ? { closed: true } : null });
    }
    terminate() { log.push('terminate'); }
  };
  try {
    const { startTabExecutor } = await import(path.join(root, 'web-executor/js/browser.ts'));
    const { executorNames } = await import(path.join(root, 'web-executor/js/identity.ts'));
    const name = 'persist-pending-test';
    const a = startTabExecutor({ name });
    await tick(150); // the Worker is ready; the persist() await is now the only thing pending
    const names = executorNames(name);
    const successor = startTab({ lockName: names.lock, channelName: names.channel, startLeader: echoLeader });
    a.close();
    a.leading.catch(() => {});
    await within(2000, successor.leading, 'successor leading while persist() is still pending');
    const flushes = log.filter((e) => e === 'files.flush').length;
    if (flushes !== 1) fail(`flush count ${flushes}: ${log}`);
    if (log.filter((e) => e === 'terminate').length !== 1) fail(`terminate: ${log}`);
    successor.close();
  } finally {
    globalThis.Worker = savedWorker;
    if (savedStorage) Object.defineProperty(globalThis.navigator, 'storage', savedStorage);
    else delete globalThis.navigator.storage;
  }
});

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
