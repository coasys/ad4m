// The WebSocket surface `ApiClient` uses on a `WorkerSocket` (core/src/apiClient.ts `_ensureWs`:
// the constructor, `onopen`, `onmessage`, `onclose`, `onerror`, `readyState`, `send`, `close`),
// checked against a `WorkerHost` whose Worker is a recorder: no Wasm, no build needed.
// The last cases drive `serveCore` (the Worker's side, web-executor/js/worker.ts) against a
// recording core. One line per case; exit 0 when all pass.
//
//   node tests/web-executor/worker-socket.test.mjs

import { fileURLToPath } from 'node:url';
import path from 'node:path';

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(here, '../..');
const { WorkerHost } = await import(path.join(root, 'web-executor/js/WorkerSocket.ts'));
const { serveCore } = await import(path.join(root, 'web-executor/js/worker.ts'));
const fail = (msg) => { throw new Error(msg); };
const tick = () => new Promise((resolve) => setTimeout(resolve, 0));
const json = (value) => JSON.stringify(value);

/** A `serveCore` against a recording core: `deliver` posts it a message, `posted` is what it answered. */
function serveHarness(drainMs) {
  const posted = [];
  const connections = [];
  const flushes = [];
  const core = {
    boot() {},
    on_panic() {},
    register_language_host() {},
    register_language_loader() {},
    register_boot_progress() {},
    flush_database() { flushes.push('flush'); return Promise.resolve(); },
    connect(token, onFrame, onClosed) {
      const connection = {
        closed: false,
        freed: 0,
        onClosed,
        send() { return true },
        close() { this.closed = true },
        free() { this.freed++ },
      };
      connections.push(connection);
      return connection;
    },
  };
  let handler;
  serveCore(core, { post: (m) => posted.push(m), listen: (h) => { handler = h } }, undefined, undefined, undefined, drainMs);
  return { posted, connections, flushes, core, deliver: (m) => handler(m) };
}

/** A host whose Worker records what it is sent; `events` logs what the socket emits. */
function harness(url = 'ws://web-executor.invalid/api/v1/ws') {
  const posted = [];
  const host = new WorkerHost((message) => posted.push(message));
  const socket = new host.WorkerSocket(url);
  const events = [];
  socket.onopen = () => events.push(['open', socket.readyState]);
  socket.onmessage = (e) => events.push(['message', e.data]);
  socket.onerror = () => events.push(['error', socket.readyState]);
  socket.onclose = (e) => events.push(['close', e.code, e.wasClean, socket.readyState]);
  return { host, socket, posted, events };
}

const cases = [
  ['readyState goes 0, 1, 2, 3 as a WebSocket', async () => {
    const { socket, posted, events } = harness();
    if (socket.readyState !== 0) fail(`new: ${socket.readyState}`);
    if (posted.length) fail(`posted before the open task: ${json(posted)}`);
    await tick();
    if (socket.readyState !== 1 || json(events) !== json([['open', 1]])) fail(`open: ${json(events)}`);
    if (posted[0]?.op !== 'connect') fail(json(posted));
    socket.close();
    if (socket.readyState !== 2) fail(`closing: ${socket.readyState}`);
    if (posted.at(-1)?.op !== 'close') fail(`no close posted: ${json(posted)}`);
    await tick();
    if (json(events.at(-1)) !== json(['close', 1000, true, 3])) fail(`close: ${json(events)}`);
    return '0 → 1 → 2 → 3';
  }],
  ['send before open throws; send after close is dropped', async () => {
    const { socket, posted } = harness();
    let threw = false;
    try { socket.send('{}'); } catch (e) { threw = /CONNECTING/.test(e.message); }
    if (!threw) fail('send while CONNECTING did not throw');
    await tick();
    socket.send('{"id":"1"}');
    if (json(posted.at(-1)) !== json({ op: 'send', cid: posted[0].cid, text: '{"id":"1"}' })) fail(json(posted));
    socket.close();
    const count = posted.length;
    socket.send('{"id":"2"}');
    await tick();
    socket.send('{"id":"3"}');
    if (posted.length !== count) fail(`sent after close: ${json(posted.slice(count))}`);
    return 'InvalidStateError, then nothing posted';
  }],
  ['close while CONNECTING never connects', async () => {
    const { socket, posted, events } = harness();
    socket.close();
    await tick();
    await tick();
    if (posted.length) fail(`posted: ${json(posted)}`);
    if (json(events) !== json([['close', 1000, true, 3]])) fail(json(events));
    return 'no connect, one clean close';
  }],
  ['frames arrive as message events, only while open', async () => {
    const { host, socket, posted, events } = harness();
    await tick();
    const cid = posted[0].cid;
    host.receive({ op: 'frame', cid, text: '{"type":"pong"}' });
    socket.close();
    host.receive({ op: 'frame', cid, text: '{"late":true}' });
    await tick();
    const messages = events.filter(([type]) => type === 'message');
    if (json(messages) !== json([['message', '{"type":"pong"}']])) fail(json(events));
    return '1 message, none after close';
  }],
  ['the token is the URL\'s ?token=', async () => {
    const withToken = harness('ws://web-executor.invalid/api/v1/ws?token=a%20b.c');
    const without = harness();
    await tick();
    const tokens = [withToken, without].map((h) => h.posted[0]?.token);
    if (json(tokens) !== json(['a b.c', ''])) fail(json(tokens));
    return json(tokens);
  }],
  ['a malformed token URL is refused 1008 and never connects (no operator)', async () => {
    const urls = ['not a url', '/relative?token=x', 'ws://x/ws?token=%E0%A4%A', 'ws://x/ws?token=%zz', 'ws://x/ws?token=a&token=b', 'ws://x/ws#?token=restricted', 'ws://x/ws?token=a#frag', 'file:///tmp/x', 'file:///tmp/x?token=a', 'ftp://x/ws?token=a'];
    for (const url of urls) {
      const { socket, posted, events } = harness(url);
      await tick();
      await tick();
      if (posted.length) fail(`${url} posted ${json(posted)}`);
      if (json(events.at(-1)) !== json(['close', 1008, true, 3])) fail(`${url}: ${json(events)}`);
      if (socket.readyState !== 3) fail(`${url} state ${socket.readyState}`);
    }
    return `${urls.length} urls refused`;
  }],
  ['a refused token: open, then a clean close and no error', async () => {
    const { host, posted, events } = harness('ws://x/api/v1/ws?token=bad');
    await tick();
    host.receive({ op: 'closed', cid: posted[0].cid, code: 1008, reason: 'InvalidToken' });
    if (json(events) !== json([['open', 1], ['close', 1008, true, 3]])) fail(json(events));
    return 'open, close 1008';
  }],
  ['a dead Worker: error, then an unclean close 1011', async () => {
    const { host, events } = harness();
    await tick();
    host.died('web executor panicked: boom');
    if (json(events) !== json([['open', 1], ['error', 3], ['close', 1011, false, 3]])) fail(json(events));
    return 'error before close';
  }],
  ['a local close frees the core connection once', async () => {
    const { connections, deliver } = serveHarness();
    deliver({ op: 'boot', config: '{}' });
    deliver({ op: 'connect', cid: 7, token: '' });
    if (connections.length !== 1) fail('connect opened nothing');
    deliver({ op: 'close', cid: 7 });
    const conn = connections[0];
    if (!conn.closed || conn.freed !== 1) fail(`closed ${conn.closed}, freed ${conn.freed}`);
    // The core's own end can still arrive after the local close: no second free.
    conn.onClosed(false);
    if (conn.freed !== 1) fail(`freed ${conn.freed}`);
    return 'closed, freed 1, stayed 1';
  }],
  ['a core-initiated end frees the connection once', async () => {
    const { posted, connections, deliver } = serveHarness();
    deliver({ op: 'boot', config: '{}' });
    deliver({ op: 'connect', cid: 3, token: '' });
    const conn = connections[0];
    conn.onClosed(false);
    if (conn.freed !== 1) fail(`freed ${conn.freed}`);
    if (json(posted.at(-1)) !== json({ op: 'closed', cid: 3, code: 1000, reason: 'the core ended the connection' })) fail(json(posted));
    // A late local close of the same connection frees nothing again.
    deliver({ op: 'close', cid: 3 });
    if (conn.freed !== 1) fail(`freed ${conn.freed}`);
    return 'freed 1, closed 1000';
  }],
  ['a session end frees the connection and closes 1008', async () => {
    const { posted, connections, deliver } = serveHarness();
    deliver({ op: 'boot', config: '{}' });
    deliver({ op: 'connect', cid: 4, token: '' });
    const conn = connections[0];
    conn.onClosed(true);
    if (conn.freed !== 1) fail(`freed ${conn.freed}`);
    if (posted.at(-1)?.code !== 1008) fail(json(posted.at(-1)));
    return 'freed 1, closed 1008';
  }],
  ['worker.close drains running work before it flushes and acks', async () => {
    const { posted, connections, flushes, core, deliver } = serveHarness();
    // A flush the test releases by hand: the in-flight call it serves stands in
    // for an RPC that commits a write while the snapshot put is pending.
    const release = [];
    let gate = true;
    core.flush_database = () => {
      flushes.push('flush');
      return gate ? (gate = false, new Promise((r) => release.push(r))) : Promise.resolve();
    };
    deliver({ op: 'boot', config: '{}' });
    deliver({ op: 'connect', cid: 9, token: '' });
    const conn = connections[0];
    // The in-flight call, then the stop, then one more call that must be refused
    // (a plain op: files.flush and worker.close join the stop instead).
    deliver({ op: 'call', id: 1, call: 'files.flush' });
    deliver({ op: 'call', id: 2, call: 'worker.close' });
    deliver({ op: 'call', id: 3, call: 'storage.status' });
    await tick();
    const refused = posted.find((m) => m.op === 'reply' && m.id === 3);
    if (!refused || refused.ok !== false || !/stopping/.test(refused.error)) fail(`call during stop: ${json(refused)}`);
    // The stop closed the socket's input but must not have flushed nor answered
    // while the call and the connection end are outstanding.
    if (!conn.closed) fail('stop did not close the connection');
    if (flushes.length !== 1) fail(`flushes before the drains: ${flushes.length}`);
    conn.onClosed(false);
    await tick();
    if (posted.some((m) => m.op === 'reply' && m.id === 2)) fail('answered before the in-flight call settled');
    release.forEach((r) => r());
    await tick();
    await tick();
    const replies = posted.filter((m) => m.op === 'reply').map((m) => m.id);
    if (json(replies) !== json([3, 1, 2])) fail(`replies ${json(replies)}`);
    if (flushes.length !== 2) fail(`flushes ${flushes.length}`);
    return 'refused new work, drained call + connection, then flushed and acked';
  }],
  ['worker.close still flushes and acks when a call never settles', async () => {
    const { posted, flushes, core, deliver } = serveHarness(20);
    let first = true;
    core.flush_database = () => {
      flushes.push('flush');
      return first ? (first = false, new Promise(() => {})) : Promise.resolve();
    };
    deliver({ op: 'boot', config: '{}' });
    deliver({ op: 'connect', cid: 9, token: '' });
    deliver({ op: 'call', id: 1, call: 'files.flush' });
    deliver({ op: 'call', id: 2, call: 'worker.close' });
    const acked = () => posted.find((m) => m.op === 'reply' && m.id === 2);
    for (let i = 0; i < 200 && !acked(); i++) await new Promise((r) => setTimeout(r, 10));
    if (!acked()?.ok) fail('a stuck call kept the stop from finishing');
    if (flushes.length !== 2) fail(`flushes ${flushes.length}`);
    return 'gave up on the stuck call, flushed and acked';
  }],
];

let passed = 0;
for (const [name, run] of cases) {
  try {
    console.log(`${name}: ${await run()} ok`);
    passed++;
  } catch (e) {
    console.log(`${name}: FAIL ${e.message}`);
  }
}
console.log(`${passed} passed${passed === cases.length ? '' : `, ${cases.length - passed} failed`}`);
process.exit(passed === cases.length ? 0 : 1);
