// The web executor's smoke test (S9, milestone M2): six RPC calls into the Wasm core under
// Node, each checked, one line each ending in `ok`. Exit 0 when all six pass.
//
//   bash scripts/web-executor/build.sh         # once: web-executor/pkg/node
//   node tests/web-executor/smoke.mjs [path/to/web_executor.js]
//
// SMOKE_IDLE_MS=10000 then lets the core idle that long and counts its timer wake-ups (the
// setTimeout callbacks that fire, by delay; the core's background loops sleep on
// setTimeout). SMOKE_PERSPECTIVES=n idles with n perspectives (default 1: the smoke one).
// SMOKE_LOG sets the core's console log level (default error).

import { createRequire } from 'node:module';
import { fileURLToPath } from 'node:url';
import path from 'node:path';
import { performance } from 'node:perf_hooks';

const here = path.dirname(fileURLToPath(import.meta.url));
const glue = path.resolve(process.argv[2] || path.join(here, '../../web-executor/pkg/node/web_executor.js'));

// Count timer wake-ups while `timers.on`: setTimeout callbacks that fire, by their delay.
const timers = { count: 0, byDelay: new Map(), on: false };
const realSetTimeout = globalThis.setTimeout;
globalThis.setTimeout = function (fn, delay, ...args) {
  const key = Math.round(+delay || 0);
  return realSetTimeout((...a) => {
    if (timers.on) {
      timers.count++;
      timers.byDelay.set(key, (timers.byDelay.get(key) || 0) + 1);
    }
    return fn(...a);
  }, delay, ...args);
};

const core = createRequire(import.meta.url)(glue);
const SRC = 'test://smoke/source', PRED = 'test://smoke/predicate', TGT = 'test://smoke/target';
const fail = (msg) => { throw new Error(msg); };
const events = [];
let nextId = 0;

// The calls go over one connection of the core (`connect`, no token: the operator), as a
// page's WorkerSocket sends them. Opened after `boot`.
let callConn;
const pending = new Map();
function openCalls() {
  callConn = core.connect('', (text) => {
    const frame = JSON.parse(text);
    pending.get(frame.id)?.(frame);
    pending.delete(frame.id);
  }, () => {});
}

async function call(type, params) {
  const id = `smoke-${++nextId}`;
  const replied = new Promise((resolve) => pending.set(id, resolve));
  if (!callConn.send(JSON.stringify({ id, type, params }))) fail('the call connection is closed');
  const reply = await replied;
  if (reply.id !== id) fail(`reply id ${reply.id} for request ${id}`);
  if (reply.error) fail(`${reply.error.code} ${reply.error.message}`);
  return reply.result;
}

let uuid;
const steps = [
  ['agent.generate', () => ({ passphrase: 'smoke-passphrase' }), (r) => {
    if (!r.did?.startsWith('did:key:')) fail(`did ${r.did}`);
    if (!r.isUnlocked || !r.isInitialized) fail(`not unlocked/initialized: ${JSON.stringify(r)}`);
    if (r.error) fail(`agent.error: ${r.error}`);
    return r.did;
  }],
  ['agent.status', () => ({}), (r) => {
    if (!r.isUnlocked) fail('locked');
    if (!r.isInitialized) fail('not initialized');
    if (!r.did?.startsWith('did:key:')) fail(`did ${r.did}`);
    return `unlocked ${r.did.slice(0, 20)}…`;
  }],
  ['perspective.create', () => ({ name: 'smoke' }), (r) => {
    if (!r.uuid) fail(`no uuid: ${JSON.stringify(r)}`);
    uuid = r.uuid;
    return r.uuid;
  }],
  ['perspective.addLink', () => ({ uuid, link: { source: SRC, predicate: PRED, target: TGT } }), (r) => {
    const d = r.data;
    if (d?.source !== SRC || d?.predicate !== PRED || d?.target !== TGT) fail(JSON.stringify(r));
    if (!r.author?.startsWith('did:key:')) fail(`author ${r.author}`);
    return `signed by ${r.author.slice(0, 20)}…`;
  }],
  ['perspective.queryLinks', () => ({ uuid, query: { source: SRC } }), (r) => {
    if (!Array.isArray(r) || r.length !== 1) fail(`${r?.length} links: ${JSON.stringify(r)}`);
    if (r[0].data.target !== TGT) fail(JSON.stringify(r[0]));
    return '1 link';
  }],
  ['perspective.querySparql', () => ({ uuid, query: `SELECT ?p ?o WHERE { <${SRC}> ?p ?o }` }), (r) => {
    const rows = typeof r === 'string' ? JSON.parse(r) : r;
    if (!Array.isArray(rows) || rows.length !== 1) fail(`${rows?.length} rows: ${JSON.stringify(rows)}`);
    const row = JSON.stringify(rows[0]);
    if (!row.includes(PRED) || !row.includes(TGT)) fail(row);
    return '1 row';
  }],
];

const ms = (t) => `${t.toFixed(1)} ms`;
let passed = 0;
const t0 = performance.now();
core.boot('{}', process.env.SMOKE_LOG || 'error');
console.log(`boot ${ms(performance.now() - t0)}`);
openCalls();
// The events: one connection of the core's own loop (`connect`), watching the three kinds the
// calls cause. The calls themselves go over the call connection, one frame each.
const watch = { 'agent-status-changed': null, 'perspective-added': null, 'link-added': null };
const eventsSeen = Promise.withResolvers();
let watchConn; // Keep the wasm Connection alive until its final watched event.
await new Promise((resolve) => {
  watchConn = core.connect('', (frame) => {
    const msg = JSON.parse(frame);
    if (msg.id === 'watch') resolve();
    else if (msg.type) {
      events.push(msg);
      if (msg.type === 'link-added' && msg.link?.data?.target === TGT) eventsSeen.resolve();
    }
  }, () => {});
  watchConn.send(JSON.stringify({ id: 'watch', type: 'events.watch', params: watch }));
});
for (const [type, params, check] of steps) {
  const start = performance.now();
  try {
    const result = await call(type, params());
    const took = performance.now() - start;
    console.log(`${type} (${ms(took)}): ${check(result)} ok`);
    passed++;
  } catch (e) {
    console.log(`${type} (${ms(performance.now() - start)}): FAIL ${e.message}`);
  }
}

// Two real wasm RPC loops. Reusing an id would conflict if close leaked it;
// observing the survivor's next delta catches accidentally sweeping both loops.
const within = (p, what) => Promise.race([p, new Promise((_, reject) =>
  realSetTimeout(() => reject(new Error('missing ' + what)), 5000))]);
// An update for unordered rows carries either a full `result` or a delta `added`,
// depending on insertion order; accept both, still only for the survivor's id.
function survivorSaw(frame) {
  if (frame.type !== 'query-subscription-update' || frame.subscriptionId !== 'survivor') return false;
  return JSON.stringify(frame.result ?? frame.added ?? []).includes('test://smoke/live-target');
}
for (const [shape, frame] of [
  ['result', { type: 'query-subscription-update', subscriptionId: 'survivor', result: [{ o: 'test://smoke/live-target' }] }],
  ['added', { type: 'query-subscription-update', subscriptionId: 'survivor', added: [{ o: 'test://smoke/live-target' }] }],
]) if (!survivorSaw(frame)) throw new Error('survivor check misses a ' + shape + ' update');
if (survivorSaw({ type: 'query-subscription-update', subscriptionId: 'closed', result: [{ o: 'test://smoke/live-target' }] }))
  throw new Error('survivor check accepts another subscription');
if (survivorSaw({ type: 'query-subscription-update', subscriptionId: 'survivor', result: [{ o: 'test://smoke/other' }] }))
  throw new Error('survivor check accepts another target');
function queryConnection() {
  const closed = Promise.withResolvers(), changed = Promise.withResolvers();
  const replies = new Map();
  const conn = core.connect('', (text) => {
    const frame = JSON.parse(text);
    replies.get(frame.id)?.resolve(frame);
    if (survivorSaw(frame)) changed.resolve();
  }, closed.resolve);
  return {
    async subscribe(subscriptionId) {
      const id = 'subscribe-' + subscriptionId, reply = Promise.withResolvers();
      replies.set(id, reply);
      conn.send(JSON.stringify({ id, type: 'perspective.subscribe', params: {
        uuid, subscriptionId, sparql: `SELECT ?o WHERE { <${SRC}> <${PRED}> ?o }`,
      } }));
      const frame = await within(reply.promise, id);
      if (frame.result?.subscriptionId !== subscriptionId) fail(JSON.stringify(frame));
    },
    close: () => { conn.close(); return within(closed.promise, 'core on_closed'); },
    changed: changed.promise,
  };
}
if (passed === steps.length) {
  const a = queryConnection(), b = queryConnection();
  await a.subscribe('reusable');
  await b.subscribe('survivor');
  await a.close();
  await b.subscribe('reusable');
  await call('perspective.addLink', { uuid, link: { source: SRC, predicate: PRED, target: 'test://smoke/live-target' } });
  await within(b.changed, 'surviving live query update');
  await b.close();
  console.log('live-query connection cleanup ok');
}

const idle = +(process.env.SMOKE_IDLE_MS || 0);
if (idle > 0) {
  const perspectives = +(process.env.SMOKE_PERSPECTIVES || 1);
  for (let i = 1; i < perspectives; i++) await call('perspective.create', { name: `idle-${i}` });
  // Let the new perspectives' loops start before counting.
  await new Promise((r) => realSetTimeout(r, 500));
  timers.on = true;
  await new Promise((r) => realSetTimeout(r, idle));
  timers.on = false;
  const delays = [...timers.byDelay].sort((a, b) => a[0] - b[0]).map(([d, n]) => `${n}×${d}ms`).join(', ');
  console.log(`idle ${idle} ms with ${perspectives} perspective(s): ${timers.count} timer wake-ups (${delays || 'none'})`);
}
await Promise.race([eventsSeen.promise, new Promise((_, reject) =>
  realSetTimeout(() => reject(new Error('missing smoke event: ' + events.map((e) => e.type))), 5000))]);
watchConn.close();
callConn.close();
console.log(`events: ${events.length} (${[...new Set(events.map((e) => e.type))].join(', ')})`);
console.log(`${passed}/6 ok`);
process.exit(passed === 6 ? 0 : 1);
