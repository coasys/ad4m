// One name per web executor (cross-PR pass, P2-2): the Web Lock, the IndexedDB file store and
// the OPFS database are all derived from it. Two names on one origin get separate storage; the
// same name shares it. The browser half (a real OPFS pool per name) is in the Playwright e2e.
//
//   node tests/web-executor/identity.test.mjs

import { fileURLToPath } from 'node:url';
import path from 'node:path';

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(here, '../..');
const fail = (msg) => { throw new Error(msg); };
const { executorNames, resolveExecutorName, DEFAULT_EXECUTOR_NAME } =
  await import(path.join(root, 'web-executor/js/identity.ts'));

const storage = (n) => [n.lock, n.channel, n.storageLock, n.files, n.database];

const cases = [
  ['two names: no shared lock, IndexedDB or OPFS database', () => {
    const a = storage(executorNames('app-a'));
    const b = storage(executorNames('app-b'));
    const shared = a.filter((x) => b.includes(x));
    if (shared.length) fail(`shared: ${shared}`);
    return a.join(' | ');
  }],
  ['the same name: the same lock, IndexedDB and OPFS database', () => {
    const a = storage(executorNames('app-a'));
    const b = storage(executorNames('app-a'));
    if (a.join() !== b.join()) fail(`${a} vs ${b}`);
    return 'equal';
  }],
  ['the default name names everything', () => {
    const d = executorNames();
    if (d.name !== DEFAULT_EXECUTOR_NAME || d.files !== DEFAULT_EXECUTOR_NAME) fail(JSON.stringify(d));
    // The default executor keeps the original OPFS directory so existing users do not lose data.
    if (d.database !== 'ad4m-executor-db') fail(`default database should be ad4m-executor-db, got ${d.database}`);
    return d.database;
  }],
  ['a custom name derives its own OPFS directory', () => {
    const d = executorNames('my-app');
    if (d.database !== 'ad4m-executor-db-my-app') fail(d.database);
    return d.database;
  }],
  ['files is the older spelling of name; null is memory', () => {
    const r = resolveExecutorName({ files: 'legacy' });
    if (r.name !== 'legacy' || !r.persist) fail(JSON.stringify(r));
    const m = resolveExecutorName({ name: 'x', files: null });
    if (m.name !== 'x' || m.persist) fail(JSON.stringify(m));
    if (resolveExecutorName({}).name !== DEFAULT_EXECUTOR_NAME) fail('default');
    return 'ok';
  }],
  ['a name and a different files string are refused', () => {
    try { resolveExecutorName({ name: 'a', files: 'b' }); } catch (e) {
      if (!/differ/.test(e.message)) fail(e.message);
      return 'refused';
    }
    fail('accepted two identities');
  }],
  ['a name OPFS cannot hold is refused', () => {
    for (const bad of ['', 'a/b', 'a\\b']) {
      let threw = false;
      try { executorNames(bad); } catch { threw = true; }
      if (!threw) fail(`accepted ${JSON.stringify(bad)}`);
    }
    return 'refused';
  }],
];

let failed = 0;
for (const [name, run] of cases) {
  try { console.log(`${name}: ${run()} ok`); } catch (e) { failed++; console.log(`${name}: FAILED ${e.message}`); }
}
console.log(failed ? `${failed} failed` : `${cases.length} passed`);
process.exit(failed ? 1 : 0);
