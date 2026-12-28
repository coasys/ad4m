import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { test } from 'node:test';

import { bootTime, ensureNativeModule, sameBoot, ownsGroup, processStart, sameProcess, stopGroup } from './processes.mjs';

/** A folder with a module `name` whose code is `code`. */
function withModule(name, code, run) {
  const dir = mkdtempSync(path.join(os.tmpdir(), 'local-universe-native-'));
  try {
    mkdirSync(path.join(dir, 'node_modules', name), { recursive: true });
    writeFileSync(path.join(dir, 'node_modules', name, 'index.js'), code);
    run(dir);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('a module that loads passes', () => {
  withModule('good', 'module.exports = 1;', (dir) => ensureNativeModule(dir, 'good', 'service'));
});

test('a module built for another Node says the fix', () => {
  withModule('native', "throw new Error('was compiled against a different Node.js version using NODE_MODULE_VERSION 1');", (dir) => {
    assert.throws(() => ensureNativeModule(dir, 'native', 'service'), (error) => {
      assert.match(error.message, /service: native was built for another Node than v\d+/);
      assert.ok(error.message.includes(`pnpm rebuild native\` in ${dir}`));
      return true;
    });
  });
});

test('a module that fails for another reason names the reason', () => {
  withModule('broken', "throw new Error('no such thing');", (dir) => {
    assert.throws(() => ensureNativeModule(dir, 'broken', 'service'), /broken does not load in .*Error: no such thing/);
  });
});

test('a module whose binary loads only when it is used says the fix too', () => {
  const lazy = "module.exports = function Database() { throw new Error('was compiled against a different Node.js version using NODE_MODULE_VERSION 1'); };";
  withModule('lazy', lazy, (dir) => {
    assert.throws(() => ensureNativeModule(dir, 'lazy', 'service'), /service: lazy was built for another Node than v\d+/);
  });
});

test('stopGroup ignores a group that is gone and rethrows any other signal error', async () => {
  const child = spawn('sleep', ['30'], { detached: true, stdio: 'ignore' });
  const failing = (code) => () => {
    throw Object.assign(new Error(code), { code });
  };
  try {
    await assert.rejects(() => stopGroup(child.pid, 100, failing('EPERM')), /EPERM/);
    await stopGroup(child.pid, 100, failing('ESRCH'));
  } finally {
    process.kill(-child.pid, 'SIGKILL');
  }
});

test('sameProcess: only the process with the recorded start time is ours', () => {
  const start = 'Mon Dec 28 10:00:00 2026';
  assert.equal(sameProcess(start, start), true);
  assert.equal(sameProcess(start, 'Tue Dec 29 09:00:00 2026'), false, 'a reused pid');
  assert.equal(sameProcess(start, null), false, 'a process that is gone');
  assert.equal(sameProcess(undefined, start), false, 'a record without a start time');
  assert.equal(sameProcess(undefined, null), false);
});

test('ownsGroup: a live leader needs its start time, a gone leader leaves the group ours while it has members', () => {
  const start = 'Mon Dec 28 10:00:00 2026';
  const now = { sameBoot: true };
  assert.equal(ownsGroup(start, { ...now, leaderStart: start, groupAlive: true }), true);
  assert.equal(ownsGroup(start, { ...now, leaderStart: 'Tue Dec 29 09:00:00 2026', groupAlive: true }), false, 'a reused pid');
  assert.equal(ownsGroup(start, { ...now, leaderStart: null, groupAlive: true }), true, 'leader died, members live');
  assert.equal(ownsGroup(start, { ...now, leaderStart: null, groupAlive: false }), false, 'everything is gone');
  assert.equal(ownsGroup(start, { sameBoot: false, leaderStart: null, groupAlive: true }), false, 'a group of a later boot');
  assert.equal(ownsGroup(start, { sameBoot: false, leaderStart: start, groupAlive: true }), true, 'a live leader after a step of the wall clock');
});

test('sameBoot: two readings of one boot match, another boot or a missing reading does not', () => {
  assert.equal(sameBoot(bootTime(), bootTime()), true);
  assert.equal(sameBoot(1_000_000, 1_000_030), true);
  assert.equal(sameBoot(1_000_000, 1_000_600), false);
  assert.equal(sameBoot(undefined, bootTime()), false);
});

test('processStart reads this process and nothing for a pid that does not exist', () => {
  assert.ok(processStart(process.pid));
  assert.equal(processStart(process.pid), processStart(process.pid));
  assert.equal(processStart(2 ** 22 + 12345), null);
});

test('freePort never returns a port that is in its taken set, and adds the one it returns', async () => {
  const { freePort } = await import('./processes.mjs');
  const first = await freePort();
  const taken = new Set([first]);
  for (let i = 0; i < 20; i++) assert.notEqual(await freePort(taken), first);
  assert.equal(taken.size, 21);
});
