import assert from 'node:assert/strict';
import { existsSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import path from 'node:path';
import { test } from 'node:test';

import { Custody } from './custody.mjs';

/** A custody whose program cannot start: every call rejects, and this process lives on. */
async function assertUnstartable(binary) {
  const dir = mkdtempSync(path.join(tmpdir(), 'local-universe-custody-test-'));
  const custody = new Custody({ binary, executorPort: 1, credential: 'test', dir });
  await assert.rejects(custody.call('state', {}, 5_000), /custody state: .*the custody process failed to start/);
  await assert.rejects(custody.call('state', {}, 5_000), /failed to start/);
  await custody.stop();
  assert.ok(existsSync(dir), 'stop() keeps a folder the caller gave');
  rmSync(dir, { recursive: true, force: true });
}

test('Custody: a missing program rejects its calls instead of ending Node', async () => {
  await assertUnstartable(path.join(tmpdir(), 'no-such-ad4m-custody'));
});

test('Custody: a program that is not executable rejects its calls instead of ending Node', async () => {
  const dir = mkdtempSync(path.join(tmpdir(), 'local-universe-custody-bin-'));
  const binary = path.join(dir, 'ad4m-custody');
  writeFileSync(binary, 'not a program', { mode: 0o644 });
  try {
    await assertUnstartable(binary);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
