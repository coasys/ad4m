import assert from 'node:assert/strict';
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { test } from 'node:test';

import { ensureNativeModule } from './processes.mjs';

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
