// node --test scripts/require-store-keys.test.mjs (needs the package's wrangler: pnpm install)
import assert from 'node:assert/strict'
import { spawnSync } from 'node:child_process'
import { mkdtempSync, readFileSync, writeFileSync } from 'node:fs'
import { tmpdir } from 'node:os'
import path from 'node:path'
import { test } from 'node:test'
import { fileURLToPath } from 'node:url'
import { storeKeys } from './require-store-keys.mjs'

const here = path.dirname(fileURLToPath(import.meta.url))
const script = path.join(here, 'require-store-keys.mjs')
const committed = path.join(here, '..', 'wrangler.toml')

const run = (...args) => spawnSync(process.execPath, [script, ...args], { encoding: 'utf8' })

/** A copy of the committed wrangler.toml with production's STORE_KEYS set to `keys`. */
function withProductionKeys(keys) {
  const toml = readFileSync(committed, 'utf8')
  // Production is the one universe of the committed file with an empty list.
  const changed = toml.replace('STORE_KEYS = ""', `STORE_KEYS = ${JSON.stringify(keys)}`)
  assert.notEqual(changed, toml, 'the committed wrangler.toml has STORE_KEYS = ""')
  const file = path.join(mkdtempSync(path.join(tmpdir(), 'require-store-keys-')), 'wrangler.toml')
  writeFileSync(file, changed)
  return file
}

test('the committed staging and development gateways have their store key', () => {
  assert.deepEqual(storeKeys('staging', committed), ['z6MkqKssg6vN33QzZxxa2uAoFk7QCtoHgCtYk6QJDSeKobBN'])
  assert.deepEqual(storeKeys('development', committed), ['z6Mkgy6ktQoSb5o5gmCs2Z9Pbd5nADKiAb2iQnjg1SV1e166'])
})

test('the committed production gateway has no store key, and its deploy is refused', () => {
  assert.deepEqual(storeKeys('production', committed), [])
  const result = run('production', committed)
  assert.equal(result.status, 1)
  assert.match(result.stdout, /^::error::\[env\.production\] of .* has no STORE_KEYS/m)
})

test('a production gateway with store keys deploys', () => {
  const file = withProductionKeys('z6MkA, z6MkB')
  assert.deepEqual(storeKeys('production', file), ['z6MkA', 'z6MkB'])
  const result = run('production', file)
  assert.equal(result.status, 0, result.stdout + result.stderr)
  assert.match(result.stdout, /^production: 2 store key\(s\): z6MkA, z6MkB$/m)
})

test('a list of only commas and spaces is no store key', () => {
  assert.deepEqual(storeKeys('production', withProductionKeys(' , ')), [])
})

test('a universe with no [env.<universe>] is refused', () => {
  assert.throws(() => storeKeys('nowhere', committed), /No environment found in configuration with name "nowhere"/)
  assert.notEqual(run('nowhere', committed).status, 0)
})

test('no universe is a usage error', () => {
  assert.equal(run().status, 2)
})
