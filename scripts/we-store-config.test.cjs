// node --test scripts/we-store-config.test.cjs
const test = require('node:test')
const assert = require('node:assert')
const { execFileSync } = require('node:child_process')
const path = require('node:path')
const { SEED, storeConfig } = require('./we-store-config.cjs')

const seed = { network: 'development', identityStore: { url: 'https://store.example', keys: ['zKeyOne', 'zKeyTwo'] } }

test('the seed names the store', () => {
  assert.deepStrictEqual(storeConfig(seed, {}), { url: 'https://store.example', keys: 'zKeyOne,zKeyTwo' })
})

test('the environment overrides the seed, and an empty variable does not', () => {
  const env = { AD4M_IDENTITY_STORE_URL: 'http://localhost:8787', AD4M_IDENTITY_STORE_KEYS: ' zLocal , zOther ' }
  assert.deepStrictEqual(storeConfig(seed, env), { url: 'http://localhost:8787', keys: 'zLocal,zOther' })
  const empty = { AD4M_IDENTITY_STORE_URL: '', AD4M_IDENTITY_STORE_KEYS: '' }
  assert.deepStrictEqual(storeConfig(seed, empty), storeConfig(seed, {}))
})

test('an empty URL or key list is refused', () => {
  assert.throws(() => storeConfig({ network: 'development' }, {}), /no identity store URL/)
  assert.throws(() => storeConfig({ network: 'development', identityStore: { url: '', keys: ['zKey'] } }, {}), /no identity store URL/)
  assert.throws(() => storeConfig({ network: 'development', identityStore: { url: 'https://store.example', keys: [] } }, {}), /no identity store keys/)
  assert.throws(() => storeConfig(seed, { AD4M_IDENTITY_STORE_KEYS: ' , ' }), /no identity store keys/)
})

test('a seed without a universe is refused', () => {
  assert.throws(() => storeConfig({ identityStore: { url: 'https://store.example', keys: ['zKey'] } }, {}), /universe is undefined/)
})

test('a URL without keys is refused', () => {
  assert.throws(() => storeConfig(seed, { AD4M_IDENTITY_STORE_URL: 'http://localhost:8787' }), /AD4M_IDENTITY_STORE_KEYS/)
  assert.deepStrictEqual(storeConfig(seed, { AD4M_IDENTITY_STORE_KEYS: 'zLocal' }), { url: 'https://store.example', keys: 'zLocal' })
})

test('the command prints the store of the seed the executor compiles in', () => {
  const { identityStore } = require(SEED)
  const env = { ...process.env }
  delete env.AD4M_IDENTITY_STORE_URL
  delete env.AD4M_IDENTITY_STORE_KEYS
  const out = execFileSync(process.execPath, [path.join(__dirname, 'we-store-config.cjs')], { env, encoding: 'utf8' })
  assert.strictEqual(out, `${identityStore.url}\n${identityStore.keys.join(',')}\n`)
})
