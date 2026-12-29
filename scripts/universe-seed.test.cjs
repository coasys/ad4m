// node --test scripts/universe-seed.test.cjs
const test = require('node:test')
const assert = require('node:assert')
const fs = require('node:fs')
const { spawnSync } = require('node:child_process')
const os = require('node:os')
const path = require('node:path')
const {
  SEEDS_DIR,
  DEFAULT_FILE,
  DEFAULT_MARKER,
  STAGING_STORE_URL,
  universeOf,
  sealUniverseSeed,
  parseDefault,
  seedText,
  checkBuilt,
} = require('./universe-seed.cjs')
const { storeConfig } = require('./we-store-config.cjs')

const seedsDir = SEEDS_DIR
const universeSeed = (n) => JSON.parse(fs.readFileSync(path.join(seedsDir, `${n}.json`), 'utf8'))
const stagingKeys = universeSeed('staging').identityStore.keys
const committed = universeSeed('development')
const production = { PRODUCTION_IDENTITY_STORE_URL: 'https://store.coasys.id', PRODUCTION_IDENTITY_STORE_KEYS: ' zProdKey , zNext ' }

test('every committed seed names its own universe, and the default is development', () => {
  for (const universe of ['development', 'staging', 'production']) {
    assert.strictEqual(universeOf(universeSeed(universe)), universe)
    assert.strictEqual(
      seedText(universeSeed(universe)),
      fs.readFileSync(path.join(seedsDir, `${universe}.json`), 'utf8'),
      `${universe}.json is written the way seedText writes it`,
    )
  }
  assert.strictEqual(parseDefault(fs.readFileSync(DEFAULT_FILE, 'utf8')), 'development', 'a build nobody sealed is a development build')
  assert.strictEqual(committed.identityStore.url, 'https://store-dev.coasys.app')
  assert.strictEqual(universeSeed('staging').identityStore.url, STAGING_STORE_URL)
})

test('a seed without a universe, or with a universe that is none of the three, is refused', () => {
  assert.throws(() => universeOf({}), /development, staging or production/)
  assert.throws(() => universeOf({ universe: 'testnet' }), /development, staging or production/)
})

test('a production universe seed is sealed only to the store universes.json names, never with a staging key', () => {
  const prod = sealUniverseSeed(universeSeed('production'), 'production', production, stagingKeys)
  assert.deepStrictEqual(prod.identityStore, { url: 'https://store.coasys.id', keys: ['zProdKey', 'zNext'] })
  const { identityStore: _a, ...rest } = prod
  const { identityStore: _b, ...original } = universeSeed('production')
  assert.deepStrictEqual(rest, original, 'sealing replaces the store and nothing else')
  assert.deepStrictEqual(sealUniverseSeed(prod, 'production', production, stagingKeys), prod, 'sealing twice changes nothing')
  assert.throws(() => sealUniverseSeed(universeSeed('production'), 'production', {}, stagingKeys), /PRODUCTION_IDENTITY_STORE_URL/)
  assert.throws(
    () => sealUniverseSeed(universeSeed('production'), 'production', { ...production, PRODUCTION_IDENTITY_STORE_URL: 'https://store.coasys.app' }, stagingKeys),
    /not the one universes.json names/,
  )
  assert.throws(
    () => sealUniverseSeed(universeSeed('production'), 'production', { ...production, PRODUCTION_IDENTITY_STORE_KEYS: stagingKeys[0] }, stagingKeys),
    /staging key/,
  )
  assert.throws(
    () => sealUniverseSeed(universeSeed('production'), 'production', { ...production, PRODUCTION_IDENTITY_STORE_URL: `${STAGING_STORE_URL}/` }, stagingKeys),
    /is the staging store/,
  )
  // The staging store before the move still serves old staging spaces: production neither names nor trusts it.
  assert.throws(
    () => sealUniverseSeed(universeSeed('production'), 'production', { ...production, PRODUCTION_IDENTITY_STORE_URL: 'https://STORE.ad4m.dev:443' }, stagingKeys),
    /is the staging store/,
  )
  assert.throws(
    () => sealUniverseSeed(universeSeed('production'), 'production', { ...production, PRODUCTION_IDENTITY_STORE_KEYS: 'zProdKey,z6MkhPbF9K34GSKpCo9n7XVdAoCctP2Kw7SNJeRWLx7bu9Fj' }, stagingKeys),
    /staging key \(z6MkhPbF9K34GSKpCo9n7XVdAoCctP2Kw7SNJeRWLx7bu9Fj\)/,
  )
  assert.throws(
    () => sealUniverseSeed(universeSeed('production'), 'production', { ...production, PRODUCTION_IDENTITY_STORE_URL: 'http://store.coasys.id' }, stagingKeys),
    /not an https URL/,
  )
  assert.deepStrictEqual(sealUniverseSeed(universeSeed('staging'), 'staging', {}, stagingKeys), universeSeed('staging'))
  assert.throws(() => sealUniverseSeed(universeSeed('staging'), 'production', production, stagingKeys), /names the universe "staging"/)
  assert.throws(() => sealUniverseSeed(universeSeed('staging'), 'testnet', production, stagingKeys), /names the universe "staging"/)
})

test('an environment store override works on a development seed and is refused on a production one', () => {
  const env = { AD4M_IDENTITY_STORE_URL: 'http://localhost:8787', AD4M_IDENTITY_STORE_KEYS: 'zLocal' }
  assert.deepStrictEqual(storeConfig(committed, env), { url: 'http://localhost:8787', keys: 'zLocal' })
  const sealed = sealUniverseSeed(universeSeed('production'), 'production', production, stagingKeys)
  assert.throws(() => storeConfig(sealed, env), /production seed/)
  assert.throws(() => storeConfig(sealed, { AD4M_IDENTITY_STORE_URL: 'http://localhost:8787' }), /production seed/)
  assert.deepStrictEqual(storeConfig(sealed, {}), { url: 'https://store.coasys.id', keys: 'zProdKey,zNext' })
})

/** A fake build: all three seeds compiled in, and the default marker of `universe`. */
const fakeBuild = (universe, seeds = {}) =>
  Buffer.from(
    ['development', 'staging', 'production'].map((n) => seedText(seeds[n] ?? universeSeed(n))).join('\0') + `\0${DEFAULT_MARKER}${universe}\0`,
  )

test('a built file is checked by its default marker, and every build holds all three seeds', () => {
  for (const universe of ['development', 'staging']) {
    checkBuilt(fakeBuild(universe), universeSeed(universe), universe)
    for (const other of ['development', 'staging'].filter((n) => n !== universe)) {
      assert.throws(() => checkBuilt(fakeBuild(other), universeSeed(universe), universe), new RegExp(`default marker ${DEFAULT_MARKER}${universe}`))
    }
  }
  const prod = sealUniverseSeed(universeSeed('production'), 'production', production, stagingKeys)
  const built = fakeBuild('production', { production: prod })
  // The staging seed and its store are in a production build: only the default decides.
  checkBuilt(built, prod, 'production')
  assert.throws(() => checkBuilt(fakeBuild('staging', { production: prod }), prod, 'production'), /default marker/)
  assert.throws(() => checkBuilt(Buffer.concat([built, Buffer.from(`${DEFAULT_MARKER}staging`)]), prod, 'production'), /no other default marker/)
  // An unsealed production seed (no store keys) is not a production build.
  assert.throws(() => checkBuilt(fakeBuild('production'), universeSeed('production'), 'production'), /not sealed/)
  // The seed of another universe is refused.
  assert.throws(() => checkBuilt(built, universeSeed('staging'), 'production'), /seed is staging, not production/)
  // A marker followed by more letters is not that marker.
  assert.throws(() => checkBuilt(Buffer.from(`${seedText(universeSeed('staging'))} ${DEFAULT_MARKER}stagingx`), universeSeed('staging'), 'staging'), /default marker/)
})

test('the committed default universe is development', () => {
  assert.strictEqual(parseDefault(fs.readFileSync(DEFAULT_FILE, 'utf8')), 'development')
  assert.throws(() => parseDefault('testnet'), /development, staging or production/)
})

/** A copy of the repo the script can seal: scripts/universe-seed.cjs and seeds/. */
const repoCopy = () => {
  const root = fs.mkdtempSync(path.join(os.tmpdir(), 'universe-seed-'))
  fs.mkdirSync(path.join(root, 'scripts'))
  fs.copyFileSync(path.join(__dirname, 'universe-seed.cjs'), path.join(root, 'scripts', 'universe-seed.cjs'))
  fs.cpSync(seedsDir, path.join(root, 'seeds'), { recursive: true })
  return root
}
const runIn = (root, universe, env = {}) =>
  spawnSync(process.execPath, [path.join(root, 'scripts', 'universe-seed.cjs'), universe], { env: { PATH: process.env.PATH, ...env }, encoding: 'utf8' })

test('the command seals seeds/production.json and the default, and fails without the variables', () => {
  const root = repoCopy()

  const failed = runIn(root, 'production')
  assert.strictEqual(failed.status, 1)
  assert.match(failed.stderr, /PRODUCTION_IDENTITY_STORE_URL/)
  assert.strictEqual(fs.readFileSync(path.join(root, 'seeds', 'default-universe.txt'), 'utf8'), 'development', 'default unchanged on failure')
  assert.deepStrictEqual(JSON.parse(fs.readFileSync(path.join(root, 'seeds', 'production.json'), 'utf8')).identityStore.keys, [], 'seed unchanged on failure')

  const ok = runIn(root, 'production', production)
  assert.strictEqual(ok.status, 0, ok.stderr)
  const sealed = JSON.parse(fs.readFileSync(path.join(root, 'seeds', 'production.json'), 'utf8'))
  assert.strictEqual(sealed.network, 'production')
  assert.deepStrictEqual(sealed.identityStore, { url: 'https://store.coasys.id', keys: ['zProdKey', 'zNext'] })
  assert.strictEqual(fs.readFileSync(path.join(root, 'seeds', 'default-universe.txt'), 'utf8'), 'production')
  assert.deepStrictEqual(JSON.parse(fs.readFileSync(path.join(root, 'seeds', 'staging.json'), 'utf8')), universeSeed('staging'), 'other seeds untouched')
  // The run twice: a sealed seed is sealed again to the same store.
  assert.strictEqual(runIn(root, 'production', production).status, 0)
})

test('the staging command seals the default, and a production default is not turned back', () => {
  const root = repoCopy()

  assert.strictEqual(runIn(root, 'staging').status, 0)
  assert.strictEqual(fs.readFileSync(path.join(root, 'seeds', 'default-universe.txt'), 'utf8'), 'staging')
  assert.deepStrictEqual(JSON.parse(fs.readFileSync(path.join(root, 'seeds', 'staging.json'), 'utf8')), universeSeed('staging'), 'the seed is not rewritten')

  assert.strictEqual(runIn(root, 'production', production).status, 0)
  const refused = runIn(root, 'staging')
  assert.strictEqual(refused.status, 1)
  assert.match(refused.stderr, /production already/)
  assert.strictEqual(fs.readFileSync(path.join(root, 'seeds', 'default-universe.txt'), 'utf8'), 'production')
  const devRefused = runIn(root, 'development')
  assert.strictEqual(devRefused.status, 1)
})
