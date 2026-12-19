// node --test scripts/network-seed.test.cjs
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
  networkOf,
  sealNetworkSeed,
  parseDefault,
  seedText,
  checkBuilt,
} = require('./network-seed.cjs')
const { storeConfig } = require('./we-store-config.cjs')

const seedsDir = SEEDS_DIR
const networkSeed = (n) => JSON.parse(fs.readFileSync(path.join(seedsDir, `${n}.json`), 'utf8'))
const stagingKeys = networkSeed('staging').identityStore.keys
const committed = networkSeed('development')
const production = { PRODUCTION_IDENTITY_STORE_URL: 'https://store.coasys.id', PRODUCTION_IDENTITY_STORE_KEYS: ' zProdKey , zNext ' }

test('every committed seed names its own network, and the default is development', () => {
  for (const network of ['development', 'staging', 'production']) {
    assert.strictEqual(networkOf(networkSeed(network)), network)
    assert.strictEqual(
      seedText(networkSeed(network)),
      fs.readFileSync(path.join(seedsDir, `${network}.json`), 'utf8'),
      `${network}.json is written the way seedText writes it`,
    )
  }
  assert.strictEqual(parseDefault(fs.readFileSync(DEFAULT_FILE, 'utf8')), 'development', 'a build nobody sealed is a development build')
  assert.strictEqual(committed.identityStore.url, 'https://store-dev.coasys.app')
  assert.strictEqual(networkSeed('staging').identityStore.url, STAGING_STORE_URL)
})

test('a seed without a network, or with a network that is none of the three, is refused', () => {
  assert.throws(() => networkOf({}), /development, staging or production/)
  assert.throws(() => networkOf({ network: 'testnet' }), /development, staging or production/)
})

test('a production network seed is sealed only to the store networks.json names, never with a staging key', () => {
  const prod = sealNetworkSeed(networkSeed('production'), 'production', production, stagingKeys)
  assert.deepStrictEqual(prod.identityStore, { url: 'https://store.coasys.id', keys: ['zProdKey', 'zNext'] })
  const { identityStore: _a, ...rest } = prod
  const { identityStore: _b, ...original } = networkSeed('production')
  assert.deepStrictEqual(rest, original, 'sealing replaces the store and nothing else')
  assert.deepStrictEqual(sealNetworkSeed(prod, 'production', production, stagingKeys), prod, 'sealing twice changes nothing')
  assert.throws(() => sealNetworkSeed(networkSeed('production'), 'production', {}, stagingKeys), /PRODUCTION_IDENTITY_STORE_URL/)
  assert.throws(
    () => sealNetworkSeed(networkSeed('production'), 'production', { ...production, PRODUCTION_IDENTITY_STORE_URL: 'https://store.coasys.app' }, stagingKeys),
    /not the one networks.json names/,
  )
  assert.throws(
    () => sealNetworkSeed(networkSeed('production'), 'production', { ...production, PRODUCTION_IDENTITY_STORE_KEYS: stagingKeys[0] }, stagingKeys),
    /staging key/,
  )
  assert.throws(
    () => sealNetworkSeed(networkSeed('production'), 'production', { ...production, PRODUCTION_IDENTITY_STORE_URL: `${STAGING_STORE_URL}/` }, stagingKeys),
    /is the staging store/,
  )
  assert.throws(
    () => sealNetworkSeed(networkSeed('production'), 'production', { ...production, PRODUCTION_IDENTITY_STORE_URL: 'http://store.coasys.id' }, stagingKeys),
    /not an https URL/,
  )
  assert.deepStrictEqual(sealNetworkSeed(networkSeed('staging'), 'staging', {}, stagingKeys), networkSeed('staging'))
  assert.throws(() => sealNetworkSeed(networkSeed('staging'), 'production', production, stagingKeys), /names the network "staging"/)
  assert.throws(() => sealNetworkSeed(networkSeed('staging'), 'testnet', production, stagingKeys), /names the network "staging"/)
})

test('an environment store override works on a development seed and is refused on a production one', () => {
  const env = { AD4M_IDENTITY_STORE_URL: 'http://localhost:8787', AD4M_IDENTITY_STORE_KEYS: 'zLocal' }
  assert.deepStrictEqual(storeConfig(committed, env), { url: 'http://localhost:8787', keys: 'zLocal' })
  const sealed = sealNetworkSeed(networkSeed('production'), 'production', production, stagingKeys)
  assert.throws(() => storeConfig(sealed, env), /production seed/)
  assert.throws(() => storeConfig(sealed, { AD4M_IDENTITY_STORE_URL: 'http://localhost:8787' }), /production seed/)
  assert.deepStrictEqual(storeConfig(sealed, {}), { url: 'https://store.coasys.id', keys: 'zProdKey,zNext' })
})

/** A fake build: all three seeds compiled in, and the default marker of `network`. */
const fakeBuild = (network, seeds = {}) =>
  Buffer.from(
    ['development', 'staging', 'production'].map((n) => seedText(seeds[n] ?? networkSeed(n))).join('\0') + `\0${DEFAULT_MARKER}${network}\0`,
  )

test('a built file is checked by its default marker, and every build holds all three seeds', () => {
  for (const network of ['development', 'staging']) {
    checkBuilt(fakeBuild(network), networkSeed(network), network)
    for (const other of ['development', 'staging'].filter((n) => n !== network)) {
      assert.throws(() => checkBuilt(fakeBuild(other), networkSeed(network), network), new RegExp(`default marker ${DEFAULT_MARKER}${network}`))
    }
  }
  const prod = sealNetworkSeed(networkSeed('production'), 'production', production, stagingKeys)
  const built = fakeBuild('production', { production: prod })
  // The staging seed and its store are in a production build: only the default decides.
  checkBuilt(built, prod, 'production')
  assert.throws(() => checkBuilt(fakeBuild('staging', { production: prod }), prod, 'production'), /default marker/)
  assert.throws(() => checkBuilt(Buffer.concat([built, Buffer.from(`${DEFAULT_MARKER}staging`)]), prod, 'production'), /no other default marker/)
  // An unsealed production seed (no store keys) is not a production build.
  assert.throws(() => checkBuilt(fakeBuild('production'), networkSeed('production'), 'production'), /not sealed/)
  // The seed of another network is refused.
  assert.throws(() => checkBuilt(built, networkSeed('staging'), 'production'), /seed is staging, not production/)
  // A marker followed by more letters is not that marker.
  assert.throws(() => checkBuilt(Buffer.from(`${seedText(networkSeed('staging'))} ${DEFAULT_MARKER}stagingx`), networkSeed('staging'), 'staging'), /default marker/)
})

test('the committed default network is development', () => {
  assert.strictEqual(parseDefault(fs.readFileSync(DEFAULT_FILE, 'utf8')), 'development')
  assert.throws(() => parseDefault('testnet'), /development, staging or production/)
})

/** A copy of the repo the script can seal: scripts/network-seed.cjs and seeds/. */
const repoCopy = () => {
  const root = fs.mkdtempSync(path.join(os.tmpdir(), 'network-seed-'))
  fs.mkdirSync(path.join(root, 'scripts'))
  fs.copyFileSync(path.join(__dirname, 'network-seed.cjs'), path.join(root, 'scripts', 'network-seed.cjs'))
  fs.cpSync(seedsDir, path.join(root, 'seeds'), { recursive: true })
  return root
}
const runIn = (root, network, env = {}) =>
  spawnSync(process.execPath, [path.join(root, 'scripts', 'network-seed.cjs'), network], { env: { PATH: process.env.PATH, ...env }, encoding: 'utf8' })

test('the command seals seeds/production.json and the default, and fails without the variables', () => {
  const root = repoCopy()

  const failed = runIn(root, 'production')
  assert.strictEqual(failed.status, 1)
  assert.match(failed.stderr, /PRODUCTION_IDENTITY_STORE_URL/)
  assert.strictEqual(fs.readFileSync(path.join(root, 'seeds', 'default-network.txt'), 'utf8'), 'development', 'default unchanged on failure')
  assert.deepStrictEqual(JSON.parse(fs.readFileSync(path.join(root, 'seeds', 'production.json'), 'utf8')).identityStore.keys, [], 'seed unchanged on failure')

  const ok = runIn(root, 'production', production)
  assert.strictEqual(ok.status, 0, ok.stderr)
  const sealed = JSON.parse(fs.readFileSync(path.join(root, 'seeds', 'production.json'), 'utf8'))
  assert.strictEqual(sealed.network, 'production')
  assert.deepStrictEqual(sealed.identityStore, { url: 'https://store.coasys.id', keys: ['zProdKey', 'zNext'] })
  assert.strictEqual(fs.readFileSync(path.join(root, 'seeds', 'default-network.txt'), 'utf8'), 'production')
  assert.deepStrictEqual(JSON.parse(fs.readFileSync(path.join(root, 'seeds', 'staging.json'), 'utf8')), networkSeed('staging'), 'other seeds untouched')
  // The run twice: a sealed seed is sealed again to the same store.
  assert.strictEqual(runIn(root, 'production', production).status, 0)
})

test('the staging command seals the default, and a production default is not turned back', () => {
  const root = repoCopy()

  assert.strictEqual(runIn(root, 'staging').status, 0)
  assert.strictEqual(fs.readFileSync(path.join(root, 'seeds', 'default-network.txt'), 'utf8'), 'staging')
  assert.deepStrictEqual(JSON.parse(fs.readFileSync(path.join(root, 'seeds', 'staging.json'), 'utf8')), networkSeed('staging'), 'the seed is not rewritten')

  assert.strictEqual(runIn(root, 'production', production).status, 0)
  const refused = runIn(root, 'staging')
  assert.strictEqual(refused.status, 1)
  assert.match(refused.stderr, /production already/)
  assert.strictEqual(fs.readFileSync(path.join(root, 'seeds', 'default-network.txt'), 'utf8'), 'production')
  const devRefused = runIn(root, 'development')
  assert.strictEqual(devRefused.status, 1)
})

test('the test runner packages the production seed for the release it downloads', () => {
  // test-runner downloads `releases/latest`: the newest release that is not a prerelease, which is
  // production's (staging releases are prereleases), and `init`s it with the packaged seed. A
  // production executor pins its service URLs to its compiled-in production seed, so the packaged
  // seed is seeds/production.json itself: name-network checks it names production.
  const fixture = path.join(__dirname, '..', 'seeds', 'production.json')
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'network-seed-runner-'))
  const copy = path.join(dir, 'bootstrapSeed.json')
  const run = (network) => spawnSync(process.execPath, [path.join(__dirname, 'network-seed.cjs'), 'name-network', network, fixture, copy], { encoding: 'utf8' })

  const ok = run('production')
  assert.strictEqual(ok.status, 0, ok.stderr)
  assert.deepStrictEqual(JSON.parse(fs.readFileSync(copy, 'utf8')), networkSeed('production'))

  assert.strictEqual(run('nowhere').status, 1)
  // The prepublish step of the package is that command, for production.
  const pkg = JSON.parse(fs.readFileSync(path.join(__dirname, '..', 'test-runner', 'package.json'), 'utf8'))
  assert.match(pkg.scripts.prepublishOnly, /network-seed\.cjs name-network production \.\.\/seeds\/production\.json \.\/bootstrapSeed\.json/)
})
