// node --test scripts/network-seed.test.cjs
const test = require('node:test')
const assert = require('node:assert')
const fs = require('node:fs')
const { execFileSync, spawnSync } = require('node:child_process')
const os = require('node:os')
const path = require('node:path')
const {
  SEED_FILES,
  DEFAULT_FILE,
  DEFAULT_MARKER,
  STAGING_STORE_URL,
  networkOf,
  sealSeed,
  sealNetworkSeed,
  parseDefault,
  seedText,
  checkBuilt,
} = require('./network-seed.cjs')
const { storeConfig } = require('./we-store-config.cjs')

const committed = JSON.parse(fs.readFileSync(SEED_FILES[0], 'utf8'))
const production = { PRODUCTION_IDENTITY_STORE_URL: 'https://store.coasys.id', PRODUCTION_IDENTITY_STORE_KEYS: ' zProdKey , zNext ' }

test('the committed seeds are development, with the staging store, and are the same file twice', () => {
  assert.strictEqual(committed.network, 'development', 'the committed seed names the network, so a build nobody sealed is a development one')
  assert.strictEqual(networkOf(committed), 'development')
  assert.strictEqual(committed.identityStore.url, STAGING_STORE_URL)
  assert.strictEqual(fs.readFileSync(SEED_FILES[0], 'utf8'), fs.readFileSync(SEED_FILES[1], 'utf8'))
  assert.strictEqual(seedText(committed), fs.readFileSync(SEED_FILES[0], 'utf8'), 'the file is written the way seedText writes it')
})

test('a sealed production seed is sealed again only to the same store, never to a staging key', () => {
  const sealed = sealSeed(committed, 'production', production)
  assert.deepStrictEqual(sealSeed(sealed, 'production', production), sealed)
  const stagingKey = committed.identityStore.keys[0]
  const withStagingKey = { ...production, PRODUCTION_IDENTITY_STORE_KEYS: `zProdKey,${stagingKey}` }
  assert.throws(() => sealSeed(sealed, 'production', withStagingKey), /sealed to a production store already/)
  const otherUrl = { ...production, PRODUCTION_IDENTITY_STORE_URL: 'https://other.example' }
  assert.throws(() => sealSeed(sealed, 'production', otherUrl), /sealed to a production store already/)
})

test('a staging seal names staging and nothing else, and ignores the production variables', () => {
  const sealed = sealSeed(committed, 'staging', production)
  assert.strictEqual(sealed.network, 'staging')
  const { network: _a, ...rest } = sealed
  const { network: _b, ...original } = committed
  assert.deepStrictEqual(rest, original)
  assert.deepStrictEqual(sealSeed(sealed, 'staging', {}), sealed, 'sealing twice changes nothing')
  assert.strictEqual(networkOf(sealSeed(sealed, 'development', {})), 'development', 'a staging seed can be sealed back to development')
})

test('a seed from before the field is staging, and a development seal names development', () => {
  const { network: _was, ...old } = committed
  assert.strictEqual(networkOf(old), 'staging')
  assert.strictEqual(sealSeed(old, 'development', {}).network, 'development')
})

test('a production seal swaps the store and names the network, and nothing else', () => {
  const sealed = sealSeed(committed, 'production', production)
  assert.deepStrictEqual(sealed.identityStore, { url: 'https://store.coasys.id', keys: ['zProdKey', 'zNext'] })
  assert.strictEqual(sealed.network, 'production')
  const { identityStore: _a, network: _b, ...rest } = sealed
  const { identityStore: _c, network: _d, ...original } = committed
  assert.deepStrictEqual(rest, original)
})

test('a production seal fails, naming the variables, when the store is not given', () => {
  for (const env of [{}, { PRODUCTION_IDENTITY_STORE_URL: 'https://store.coasys.id' }, { PRODUCTION_IDENTITY_STORE_KEYS: 'zProdKey' }, { ...production, PRODUCTION_IDENTITY_STORE_KEYS: ' , ' }]) {
    assert.throws(() => sealSeed(committed, 'production', env), /PRODUCTION_IDENTITY_STORE_URL and PRODUCTION_IDENTITY_STORE_KEYS/)
  }
})

test('a production seal refuses the staging store, its keys and a plain-http store', () => {
  assert.throws(() => sealSeed(committed, 'production', { ...production, PRODUCTION_IDENTITY_STORE_URL: `${STAGING_STORE_URL}/` }), /is the staging store/)
  assert.throws(() => sealSeed(committed, 'production', { ...production, PRODUCTION_IDENTITY_STORE_KEYS: committed.identityStore.keys[0] }), /staging key/)
  assert.throws(() => sealSeed(committed, 'production', { ...production, PRODUCTION_IDENTITY_STORE_URL: 'http://store.coasys.id' }), /not an https URL/)
  assert.throws(() => sealSeed(committed, 'production', { ...production, PRODUCTION_IDENTITY_STORE_URL: 'https://example.com:bad' }), /not an https URL/)
})

test('a production seal refuses the staging store in any spelling of its origin', () => {
  for (const spelling of ['https://STORE.AD4M.DEV', 'https://store.ad4m.dev:443', 'https://Store.Ad4m.Dev:443/', 'https://store.ad4m.dev/some/path']) {
    assert.throws(
      () => sealSeed(committed, 'production', { ...production, PRODUCTION_IDENTITY_STORE_URL: spelling }),
      /is the staging store/,
      spelling,
    )
  }
  // Another port is another origin, and another host is another store.
  sealSeed(committed, 'production', { ...production, PRODUCTION_IDENTITY_STORE_URL: 'https://store.ad4m.dev:8443' })
  sealSeed(committed, 'production', { ...production, PRODUCTION_IDENTITY_STORE_URL: 'https://store.ad4m.dev.example' })
})

test('a production seed is never turned into a staging or development one', () => {
  const sealed = sealSeed(committed, 'production', production)
  assert.throws(() => sealSeed(sealed, 'staging', {}), /production seed/)
  assert.throws(() => sealSeed(sealed, 'development', {}), /production seed/)
  assert.throws(() => sealSeed(committed, 'testnet', {}), /development, staging or production/)
  assert.throws(() => networkOf({ network: 'testnet' }), /development, staging or production/)
})

test('an environment store override works on a staging seed and is refused on a production one', () => {
  const env = { AD4M_IDENTITY_STORE_URL: 'http://localhost:8787', AD4M_IDENTITY_STORE_KEYS: 'zLocal' }
  assert.deepStrictEqual(storeConfig(committed, env), { url: 'http://localhost:8787', keys: 'zLocal' })
  const sealed = sealSeed(committed, 'production', production)
  assert.throws(() => storeConfig(sealed, env), /production seed/)
  assert.throws(() => storeConfig(sealed, { AD4M_IDENTITY_STORE_URL: 'http://localhost:8787' }), /production seed/)
  assert.deepStrictEqual(storeConfig(sealed, {}), { url: 'https://store.coasys.id', keys: 'zProdKey,zNext' })
})

const seedsDir = path.join(__dirname, '..', 'seeds')
const networkSeed = (n) => JSON.parse(fs.readFileSync(path.join(seedsDir, `${n}.json`), 'utf8'))
const stagingKeys = networkSeed('staging').identityStore.keys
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

test('a production network seed is sealed only to the store networks.json names, never with a staging key', () => {
  const prod = sealNetworkSeed(networkSeed('production'), 'production', production, stagingKeys)
  assert.deepStrictEqual(prod.identityStore, { url: 'https://store.coasys.id', keys: ['zProdKey', 'zNext'] })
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
  assert.deepStrictEqual(sealNetworkSeed(networkSeed('staging'), 'staging', {}, stagingKeys), networkSeed('staging'))
  assert.throws(() => sealNetworkSeed(networkSeed('staging'), 'production', production, stagingKeys), /names the network "staging"/)
})

test('the committed default network is development', () => {
  assert.strictEqual(parseDefault(fs.readFileSync(DEFAULT_FILE, 'utf8')), 'development')
  assert.throws(() => parseDefault('testnet'), /development, staging or production/)
})

test('the command seals a copy of the seed files for production and fails without the variables', () => {
  const root = fs.mkdtempSync(path.join(os.tmpdir(), 'network-seed-'))
  fs.mkdirSync(path.join(root, 'scripts'))
  fs.mkdirSync(path.join(root, 'rust-executor', 'src'), { recursive: true })
  fs.mkdirSync(path.join(root, 'cli'))
  fs.copyFileSync(path.join(__dirname, 'network-seed.cjs'), path.join(root, 'scripts', 'network-seed.cjs'))
  for (const file of SEED_FILES) fs.copyFileSync(file, path.join(root, path.relative(path.join(__dirname, '..'), file)))
  fs.cpSync(seedsDir, path.join(root, 'seeds'), { recursive: true })
  const run = (env) =>
    spawnSync(process.execPath, [path.join(root, 'scripts', 'network-seed.cjs'), 'production'], { env: { PATH: process.env.PATH, ...env }, encoding: 'utf8' })

  const failed = run({})
  assert.strictEqual(failed.status, 1)
  assert.match(failed.stderr, /PRODUCTION_IDENTITY_STORE_URL/)
  assert.strictEqual(JSON.parse(fs.readFileSync(path.join(root, 'cli', 'mainnet_seed.json'), 'utf8')).network, 'development', 'nothing written on failure')
  assert.strictEqual(fs.readFileSync(path.join(root, 'seeds', 'default-network.txt'), 'utf8'), 'development', 'default unchanged on failure')

  const ok = run(production)
  assert.strictEqual(ok.status, 0, ok.stderr)
  for (const file of ['cli/mainnet_seed.json', 'rust-executor/src/mainnet_seed.json']) {
    const seed = JSON.parse(fs.readFileSync(path.join(root, file), 'utf8'))
    assert.strictEqual(seed.network, 'production')
    assert.strictEqual(seed.identityStore.url, 'https://store.coasys.id')
  }
  assert.strictEqual(fs.readFileSync(path.join(root, 'seeds', 'default-network.txt'), 'utf8'), 'production')
  assert.deepStrictEqual(JSON.parse(fs.readFileSync(path.join(root, 'seeds', 'production.json'), 'utf8')).identityStore.keys, ['zProdKey', 'zNext'])
  assert.deepStrictEqual(JSON.parse(fs.readFileSync(path.join(root, 'seeds', 'staging.json'), 'utf8')), networkSeed('staging'), 'other seeds untouched')
  // The run twice: a sealed seed is sealed again to the same store.
  assert.strictEqual(run(production).status, 0)
})

test('the staging command seals both seed files of a copy as staging, and a production seed is refused', () => {
  const root = fs.mkdtempSync(path.join(os.tmpdir(), 'network-seed-staging-'))
  fs.mkdirSync(path.join(root, 'scripts'))
  fs.mkdirSync(path.join(root, 'rust-executor', 'src'), { recursive: true })
  fs.mkdirSync(path.join(root, 'cli'))
  fs.copyFileSync(path.join(__dirname, 'network-seed.cjs'), path.join(root, 'scripts', 'network-seed.cjs'))
  for (const file of SEED_FILES) fs.copyFileSync(file, path.join(root, path.relative(path.join(__dirname, '..'), file)))
  fs.cpSync(seedsDir, path.join(root, 'seeds'), { recursive: true })
  const run = (network, env = {}) =>
    spawnSync(process.execPath, [path.join(root, 'scripts', 'network-seed.cjs'), network], { env: { PATH: process.env.PATH, ...env }, encoding: 'utf8' })
  const networkIn = (file) => JSON.parse(fs.readFileSync(path.join(root, file), 'utf8')).network

  const ok = run('staging')
  assert.strictEqual(ok.status, 0, ok.stderr)
  for (const file of ['cli/mainnet_seed.json', 'rust-executor/src/mainnet_seed.json']) assert.strictEqual(networkIn(file), 'staging')
  assert.strictEqual(fs.readFileSync(path.join(root, 'seeds', 'default-network.txt'), 'utf8'), 'staging')
  assert.strictEqual(fs.readFileSync(path.join(root, 'cli', 'mainnet_seed.json'), 'utf8'), fs.readFileSync(path.join(root, 'rust-executor', 'src', 'mainnet_seed.json'), 'utf8'))

  assert.strictEqual(run('production', production).status, 0)
  const refused = run('staging')
  assert.strictEqual(refused.status, 1)
  assert.match(refused.stderr, /production seed/)
  assert.strictEqual(networkIn('cli/mainnet_seed.json'), 'production')
  assert.strictEqual(fs.readFileSync(path.join(root, 'seeds', 'default-network.txt'), 'utf8'), 'production')
})

test('the test runner packages its seed under the network of the release it downloads', () => {
  // test-runner downloads `releases/latest`: the newest release that is not a prerelease, which is
  // production's (staging releases are prereleases), and `init`s it with the packaged seed.
  const fixture = path.join(__dirname, '..', 'tests', 'js', 'bootstrapSeed.json')
  assert.strictEqual(networkOf(JSON.parse(fs.readFileSync(fixture, 'utf8'))), 'development', 'the source-built fixture stays development')
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'network-seed-runner-'))
  const copy = path.join(dir, 'bootstrapSeed.json')
  const run = (network) => spawnSync(process.execPath, [path.join(__dirname, 'network-seed.cjs'), 'name-network', network, fixture, copy], { encoding: 'utf8' })

  const ok = run('production')
  assert.strictEqual(ok.status, 0, ok.stderr)
  const packaged = JSON.parse(fs.readFileSync(copy, 'utf8'))
  assert.strictEqual(packaged.network, 'production')
  const { network: _a, ...restPackaged } = packaged
  const { network: _b, ...restFixture } = JSON.parse(fs.readFileSync(fixture, 'utf8'))
  assert.deepStrictEqual(restPackaged, restFixture, 'only the network differs')

  assert.strictEqual(run('nowhere').status, 1)
  // The prepublish step of the package is that command, for production.
  const pkg = JSON.parse(fs.readFileSync(path.join(__dirname, '..', 'test-runner', 'package.json'), 'utf8'))
  assert.match(pkg.scripts.prepublishOnly, /network-seed\.cjs name-network production \.\.\/tests\/js\/bootstrapSeed\.json \.\/bootstrapSeed\.json/)
})
