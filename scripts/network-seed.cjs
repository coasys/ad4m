#!/usr/bin/env node
// The network a build belongs to, fixed when it is built. Every ad4m and WE build is for exactly one
// network, development, staging or production, named by the `network` of the seed it compiles in
// (rust-executor/src/mainnet_seed.json, copied to cli/mainnet_seed.json). The committed seed is
// development's: a source build and every build nobody sealed is a development build, with its own
// data folder and custody keys, and the staging identity store. A staging release runs
//
//   node scripts/network-seed.cjs staging
//
// before it builds anything, which writes `"network": "staging"` into both seed files of that
// job's checkout. A production release (publish.yml) runs
//
//   node scripts/network-seed.cjs production
//
// which writes the production identity store and `"network": "production"` instead. The store comes from the repository variables
// PRODUCTION_IDENTITY_STORE_URL and PRODUCTION_IDENTITY_STORE_KEYS (comma-separated); the command
// fails, and so the release, when either is unset. There is no command that turns a production seed
// into a staging or development one: the executor refuses a seed of the other network (rust-executor
// runtime_service::Network), and a production executor refuses a store set by config or environment.
//
// Since the network seeds (seeds/<network>.json, all three compiled into every build), sealing also
// writes seeds/default-network.txt: the network a build uses when `init` is not given --network.
// The executor and CLI compile it in as the marker `ad4m-default-network:<network>` (DEFAULT_MARKER),
// which `check` looks for. A production seal also writes the production store keys into
// seeds/production.json. The legacy mainnet_seed.json files are still sealed for one release.
//
//   node scripts/network-seed.cjs development|staging|production   seal the default network, the legacy
//                                                       seed files and (production) the production seed
//   node scripts/network-seed.cjs name-network <network> <seed file> <copy to write>
//                                                       write a copy of a seed file that names that
//                                                       network (a test fixture that a release executor
//                                                       reads: test-runner's packaged seed)
//   node scripts/network-seed.cjs check <binary> <development|staging|production>
//                                                       fail unless the built executor (or any
//                                                       file) compiles in that network's seed

const fs = require('node:fs')
const path = require('node:path')

const ROOT = path.join(__dirname, '..')
const SEED_FILES = [
  path.join(ROOT, 'rust-executor', 'src', 'mainnet_seed.json'),
  path.join(ROOT, 'cli', 'mainnet_seed.json'),
]
const SEEDS_DIR = path.join(ROOT, 'seeds')
const DEFAULT_FILE = path.join(SEEDS_DIR, 'default-network.txt')
/** The text a build compiles in to name its default network; `check` looks for it. */
const DEFAULT_MARKER = 'ad4m-default-network:'
const NETWORKS = ['development', 'staging', 'production']
const NETWORKS_TEXT = 'development, staging or production'
/** The staging identity store, which a production seed must never name. */
const STAGING_STORE_URL = 'https://store.ad4m.dev'
const STAGING_STORE_ORIGIN = new URL(STAGING_STORE_URL).origin
const PRODUCTION_VARIABLES = 'PRODUCTION_IDENTITY_STORE_URL and PRODUCTION_IDENTITY_STORE_KEYS'

/** The network a seed belongs to: its `network`, staging when it has none (a seed from before the field). */
function networkOf(seed) {
  const network = seed.network ?? 'staging'
  if (!NETWORKS.includes(network)) {
    throw new Error(`the seed's network is ${JSON.stringify(network)}: it is ${NETWORKS_TEXT}`)
  }
  return network
}

/** Whether `url` names the staging store, in any spelling of its scheme, host case or default port. */
function isStagingStore(url) {
  try {
    return new URL(url).origin === STAGING_STORE_ORIGIN
  } catch {
    return false
  }
}

/** Whether `url` parses whole as an https URL. */
function isHttpsUrl(url) {
  try {
    return new URL(url).protocol === 'https:'
  } catch {
    return false
  }
}

/** `{ url, keys }` of the production store from the environment; throws naming what is missing. */
function productionStore(env, stagingKeys) {
  const url = (env.PRODUCTION_IDENTITY_STORE_URL || '').trim()
  const keys = (env.PRODUCTION_IDENTITY_STORE_KEYS || '')
    .split(',')
    .map((key) => key.trim())
    .filter(Boolean)
  if (!url || keys.length === 0) {
    throw new Error(
      `a production build needs the production identity store, and ${PRODUCTION_VARIABLES} are not both set: ` +
        'set them as variables of the repository (Settings > Secrets and variables > Actions > Variables)',
    )
  }
  if (!isHttpsUrl(url)) throw new Error(`the production identity store URL ${url} is not an https URL`)
  if (isStagingStore(url)) {
    throw new Error('the production identity store URL is the staging store: a production build cannot use it')
  }
  const shared = keys.filter((key) => stagingKeys.includes(key))
  if (shared.length > 0) {
    throw new Error(`the production identity store keys include a staging key (${shared[0]}): a production build cannot trust it`)
  }
  return { url: url.replace(/\/+$/, ''), keys }
}

/**
 * The seed sealed for `network`. Development and staging keep the committed seed's identity store and
 * take nothing from the environment; they only name the network. Production replaces the identity
 * store with the production one.
 */
function sealSeed(seed, network, env) {
  if (!NETWORKS.includes(network)) throw new Error(`the network is ${JSON.stringify(network)}: it is ${NETWORKS_TEXT}`)
  if (network !== 'production') {
    if (networkOf(seed) === 'production') throw new Error(`the seed is a production seed, and is not turned into a ${network} one`)
    const { network: _was, ...rest } = seed
    return { ...rest, network }
  }
  if (networkOf(seed) === 'production') {
    // Sealed once already: only the same store again. The staging keys are gone from it, so a
    // different store cannot be checked against them.
    const again = productionStore(env, [])
    const had = seed.identityStore
    if (had?.url !== again.url || JSON.stringify(had?.keys) !== JSON.stringify(again.keys)) {
      throw new Error('the seed is sealed to a production store already, and is not sealed to another one')
    }
    return seed
  }
  const { network: _was, ...rest } = seed
  // The staging keys come from the committed seed, which a production build starts from.
  const stagingKeys = seed.identityStore?.keys ?? []
  return { ...rest, identityStore: productionStore(env, stagingKeys), network: 'production' }
}

/** What a seed file holds, as text: how the committed files are written (no final newline). */
function seedText(seed) {
  return JSON.stringify(seed, null, 2)
}

/** The network named by the text of seeds/default-network.txt. */
function parseDefault(text) {
  const network = String(text).trim()
  if (!NETWORKS.includes(network)) throw new Error(`seeds/default-network.txt names ${JSON.stringify(network)}: it is ${NETWORKS_TEXT}`)
  return network
}

/**
 * The network seed of `network` sealed for it: the production seed gets the production store from the
 * environment (checked against the staging seed's keys); the others are returned unchanged.
 */
function sealNetworkSeed(seed, network, env, stagingKeys) {
  if (seed.network !== network) throw new Error(`seeds/${network}.json names the network ${JSON.stringify(seed.network)}`)
  if (network !== 'production') return seed
  const store = productionStore(env, stagingKeys)
  if (store.url !== seed.identityStore?.url) {
    throw new Error(`the production identity store ${store.url} is not the one networks.json names (${seed.identityStore?.url})`)
  }
  return { ...seed, identityStore: store }
}

/**
 * Fails unless `bytes` (a built executor or CLI) has `network` as its default: the marker
 * `ad4m-default-network:<network>` and no other network's marker, and that network's seed (its store
 * URL and keys). Every build holds all three seeds, so the other seeds' URLs are not looked at.
 */
function checkBuilt(bytes, seed, network) {
  const store = seed.identityStore
  const missing = []
  if (networkOf(seed) !== network) missing.push(`the seed is ${networkOf(seed)}, not ${network}`)
  const has = (text) => bytes.includes(Buffer.from(text))
  const markers = NETWORKS.filter((n) => new RegExp(`${DEFAULT_MARKER}${n}(?![a-z])`).test(bytes.toString('latin1')))
  if (!markers.includes(network)) missing.push(`the default marker ${DEFAULT_MARKER}${network}`)
  const others = markers.filter((n) => n !== network)
  if (others.length > 0) missing.push(`no other default marker, but it has ${others.map((n) => DEFAULT_MARKER + n).join(', ')}`)
  if (!has(`"network": "${network}"`)) missing.push(`the ${network} seed ("network": "${network}")`)
  if (!has(store.url)) missing.push(`the identity store ${store.url}`)
  if (network === 'production' && store.keys.length === 0) missing.push('production store keys in the seed (it is not sealed)')
  for (const key of store.keys) if (!has(key)) missing.push(`the store key ${key}`)
  if (network === 'production' && !isHttpsUrl(store.url)) missing.push(`an https identity store URL (${store.url} is not one)`)
  if (missing.length > 0) throw new Error(`the build is not a ${network} build: it lacks ${missing.join('; ')}`)
}

module.exports = {
  SEED_FILES,
  SEEDS_DIR,
  DEFAULT_FILE,
  DEFAULT_MARKER,
  NETWORKS,
  STAGING_STORE_URL,
  networkOf,
  sealSeed,
  sealNetworkSeed,
  parseDefault,
  seedText,
  checkBuilt,
}

if (require.main === module) {
  try {
    const [command, ...rest] = process.argv.slice(2)
    if (command === 'check') {
      const [binary, network] = rest
      if (!binary || !NETWORKS.includes(network)) throw new Error('usage: network-seed.cjs check <binary> <development|staging|production>')
      const seed = JSON.parse(fs.readFileSync(path.join(SEEDS_DIR, `${network}.json`), 'utf8'))
      checkBuilt(fs.readFileSync(binary), seed, network)
      console.log(`network-seed: ${binary} is a ${network} build (store ${seed.identityStore.url})`)
    } else if (command === 'name-network') {
      const [network, from, to] = rest
      if (!NETWORKS.includes(network) || !from || !to) {
        throw new Error('usage: network-seed.cjs name-network <development|staging|production> <seed file> <copy to write>')
      }
      fs.writeFileSync(to, JSON.stringify({ ...JSON.parse(fs.readFileSync(from, 'utf8')), network }))
      console.log(`network-seed: ${to} is ${network}'s`)
    } else if (NETWORKS.includes(command)) {
      // Everything is computed before anything is written, so a refusal leaves the checkout as it was.
      const legacy = SEED_FILES.map((file) => [file, seedText(sealSeed(JSON.parse(fs.readFileSync(file, 'utf8')), command, process.env))])
      const own = path.join(SEEDS_DIR, `${command}.json`)
      const stagingKeys = JSON.parse(fs.readFileSync(path.join(SEEDS_DIR, 'staging.json'), 'utf8')).identityStore?.keys ?? []
      const sealed = sealNetworkSeed(JSON.parse(fs.readFileSync(own, 'utf8')), command, process.env, stagingKeys)
      if (fs.existsSync(DEFAULT_FILE) && parseDefault(fs.readFileSync(DEFAULT_FILE, 'utf8')) === 'production' && command !== 'production') {
        throw new Error(`the default network is production already, and is not turned into ${command}`)
      }
      for (const [file, text] of legacy) fs.writeFileSync(file, text)
      fs.writeFileSync(own, seedText(sealed))
      fs.writeFileSync(DEFAULT_FILE, command)
      console.log(`network-seed: the default network is ${command} (seeds/default-network.txt, ${SEED_FILES.length} legacy seed files)`)
    } else {
      throw new Error('usage: network-seed.cjs <development|staging|production> | check <binary> <development|staging|production> | name-network <network> <seed file> <copy>')
    }
  } catch (error) {
    console.error(`network-seed: ${error.message}`)
    process.exit(1)
  }
}
