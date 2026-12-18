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
//   node scripts/network-seed.cjs development|staging|production   seal both seed files for that network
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

/**
 * Fails unless `bytes` (a built executor) compiles in the seed of `network`: that seed's store URL and
 * keys, and for production its `"network": "production"` and no mention of the staging store.
 */
function checkBuilt(bytes, seed, network) {
  const store = seed.identityStore
  const missing = []
  if (networkOf(seed) !== network) missing.push(`the seed is ${networkOf(seed)}, not ${network}`)
  const has = (text) => bytes.includes(Buffer.from(text))
  if (!has(`"network": "${network}"`)) missing.push(`"network": "${network}"`)
  if (!has(store.url)) missing.push(`the identity store ${store.url}`)
  for (const key of store.keys) if (!has(key)) missing.push(`the store key ${key}`)
  if (network === 'production') {
    if (!isHttpsUrl(store.url)) missing.push(`an https identity store URL (${store.url} is not one)`)
    // Every URL in the build, judged by the rule sealing uses: the staging origin in any spelling,
    // and not another port or a longer host name.
    const urls = bytes.toString('latin1').match(/https?:\/\/[a-z0-9.-]+(?::\d+)?/gi) ?? []
    if (urls.some(isStagingStore)) missing.push(`no mention of the staging store ${STAGING_STORE_URL}, which it has`)
  } else if (has('"network": "production"')) {
    missing.push('no production seed, which it has')
  }
  if (missing.length > 0) throw new Error(`the build is not a ${network} build: it lacks ${missing.join('; ')}`)
}

module.exports = { SEED_FILES, NETWORKS, STAGING_STORE_URL, networkOf, sealSeed, seedText, checkBuilt }

if (require.main === module) {
  try {
    const [command, ...rest] = process.argv.slice(2)
    if (command === 'check') {
      const [binary, network] = rest
      if (!binary || !NETWORKS.includes(network)) throw new Error('usage: network-seed.cjs check <binary> <development|staging|production>')
      const seed = JSON.parse(fs.readFileSync(SEED_FILES[0], 'utf8'))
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
      for (const file of SEED_FILES) {
        const sealed = sealSeed(JSON.parse(fs.readFileSync(file, 'utf8')), command, process.env)
        fs.writeFileSync(file, seedText(sealed))
      }
      console.log(`network-seed: ${SEED_FILES.length} seed files are ${command}'s`)
    } else {
      throw new Error('usage: network-seed.cjs <development|staging|production> | check <binary> <development|staging|production> | name-network <network> <seed file> <copy>')
    }
  } catch (error) {
    console.error(`network-seed: ${error.message}`)
    process.exit(1)
  }
}
