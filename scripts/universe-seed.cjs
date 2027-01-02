#!/usr/bin/env node
// The universe a build belongs to, fixed when it is built. Every ad4m and app build is for exactly one
// universe, development, staging or production. The seeds of all three universes live in
// seeds/<universe>.json and are all compiled into every build; seeds/default-universe.txt names the
// one a build uses when `init` is not given --universe, and is what a release seals. The committed
// default is development: a source build and every build nobody sealed is a development build, with
// its own data folder and custody keys. A staging release runs
//
//   node scripts/universe-seed.cjs staging
//
// before it builds anything, which writes `staging` into seeds/default-universe.txt of that job's
// checkout. A production release (release.yml on main) runs
//
//   node scripts/universe-seed.cjs production
//
// which also writes the production identity store into seeds/production.json. The store comes from
// the repository variables PRODUCTION_IDENTITY_STORE_URL and PRODUCTION_IDENTITY_STORE_KEYS
// (comma-separated); the command fails, and so the release, when either is unset. There is no
// command that turns a production seed or default into a staging or development one: the executor
// refuses a seed of the other universe (rust-executor runtime_service::Universe), and a production
// executor refuses a store set by config or environment.
//
// The executor and CLI compile default-universe.txt in as the marker
// `ad4m-default-universe:<universe>` (DEFAULT_MARKER), which `check` looks for.
//
//   node scripts/universe-seed.cjs development|staging|production   seal the default universe and
//                                                       (production) the production seed
//   node scripts/universe-seed.cjs check <binary> <development|staging|production>
//                                                       fail unless the built executor (or any
//                                                       file) compiles in that universe's seed

const fs = require('node:fs')
const path = require('node:path')

const ROOT = path.join(__dirname, '..')
const SEEDS_DIR = path.join(ROOT, 'seeds')
const DEFAULT_FILE = path.join(SEEDS_DIR, 'default-universe.txt')
/** The text a build compiles in to name its default universe; `check` looks for it. */
const DEFAULT_MARKER = 'ad4m-default-universe:'
const UNIVERSES = ['development', 'staging', 'production']
const UNIVERSES_TEXT = 'development, staging or production'
/** The staging identity store, which a production seed must never name. */
const STAGING_STORE_URL = 'https://store-staging.coasys.app'
/**
 * The staging store before the move to `store-staging`, and its key. It still serves staging spaces
 * made before the move, so a production seed must not name or trust it either.
 */
const OLD_STAGING_STORE_URL = 'https://store.ad4m.dev'
const OLD_STAGING_STORE_KEYS = ['z6MkhPbF9K34GSKpCo9n7XVdAoCctP2Kw7SNJeRWLx7bu9Fj']
const STAGING_STORE_ORIGINS = [STAGING_STORE_URL, OLD_STAGING_STORE_URL].map((url) => new URL(url).origin)
const PRODUCTION_VARIABLES = 'PRODUCTION_IDENTITY_STORE_URL and PRODUCTION_IDENTITY_STORE_KEYS'

/** The universe a seed belongs to: its required `network` key (the key the seed has always had in every data folder). */
function universeOf(seed) {
  const universe = seed.network
  if (!UNIVERSES.includes(universe)) {
    throw new Error(`the seed's universe is ${JSON.stringify(universe)}: it is ${UNIVERSES_TEXT}`)
  }
  return universe
}

/** Whether `url` names a staging store, in any spelling of its scheme, host case or default port. */
function isStagingStore(url) {
  try {
    return STAGING_STORE_ORIGINS.includes(new URL(url).origin)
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
  const shared = keys.filter((key) => stagingKeys.includes(key) || OLD_STAGING_STORE_KEYS.includes(key))
  if (shared.length > 0) {
    throw new Error(`the production identity store keys include a staging key (${shared[0]}): a production build cannot trust it`)
  }
  return { url: url.replace(/\/+$/, ''), keys }
}

/** What a seed file holds, as text: how the committed files are written (no final newline). */
function seedText(seed) {
  return JSON.stringify(seed, null, 2)
}

/** The universe named by the text of seeds/default-universe.txt. */
function parseDefault(text) {
  const universe = String(text).trim()
  if (!UNIVERSES.includes(universe)) throw new Error(`seeds/default-universe.txt names ${JSON.stringify(universe)}: it is ${UNIVERSES_TEXT}`)
  return universe
}

/**
 * The universe seed of `universe` sealed for it: the production seed gets the production store from the
 * environment (checked against the staging seed's keys); the others are returned unchanged.
 */
function sealUniverseSeed(seed, universe, env, stagingKeys) {
  if (seed.network !== universe) throw new Error(`seeds/${universe}.json names the universe ${JSON.stringify(seed.network)}`)
  if (universe !== 'production') return seed
  const store = productionStore(env, stagingKeys)
  if (store.url !== seed.identityStore?.url) {
    throw new Error(`the production identity store ${store.url} is not the one universes.json names (${seed.identityStore?.url})`)
  }
  return { ...seed, identityStore: store }
}

/**
 * Fails unless `bytes` (a built executor or CLI) has `universe` as its default: the marker
 * `ad4m-default-universe:<universe>` and no other universe's marker, and that universe's seed (its store
 * URL and keys). Every build holds all three seeds, so the other seeds' URLs are not looked at.
 */
function checkBuilt(bytes, seed, universe) {
  const store = seed.identityStore
  const missing = []
  if (universeOf(seed) !== universe) missing.push(`the seed is ${universeOf(seed)}, not ${universe}`)
  const has = (text) => bytes.includes(Buffer.from(text))
  const markers = UNIVERSES.filter((n) => new RegExp(`${DEFAULT_MARKER}${n}(?![a-z])`).test(bytes.toString('latin1')))
  if (!markers.includes(universe)) missing.push(`the default marker ${DEFAULT_MARKER}${universe}`)
  const others = markers.filter((n) => n !== universe)
  if (others.length > 0) missing.push(`no other default marker, but it has ${others.map((n) => DEFAULT_MARKER + n).join(', ')}`)
  if (!has(`"network": "${universe}"`)) missing.push(`the ${universe} seed ("network": "${universe}")`)
  if (!has(store.url)) missing.push(`the identity store ${store.url}`)
  if (universe === 'production' && store.keys.length === 0) missing.push('production store keys in the seed (it is not sealed)')
  for (const key of store.keys) if (!has(key)) missing.push(`the store key ${key}`)
  if (universe === 'production' && !isHttpsUrl(store.url)) missing.push(`an https identity store URL (${store.url} is not one)`)
  if (missing.length > 0) throw new Error(`the build is not a ${universe} build: it lacks ${missing.join('; ')}`)
}

module.exports = {
  SEEDS_DIR,
  DEFAULT_FILE,
  DEFAULT_MARKER,
  UNIVERSES,
  STAGING_STORE_URL,
  universeOf,
  sealUniverseSeed,
  parseDefault,
  seedText,
  checkBuilt,
}

if (require.main === module) {
  try {
    const [command, ...rest] = process.argv.slice(2)
    if (command === 'check') {
      const [binary, universe] = rest
      if (!binary || !UNIVERSES.includes(universe)) throw new Error('usage: universe-seed.cjs check <binary> <development|staging|production>')
      const seed = JSON.parse(fs.readFileSync(path.join(SEEDS_DIR, `${universe}.json`), 'utf8'))
      checkBuilt(fs.readFileSync(binary), seed, universe)
      console.log(`universe-seed: ${binary} is a ${universe} build (store ${seed.identityStore.url})`)
    } else if (UNIVERSES.includes(command)) {
      // Everything is computed before anything is written, so a refusal leaves the checkout as it was.
      const own = path.join(SEEDS_DIR, `${command}.json`)
      const stagingKeys = JSON.parse(fs.readFileSync(path.join(SEEDS_DIR, 'staging.json'), 'utf8')).identityStore?.keys ?? []
      const sealed = sealUniverseSeed(JSON.parse(fs.readFileSync(own, 'utf8')), command, process.env, stagingKeys)
      if (fs.existsSync(DEFAULT_FILE) && parseDefault(fs.readFileSync(DEFAULT_FILE, 'utf8')) === 'production' && command !== 'production') {
        throw new Error(`the default universe is production already, and is not turned into ${command}`)
      }
      fs.writeFileSync(own, seedText(sealed))
      fs.writeFileSync(DEFAULT_FILE, command)
      console.log(`universe-seed: the default universe is ${command} (seeds/default-universe.txt, seeds/${command}.json)`)
    } else {
      throw new Error('usage: universe-seed.cjs <development|staging|production> | check <binary> <development|staging|production>')
    }
  } catch (error) {
    console.error(`universe-seed: ${error.message}`)
    process.exit(1)
  }
}
