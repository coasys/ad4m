#!/usr/bin/env node
// The identity store a phone build speaks to before it has joined one, for scripts/build-we.sh.
// The executor of a release compiles in seeds/default-universe.txt's seed, so the Android app of
// that release takes its `identityStore` too, and the universe of that seed (scripts/universe-seed.cjs).
// AD4M_IDENTITY_STORE_URL and AD4M_IDENTITY_STORE_KEYS (comma-separated), when set, override the
// store of a development or staging build for local work; a URL without keys is refused, so the seed's keys never
// pair with another store. A production build refuses them, as the production executor does, so no
// environment can point a release at another store. A phone app without a URL or a key refuses
// every signed identity operation, so neither may be empty.
//
//   node scripts/we-store-config.cjs            prints the URL, then the comma-separated keys
//   node scripts/we-store-config.cjs --universe  prints the universe of the seed: development, staging or production

const fs = require('node:fs')
const path = require('node:path')

const { universeOf } = require('./universe-seed.cjs')

const SEEDS = path.join(__dirname, '..', 'seeds')
const SEED = path.join(
  SEEDS,
  `${fs.readFileSync(path.join(SEEDS, 'default-universe.txt'), 'utf8').trim()}.json`,
)

/** `{ url, keys }` as the apps take them: `keys` is one comma-separated string. */
function storeConfig(seed, env) {
  if (universeOf(seed) === 'production' && (env.AD4M_IDENTITY_STORE_URL || env.AD4M_IDENTITY_STORE_KEYS)) {
    throw new Error(
      'the seed is a production seed, which takes its identity store from the seed only: unset AD4M_IDENTITY_STORE_URL and AD4M_IDENTITY_STORE_KEYS',
    )
  }
  if (env.AD4M_IDENTITY_STORE_URL && !env.AD4M_IDENTITY_STORE_KEYS) {
    throw new Error('AD4M_IDENTITY_STORE_URL is set: set AD4M_IDENTITY_STORE_KEYS to the keys of that store')
  }
  const url = (env.AD4M_IDENTITY_STORE_URL || seed.identityStore?.url || '').trim()
  const listed = env.AD4M_IDENTITY_STORE_KEYS ? env.AD4M_IDENTITY_STORE_KEYS.split(',') : (seed.identityStore?.keys ?? [])
  const keys = listed.map((key) => key.trim()).filter(Boolean)
  if (!url) {
    throw new Error('no identity store URL: set identityStore.url in the seed, or AD4M_IDENTITY_STORE_URL')
  }
  if (keys.length === 0) {
    throw new Error('no identity store keys: set identityStore.keys in the seed, or AD4M_IDENTITY_STORE_KEYS')
  }
  return { url, keys: keys.join(',') }
}

module.exports = { SEED, storeConfig }

if (require.main === module) {
  try {
    const seed = JSON.parse(fs.readFileSync(SEED, 'utf8'))
    if (process.argv.includes('--universe')) {
      console.log(universeOf(seed))
    } else {
      const { url, keys } = storeConfig(seed, process.env)
      console.log(`${url}\n${keys}`)
    }
  } catch (error) {
    console.error(`we-store-config: ${error.message}`)
    process.exit(1)
  }
}
