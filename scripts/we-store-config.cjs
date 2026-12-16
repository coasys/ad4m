#!/usr/bin/env node
// The identity store a phone build speaks to before it has joined one, for scripts/build-we.sh.
// The executor of a release compiles in rust-executor/src/mainnet_seed.json, so the Android app of
// that release takes its `identityStore` too. AD4M_IDENTITY_STORE_URL and AD4M_IDENTITY_STORE_KEYS
// (comma-separated), when set, override it for local work; a URL without keys is refused, so the
// seed's keys never pair with another store. A phone app without a URL or a key
// refuses every signed identity operation, so neither may be empty.
//
//   node scripts/we-store-config.cjs    prints the URL, then the comma-separated keys

const fs = require('node:fs')
const path = require('node:path')

const SEED = path.join(__dirname, '..', 'rust-executor', 'src', 'mainnet_seed.json')

/** `{ url, keys }` as the apps take them: `keys` is one comma-separated string. */
function storeConfig(seed, env) {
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
    const { url, keys } = storeConfig(JSON.parse(fs.readFileSync(SEED, 'utf8')), process.env)
    console.log(`${url}\n${keys}`)
  } catch (error) {
    console.error(`we-store-config: ${error.message}`)
    process.exit(1)
  }
}
