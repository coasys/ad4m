// Refuses the deploy of a universe whose gateway would refuse every write: the `STORE_KEYS` of its
// `[env.<universe>]` in wrangler.toml is empty. It reads the file with wrangler's own config
// reader, so it sees what `wrangler deploy --env <universe>` deploys.
//
//   node scripts/require-store-keys.mjs <universe> [wrangler.toml]
import path from 'node:path'
import { fileURLToPath } from 'node:url'
import { unstable_readConfig } from 'wrangler'

const DEFAULT_CONFIG = path.join(path.dirname(fileURLToPath(import.meta.url)), '..', 'wrangler.toml')

/** The multikeys in `STORE_KEYS` (comma-separated) of `[env.<universe>]`; [] when it has none. */
export function storeKeys(universe, config = DEFAULT_CONFIG) {
  const keys = unstable_readConfig({ config, env: universe }).vars?.STORE_KEYS
  return typeof keys === 'string' ? keys.split(',').map((key) => key.trim()).filter(Boolean) : []
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const [universe, config = DEFAULT_CONFIG] = process.argv.slice(2)
  if (!universe) {
    console.error('usage: node scripts/require-store-keys.mjs <universe> [wrangler.toml]')
    process.exit(2)
  }
  const keys = storeKeys(universe, config)
  if (keys.length === 0) {
    console.log(
      `::error::[env.${universe}] of ${config} has no STORE_KEYS, so its gateway would refuse every write. ` +
        `Set STORE_KEYS to the identityStore.keys of ${universe} in universes.json before it deploys.`,
    )
    process.exit(1)
  }
  console.log(`${universe}: ${keys.length} store key(s): ${keys.join(', ')}`)
}
