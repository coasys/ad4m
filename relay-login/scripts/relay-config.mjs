// The relay settings of a universe, as `wrangler deploy --env <universe>` deploys them, read with
// wrangler's own config reader. Refuses (exit 1, a GitHub `::error::` line) a universe whose relay
// login would answer nothing useful: no STORE_KEYS (every pass refused), no TURN_URLS (`no-relay`),
// or TURN_URLS that do not name one relay host with one `turns:` URL. Otherwise prints, for
// $GITHUB_OUTPUT, the relay's host and the port of its `turns:` URL: the Relay workflow checks
// TLS and a login there after it deploys coturn.
//
//   node scripts/relay-config.mjs <universe> [wrangler.toml]
import path from 'node:path'
import { fileURLToPath } from 'node:url'
import { unstable_readConfig } from 'wrangler'

const DEFAULT_CONFIG = path.join(path.dirname(fileURLToPath(import.meta.url)), '..', 'wrangler.toml')

const list = (value) =>
  typeof value === 'string' ? value.split(',').map((item) => item.trim()).filter(Boolean) : []

/** One TURN URL (RFC 7065): `turn:` or `turns:`, a host name, an optional port, an optional transport. */
const TURN_URL = /^(turns?):([a-z0-9]([a-z0-9-]*[a-z0-9])?(\.[a-z0-9]([a-z0-9-]*[a-z0-9])?)+)(:([0-9]{1,5}))?(\?transport=(udp|tcp))?$/

/**
 * The relay of `[env.<universe>]`: `{ host, tlsPort, urls, storeKeys }`. Throws an Error whose
 * message says what to fix.
 */
export function relayConfig(universe, config = DEFAULT_CONFIG) {
  const { vars = {} } = unstable_readConfig({ config, env: universe })
  const where = `[env.${universe}] of ${config}`
  const storeKeys = list(vars.STORE_KEYS)
  if (storeKeys.length === 0) {
    throw new Error(`${where} has no STORE_KEYS, so its relay login would refuse every pass. ` +
      `Set STORE_KEYS to the identityStore.keys of ${universe} in universes.json.`)
  }
  const urls = list(vars.TURN_URLS)
  if (urls.length === 0) {
    throw new Error(`${where} has no TURN_URLS, so its relay login would answer no-relay. ` +
      'Set TURN_URLS to the turn: and turns: URLs of its relay.')
  }
  const parsed = urls.map((url) => {
    const match = TURN_URL.exec(url)
    // A name, not an address: the TLS check needs a certificate name, and a top-level label
    // starts with a letter.
    if (!match || !/\.[a-z][a-z0-9-]*$/.test(match[2])) {
      throw new Error(`${where}: '${url}' is not a turn: or turns: URL with a host name`)
    }
    const [, scheme, host] = match
    const port = Number(match[7] ?? (scheme === 'turns' ? 5349 : 3478))
    if (port < 1 || port > 65535) throw new Error(`${where}: '${url}' has no valid port`)
    return { scheme, host, port }
  })
  const hosts = [...new Set(parsed.map(({ host }) => host))]
  if (hosts.length !== 1) throw new Error(`${where}: TURN_URLS name ${hosts.length} hosts (${hosts.join(', ')}); a universe runs one relay`)
  const tls = parsed.filter(({ scheme }) => scheme === 'turns')
  if (tls.length !== 1) throw new Error(`${where}: TURN_URLS must hold one turns: URL, not ${tls.length}`)
  return { host: hosts[0], tlsPort: tls[0].port, urls, storeKeys }
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const [universe, config = DEFAULT_CONFIG] = process.argv.slice(2)
  if (!universe) {
    console.error('usage: node scripts/relay-config.mjs <universe> [wrangler.toml]')
    process.exit(2)
  }
  try {
    const { host, tlsPort } = relayConfig(universe, config)
    console.log(`host=${host}`)
    console.log(`tls-port=${tlsPort}`)
  } catch (error) {
    console.log(`::error::${error.message}`)
    process.exit(1)
  }
}
