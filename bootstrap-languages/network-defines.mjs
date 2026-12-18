// The backend URLs a bootstrap language bundle is built with, from networks.json.
// Each bootstrap language's esbuild.ts passes networkDefines() to esbuild as `define`, so
// the bundle holds the link server and bootstrap-store gateway of ONE network; the source
// has no URL of its own. The network comes from AD4M_NETWORK (default: development).
// Plain ESM with node: imports, so Deno (esbuild.ts) and Node (tests) both load it.

import fs from 'node:fs'
import path from 'node:path'
import { fileURLToPath } from 'node:url'

export const NETWORKS = ['development', 'staging', 'production']
export const DEFAULT_NETWORK = 'development'
export const NETWORKS_FILE = path.join(path.dirname(fileURLToPath(import.meta.url)), '..', 'networks.json')

/** The esbuild `define` map for `network` of `manifest` (the parsed networks.json). */
export function languageDefines(network, manifest) {
  if (!NETWORKS.includes(network)) throw new Error(`AD4M_NETWORK is ${JSON.stringify(network)}: it is ${NETWORKS.join(', ')}`)
  const profile = manifest?.networks?.[network]
  const values = {
    __AD4M_LINK_SERVER__: profile?.linkServer,
    __AD4M_BOOTSTRAP_STORE_GATEWAY__: profile?.bootstrapStoreGateway,
  }
  const defines = {}
  for (const [name, value] of Object.entries(values)) {
    let url
    try {
      url = new URL(value)
    } catch {
      throw new Error(`networks.json: ${network} has no valid URL for ${name}: ${JSON.stringify(value)}`)
    }
    if (url.protocol !== 'https:') throw new Error(`networks.json: ${network} ${name} is not https: ${value}`)
    // No trailing slash: the languages append their own path or query.
    defines[name] = JSON.stringify(value.replace(/\/+$/, ''))
  }
  return defines
}

/** The defines for the network named in AD4M_NETWORK, read from the repository's networks.json. */
export function networkDefines(env = globalThis.Deno?.env.toObject() ?? globalThis.process?.env ?? {}) {
  const network = env.AD4M_NETWORK || DEFAULT_NETWORK
  const defines = languageDefines(network, JSON.parse(fs.readFileSync(NETWORKS_FILE, 'utf8')))
  console.log(`bootstrap language for network ${network}: ${JSON.stringify(defines)}`)
  return defines
}
