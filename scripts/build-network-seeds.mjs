#!/usr/bin/env node
// Writes seeds/<network>.json for one or every network from two sources:
//   - networks.json: the public endpoints of the network (identity store, Holochain bootstrap and
//     relay, hosting index, link server, bootstrap store gateway, Unyt trusted signers, web app);
//   - a language seed: the language hashes and the language-language bundle. Default, the
//     network's own seed (seeds/<network>.json), so each network keeps its own languages; with
//     --languages, the file `ad4m-executor dev generate-bootstrap` wrote for that network.
// Each network's languages are built for that network (AD4M_NETWORK, see
// bootstrap-languages/network-defines.mjs) and published by the bootstrap-publish workflow on
// that network's branch: dev -> development, staging -> staging, main -> production.
// Every executor and CLI build compiles in all three seeds; seeds/default-network.txt names the one
// a build uses when `init` is not given --network (scripts/network-seed.cjs writes it).
//
//   node scripts/build-network-seeds.mjs [development|staging|production|all] [--languages <seed>] [--check]
//   node scripts/build-network-seeds.mjs network-of <dev|staging|main>   (prints the branch's network)
//
// --check writes nothing and fails when a committed seed differs from what would be written.
// Nothing here commits.

import fs from 'node:fs'
import path from 'node:path'
import { fileURLToPath } from 'node:url'

const ROOT = path.join(path.dirname(fileURLToPath(import.meta.url)), '..')
export const NETWORKS = ['development', 'staging', 'production']
export const SEEDS_DIR = path.join(ROOT, 'seeds')
export const NETWORKS_FILE = path.join(ROOT, 'networks.json')
/** The fields a seed takes from the language seed, in the order they are written. */
export const LANGUAGE_FIELDS = [
  'trustedAgents',
  'knownLinkLanguages',
  'directMessageLanguage',
  'agentLanguage',
  'perspectiveLanguage',
  'neighbourhoodLanguage',
  'languageLanguageBundle',
]
/** The fields a seed takes from networks.json, in the order they are written. */
export const PROFILE_FIELDS = [
  'identityStore',
  'holochainBootstrap',
  'holochainRelay',
  'hostingIndex',
  'linkServer',
  'bootstrapStoreGateway',
  'unytTrustedSigners',
  'webApp',
]
const URL_FIELDS = ['holochainBootstrap', 'holochainRelay', 'hostingIndex', 'linkServer', 'bootstrapStoreGateway', 'webApp']

export const seedPath = (network, dir = SEEDS_DIR) => path.join(dir, `${network}.json`)

/** The branch whose merges rebuild and publish each network's languages. */
export const NETWORK_BRANCHES = { dev: 'development', staging: 'staging', main: 'production' }

/** The network a push to `branch` publishes for; throws for any other branch. */
export function networkOfBranch(branch) {
  const network = Object.hasOwn(NETWORK_BRANCHES, branch) ? NETWORK_BRANCHES[branch] : undefined
  if (!network) throw new Error(`no network is published from branch ${JSON.stringify(branch)}: ${Object.keys(NETWORK_BRANCHES).join(', ')}`)
  return network
}

/** Throws unless `profile` has every field, each URL parses, and application services are https. */
export function checkProfile(network, profile) {
  for (const field of PROFILE_FIELDS) {
    if (profile?.[field] === undefined) throw new Error(`networks.json: ${network} has no ${field}`)
  }
  for (const field of [...URL_FIELDS, 'identityStore']) {
    const value = field === 'identityStore' ? profile.identityStore.url : profile[field]
    let url
    try {
      url = new URL(value)
    } catch {
      throw new Error(`networks.json: ${network}.${field} is not a URL: ${JSON.stringify(value)}`)
    }
    // Holochain bootstrap/relay is the reviewed plain-http rendezvous; every other service is https.
    const httpAllowed = field === 'holochainBootstrap' || field === 'holochainRelay'
    if (!httpAllowed && url.protocol !== 'https:') throw new Error(`networks.json: ${network}.${field} is not https: ${value}`)
  }
  if (!Array.isArray(profile.identityStore.keys)) throw new Error(`networks.json: ${network}.identityStore.keys is not a list`)
  if (!Array.isArray(profile.unytTrustedSigners) || profile.unytTrustedSigners.length === 0) {
    throw new Error(`networks.json: ${network}.unytTrustedSigners is not a non-empty list`)
  }
}

/** The seed of `network`: the language fields of `languages`, then `network`, then its profile. */
export function buildSeed(network, profile, languages) {
  if (!NETWORKS.includes(network)) throw new Error(`the network is ${JSON.stringify(network)}: it is ${NETWORKS.join(', ')}`)
  checkProfile(network, profile)
  const seed = {}
  for (const field of LANGUAGE_FIELDS) {
    if (languages[field] === undefined) throw new Error(`the language seed has no ${field}`)
    seed[field] = languages[field]
  }
  seed.network = network
  for (const field of PROFILE_FIELDS) seed[field] = profile[field]
  return seed
}

/** How a seed file is written: two-space JSON and no final newline, like the committed seeds. */
export const seedText = (seed) => JSON.stringify(seed, null, 2)

/**
 * Writes (or with `check`, compares) the seeds of `networks`; returns the names that differ.
 * `languages` is one language seed for every network; without it each network keeps the
 * languages of its own seed file in `dir`.
 */
export function buildSeeds({ networks = NETWORKS, manifest, languages, dir = SEEDS_DIR, check = false }) {
  const differ = []
  for (const network of networks) {
    const own = languages ?? JSON.parse(fs.readFileSync(seedPath(network, dir), 'utf8'))
    const text = seedText(buildSeed(network, manifest.networks?.[network], own))
    const file = seedPath(network, dir)
    const had = fs.existsSync(file) ? fs.readFileSync(file, 'utf8') : null
    if (had === text) continue
    differ.push(network)
    if (!check) fs.writeFileSync(file, text)
  }
  return differ
}

if (process.argv[1] && path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  try {
    const args = process.argv.slice(2)
    const check = args.includes('--check')
    const at = args.indexOf('--languages')
    const languageFile = at >= 0 ? args[at + 1] : null
    if (at >= 0 && !languageFile) throw new Error('--languages needs a seed file')
    const positional = args.filter((a, i) => !a.startsWith('--') && (at < 0 || i !== at + 1))
    if (positional[0] === 'network-of') {
      console.log(networkOfBranch(positional[1]))
      process.exit(0)
    }
    const which = positional[0] ?? 'all'
    if (which !== 'all' && !NETWORKS.includes(which)) {
      throw new Error('usage: build-network-seeds.mjs [development|staging|production|all] [--languages <seed>] [--check]')
    }
    const differ = buildSeeds({
      networks: which === 'all' ? NETWORKS : [which],
      manifest: JSON.parse(fs.readFileSync(NETWORKS_FILE, 'utf8')),
      languages: languageFile ? JSON.parse(fs.readFileSync(languageFile, 'utf8')) : undefined,
      check,
    })
    if (check && differ.length > 0) throw new Error(`seeds out of date: ${differ.join(', ')} (run node scripts/build-network-seeds.mjs)`)
    console.log(check ? 'build-network-seeds: seeds are up to date' : `build-network-seeds: wrote ${differ.length ? differ.join(', ') : 'nothing (up to date)'}`)
  } catch (error) {
    console.error(`build-network-seeds: ${error.message}`)
    process.exit(1)
  }
}
