#!/usr/bin/env node
// Writes seeds/<network>.json for one or every network from two sources:
//   - networks.json: the public inputs of the network (identity store, Holochain bootstrap and
//     relay, hosting index, link server, bootstrap store gateway, Unyt trusted signers, web app,
//     and the agents that sign the network's languages);
//   - the network's own languages: the hashes of its bootstrap languages and its language-language
//     bundle. Every network has its own, built with its own URLs (bootstrap-languages/network-build.ts),
//     so no seed resolves another network's languages. Where they come from:
//       local                          the plain-JS languages of bootstrap-languages/local (always);
//       --languages <seed>             a seed that a publish wrote (one network);
//       neither                        the languages the network's own seed already has.
// The bootstrap-publish workflow builds and publishes one network per branch: dev -> development,
// staging -> staging, main -> production.
// Every executor and CLI build compiles in all the seeds; seeds/default-network.txt names the one
// a build uses when `init` is not given --network (scripts/network-seed.cjs writes it).
//
//   node scripts/build-network-seeds.mjs [development|staging|production|local|all]
//        [--languages <seed>] [--check] [--no-placeholders]
//   node scripts/build-network-seeds.mjs network-of <dev|staging|main>   (prints the branch's network)
//
// --check writes nothing and fails when a committed seed differs from what would be written.
// --no-placeholders also fails when a seed names no language yet (a placeholder a first publish
// replaces): the release checks use it. Whatever is written, the seeds must keep the networks apart:
// no two share a language, and each language-language bundle carries its own network's gateway and
// no other's (checkUniverses). Nothing here commits or publishes.

import { createHash } from 'node:crypto'
import fs from 'node:fs'
import path from 'node:path'
import { fileURLToPath } from 'node:url'
import { localLanguageFields } from '../bootstrap-languages/local/languages.mjs'

const ROOT = path.join(path.dirname(fileURLToPath(import.meta.url)), '..')
export const NETWORKS = ['development', 'staging', 'production', 'local']
export const SEEDS_DIR = path.join(ROOT, 'seeds')
export const NETWORKS_FILE = path.join(ROOT, 'networks.json')
/** The language fields of a seed, in the order they are written (after `trustedAgents`). */
export const LANGUAGE_FIELDS = [
  'knownLinkLanguages',
  'directMessageLanguage',
  'agentLanguage',
  'perspectiveLanguage',
  'neighbourhoodLanguage',
  'languageLanguageBundle',
]
/** The fields a seed takes from networks.json, in the order they are written (after the network). */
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
/** The languages whose address no two networks may share. */
const ADDRESS_FIELDS = ['agentLanguage', 'perspectiveLanguage', 'neighbourhoodLanguage', 'directMessageLanguage']
const LOOPBACK = new Set(['127.0.0.1', 'localhost', '[::1]'])

export const seedPath = (network, dir = SEEDS_DIR) => path.join(dir, `${network}.json`)

/** The branch whose pushes rebuild and publish each network's languages (bootstrap-publish workflow). */
export const NETWORK_BRANCHES = { dev: 'development', staging: 'staging', main: 'production' }

/** The network a push to `branch` publishes for; throws for any other branch. */
export function networkOfBranch(branch) {
  const network = Object.hasOwn(NETWORK_BRANCHES, branch) ? NETWORK_BRANCHES[branch] : undefined
  if (!network) throw new Error(`no network is published from branch ${JSON.stringify(branch)}: ${Object.keys(NETWORK_BRANCHES).join(', ')}`)
  return network
}

/** Throws unless `profile` has every field, each URL parses, and application services are https (local: loopback). */
export function checkProfile(network, profile) {
  for (const field of [...PROFILE_FIELDS, 'trustedAgents']) {
    if (profile?.[field] === undefined) throw new Error(`networks.json: ${network} has no ${field}`)
  }
  if (!Array.isArray(profile.trustedAgents) || profile.trustedAgents.some((did) => typeof did !== 'string')) {
    throw new Error(`networks.json: ${network}.trustedAgents is not a list of DIDs`)
  }
  for (const field of [...URL_FIELDS, 'identityStore']) {
    const value = field === 'identityStore' ? profile.identityStore.url : profile[field]
    let url
    try {
      url = new URL(value)
    } catch {
      throw new Error(`networks.json: ${network}.${field} is not a URL: ${JSON.stringify(value)}`)
    }
    if (network === 'local') {
      // Everything of the local network is on this computer: no field may leave it.
      if (!LOOPBACK.has(url.hostname)) throw new Error(`networks.json: local.${field} is not a loopback URL: ${value}`)
      continue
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

/** The seed of `network`: its trusted agents, the language fields of `languages`, then `network` and its profile. */
export function buildSeed(network, profile, languages) {
  if (!NETWORKS.includes(network)) throw new Error(`the network is ${JSON.stringify(network)}: it is ${NETWORKS.join(', ')}`)
  checkProfile(network, profile)
  const seed = { trustedAgents: profile.trustedAgents }
  for (const field of LANGUAGE_FIELDS) {
    if (languages[field] === undefined) throw new Error(`the languages of ${network} have no ${field}`)
    seed[field] = languages[field]
  }
  seed.network = network
  for (const field of PROFILE_FIELDS) seed[field] = profile[field]
  return seed
}

/** What a seed still lacks: the languages a first publish writes. Empty when it is complete. */
export function placeholders(seed) {
  const missing = ADDRESS_FIELDS.filter((field) => field !== 'directMessageLanguage' && !seed[field])
  if (!seed.knownLinkLanguages?.length) missing.push('knownLinkLanguages')
  if (!seed.languageLanguageBundle) missing.push('languageLanguageBundle')
  return missing
}

const origin = (url) => url.replace(/\/+$/, '')

/**
 * The reasons the seeds of different networks are not separate universes; empty when they are.
 * `seeds` is `{ network: seed }` for the networks to compare.
 */
export function checkUniverses(seeds) {
  const problems = []
  const names = Object.keys(seeds)
  // No two networks share a language.
  const owners = new Map()
  for (const network of names) {
    const seed = seeds[network]
    const values = [
      ...ADDRESS_FIELDS.map((field) => [field, seed[field]]),
      ...(seed.knownLinkLanguages ?? []).map((address) => ['knownLinkLanguages', address]),
      ['languageLanguageBundle', seed.languageLanguageBundle],
    ]
    for (const [field, value] of values) {
      if (!value) continue
      const key = `${field}:${value.length > 80 ? createHash('sha256').update(value).digest('hex') : value}`
      const other = owners.get(key)
      if (other && other !== network) problems.push(`${network} and ${other} share the same ${field}`)
      else owners.set(key, network)
    }
  }
  // Each language-language bundle carries its own network's gateway and nobody else's.
  for (const network of names) {
    const seed = seeds[network]
    const bundle = seed.languageLanguageBundle
    if (!bundle) continue
    if (network === 'local') {
      for (const other of names.filter((n) => n !== 'local')) {
        for (const field of URL_FIELDS) {
          const host = new URL(seeds[other][field]).host
          if (bundle.includes(host)) problems.push(`the local language-language bundle names ${other}'s ${field} (${host})`)
        }
      }
      continue
    }
    if (!bundle.startsWith(`// ad4m-network: ${network}\n`)) problems.push(`the ${network} language-language bundle is not built for ${network} (no \`// ad4m-network: ${network}\` banner)`)
    if (bundle.includes('@ad4m-network:')) problems.push(`the ${network} language-language bundle has an unreplaced @ad4m-network: token`)
    const own = origin(seed.bootstrapStoreGateway)
    if (!bundle.includes(own)) problems.push(`the ${network} language-language bundle does not carry its gateway ${own}`)
    for (const other of names.filter((n) => n !== network)) {
      const theirs = origin(seeds[other].bootstrapStoreGateway)
      if (theirs !== own && bundle.includes(theirs)) problems.push(`the ${network} language-language bundle carries ${other}'s gateway ${theirs}`)
    }
  }
  return problems
}

/** How a seed file is written: two-space JSON and no final newline, like the committed seeds. */
export const seedText = (seed) => JSON.stringify(seed, null, 2)

/**
 * Writes (or with `check`, compares) the seeds of `networks`; returns the names that differ.
 * `languages(network)` gives a network's language fields. Throws when the seeds, with the other
 * networks' committed ones, are not separate universes.
 */
export function buildSeeds({ networks = NETWORKS, manifest, languages, dir = SEEDS_DIR, check = false }) {
  const texts = {}
  for (const network of networks) texts[network] = seedText(buildSeed(network, manifest.networks?.[network], languages(network)))
  const seeds = {}
  for (const network of NETWORKS) {
    if (texts[network] !== undefined) seeds[network] = JSON.parse(texts[network])
    else if (fs.existsSync(seedPath(network, dir))) seeds[network] = JSON.parse(fs.readFileSync(seedPath(network, dir), 'utf8'))
  }
  const problems = checkUniverses(seeds)
  if (problems.length > 0) throw new Error(`the seeds are not separate universes:\n  ${problems.join('\n  ')}`)
  const differ = []
  for (const network of networks) {
    const file = seedPath(network, dir)
    const had = fs.existsSync(file) ? fs.readFileSync(file, 'utf8') : null
    if (had === texts[network]) continue
    differ.push(network)
    if (!check) fs.writeFileSync(file, texts[network])
  }
  return differ
}

/** The language fields of `network`'s own committed seed. */
export function committedLanguages(network, dir = SEEDS_DIR) {
  const file = seedPath(network, dir)
  if (!fs.existsSync(file)) throw new Error(`${file} does not exist: publish the ${network} languages first (--languages <seed>)`)
  return JSON.parse(fs.readFileSync(file, 'utf8'))
}

if (process.argv[1] && path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  try {
    const args = process.argv.slice(2)
    const flagValue = (flag) => {
      const at = args.indexOf(flag)
      return { at, value: at >= 0 && args[at + 1] && !args[at + 1].startsWith('--') ? args[at + 1] : undefined }
    }
    const check = args.includes('--check')
    const refuse = args.includes('--no-placeholders')
    const languagesFlag = flagValue('--languages')
    if (languagesFlag.at >= 0 && !languagesFlag.value) throw new Error('--languages needs a seed file')
    const consumed = new Set([languagesFlag.value && languagesFlag.at + 1].filter(Boolean))
    const positional = args.filter((a, i) => !a.startsWith('--') && !consumed.has(i))
    if (positional[0] === 'network-of') {
      console.log(networkOfBranch(positional[1]))
      process.exit(0)
    }
    const which = positional[0] ?? 'all'
    if (which !== 'all' && !NETWORKS.includes(which)) {
      throw new Error('usage: build-network-seeds.mjs [development|staging|production|local|all] [--languages <seed>] [--check] [--no-placeholders]')
    }
    const networks = which === 'all' ? NETWORKS : [which]
    if (languagesFlag.at >= 0 && networks.some((n) => n !== 'local') && networks.length !== 1) {
      throw new Error('--languages is for one network: name it')
    }
    const languages = (network) => {
      if (network === 'local') return localLanguageFields()
      if (languagesFlag.at >= 0) return JSON.parse(fs.readFileSync(languagesFlag.value, 'utf8'))
      return committedLanguages(network)
    }
    const manifest = JSON.parse(fs.readFileSync(NETWORKS_FILE, 'utf8'))
    const differ = buildSeeds({ networks, manifest, languages, check })
    if (refuse) {
      for (const network of networks) {
        const missing = placeholders(JSON.parse(fs.readFileSync(seedPath(network), 'utf8')))
        if (missing.length > 0) throw new Error(`seeds/${network}.json is a placeholder: it has no ${missing.join(', ')} (the first publish run on dev writes them)`)
      }
    }
    if (check && differ.length > 0) throw new Error(`seeds out of date: ${differ.join(', ')} (run node scripts/build-network-seeds.mjs)`)
    console.log(check ? 'build-network-seeds: seeds are up to date' : `build-network-seeds: wrote ${differ.length ? differ.join(', ') : 'nothing (up to date)'}`)
  } catch (error) {
    console.error(`build-network-seeds: ${error.message}`)
    process.exit(1)
  }
}
