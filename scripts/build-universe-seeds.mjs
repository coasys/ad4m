#!/usr/bin/env node
// Writes seeds/<universe>.json for one or every universe from two sources:
//   - universes.json: the public inputs of the universe (identity store, Holochain bootstrap and
//     relay, hosting index, link server, bootstrap store gateway, identity services, Unyt trusted signers, web app,
//     and the agents that sign the universe's languages);
//   - the universe's own languages: the hashes of its bootstrap languages and its language-language
//     bundle. Every universe has its own, built with its own URLs (bootstrap-languages/universe-build.ts),
//     so no seed resolves another universe's languages. Where they come from:
//       local                          the plain-JS languages of bootstrap-languages/local (always);
//       --languages <seed>             a seed that a publish wrote (one universe);
//       neither                        the languages the universe's own seed already has.
// The bootstrap-publish workflow builds and publishes one universe per branch: dev -> development,
// staging -> staging, main -> production.
// Every executor and CLI build compiles in all the seeds; seeds/default-universe.txt names the one
// a build uses when `init` is not given --universe (scripts/universe-seed.cjs writes it).
//
//   node scripts/build-universe-seeds.mjs [development|staging|production|local|all]
//        [--languages <seed>] [--check] [--no-placeholders]
//   node scripts/build-universe-seeds.mjs universe-of <dev|staging|main>   (prints the branch's universe)
//
// --check writes nothing and fails when a committed seed differs from what would be written.
// --no-placeholders also fails when a seed names no language yet (a placeholder a first publish
// replaces): the release checks use it. Whatever is written, the seeds must keep the universes apart:
// no two share a language, and each language-language bundle carries its own universe's gateway and
// no other's (checkUniverses). Nothing here commits or publishes.

import { createHash } from 'node:crypto'
import fs from 'node:fs'
import path from 'node:path'
import { fileURLToPath } from 'node:url'
import { checkServerLinkBuild, localLanguageFields } from '../bootstrap-languages/local/languages.mjs'

const ROOT = path.join(path.dirname(fileURLToPath(import.meta.url)), '..')
export const UNIVERSES = ['development', 'staging', 'production', 'local']
export const SEEDS_DIR = path.join(ROOT, 'seeds')
export const UNIVERSES_FILE = path.join(ROOT, 'universes.json')
/** The language fields of a seed, in the order they are written (after `trustedAgents`). */
export const LANGUAGE_FIELDS = [
  'knownLinkLanguages',
  'directMessageLanguage',
  'agentLanguage',
  'perspectiveLanguage',
  'neighbourhoodLanguage',
  'fileStorageLanguage',
  'languageLanguageBundle',
]
/** The fields a seed takes from universes.json, in the order they are written (after the universe). */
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
/**
 * Optional fields a seed takes from universes.json when the universe sets them (written after
 * PROFILE_FIELDS): `identityServices` (the base URL of the identity services, no path; the local
 * universe has none), `relayLogin` (the base URL of the relay-login service, no path; the production
 * and local universes have none) and the Unyt transport URLs for a trusted signer that is not the MainNet signer
 * (that one keeps its URLs pinned in the executor). A provision's own network_config still wins.
 */
export const OPTIONAL_PROFILE_FIELDS = ['identityServices', 'relayLogin', 'unytBootstrapUrl', 'unytRelayUrl', 'unytAuthUrl']
const URL_FIELDS = ['holochainBootstrap', 'holochainRelay', 'hostingIndex', 'linkServer', 'bootstrapStoreGateway', 'webApp']
/** The languages whose address no two universes may share. */
const ADDRESS_FIELDS = ['agentLanguage', 'perspectiveLanguage', 'neighbourhoodLanguage', 'fileStorageLanguage', 'directMessageLanguage']
const LOOPBACK = new Set(['127.0.0.1', 'localhost', '[::1]'])

export const seedPath = (universe, dir = SEEDS_DIR) => path.join(dir, `${universe}.json`)

/** The branch whose workflow runs (a dev push, a staging or main release) rebuild and publish each universe's languages (bootstrap-publish workflow). */
export const UNIVERSE_BRANCHES = { dev: 'development', staging: 'staging', main: 'production' }

/** The universe a push to `branch` publishes for; throws for any other branch. */
export function universeOfBranch(branch) {
  const universe = Object.hasOwn(UNIVERSE_BRANCHES, branch) ? UNIVERSE_BRANCHES[branch] : undefined
  if (!universe) throw new Error(`no universe is published from branch ${JSON.stringify(branch)}: ${Object.keys(UNIVERSE_BRANCHES).join(', ')}`)
  return universe
}

/** Throws unless `profile` has every field, each URL parses, and application services are https (local: loopback). */
export function checkProfile(universe, profile) {
  for (const field of [...PROFILE_FIELDS, 'trustedAgents']) {
    if (profile?.[field] === undefined) throw new Error(`universes.json: ${universe} has no ${field}`)
  }
  if (!Array.isArray(profile.trustedAgents) || profile.trustedAgents.some((did) => typeof did !== 'string')) {
    throw new Error(`universes.json: ${universe}.trustedAgents is not a list of DIDs`)
  }
  for (const field of [...URL_FIELDS, 'identityStore']) {
    const value = field === 'identityStore' ? profile.identityStore.url : profile[field]
    let url
    try {
      url = new URL(value)
    } catch {
      throw new Error(`universes.json: ${universe}.${field} is not a URL: ${JSON.stringify(value)}`)
    }
    if (universe === 'local') {
      // Everything of the local universe is on this computer: no field may leave it.
      if (!LOOPBACK.has(url.hostname)) throw new Error(`universes.json: local.${field} is not a loopback URL: ${value}`)
      continue
    }
    // Holochain bootstrap/relay is the reviewed plain-http rendezvous; every other service is https.
    const httpAllowed = field === 'holochainBootstrap' || field === 'holochainRelay'
    if (!httpAllowed && url.protocol !== 'https:') throw new Error(`universes.json: ${universe}.${field} is not https: ${value}`)
  }
  for (const field of OPTIONAL_PROFILE_FIELDS) {
    if (profile[field] === undefined) continue
    if (typeof profile[field] !== 'string') {
      throw new Error(`universes.json: ${universe}.${field} is not a string: ${JSON.stringify(profile[field])}`)
    }
    let url
    try {
      url = new URL(profile[field])
    } catch {
      throw new Error(`universes.json: ${universe}.${field} is not a URL: ${JSON.stringify(profile[field])}`)
    }
    if (universe === 'local' && !LOOPBACK.has(url.hostname)) throw new Error(`universes.json: local.${field} is not a loopback URL: ${profile[field]}`)
    if (url.protocol !== 'https:' && url.protocol !== 'http:') throw new Error(`universes.json: ${universe}.${field} is not http(s): ${profile[field]}`)
    if (field === 'identityServices' || field === 'relayLogin') {
      if (universe !== 'local' && url.protocol !== 'https:') throw new Error(`universes.json: ${universe}.${field} is not https: ${profile[field]}`)
      if (url.pathname !== '/' || url.search || url.hash) throw new Error(`universes.json: ${universe}.${field} has a path (it is a base URL): ${profile[field]}`)
    }
  }
  if (!Array.isArray(profile.identityStore.keys)) throw new Error(`universes.json: ${universe}.identityStore.keys is not a list`)
  if (!Array.isArray(profile.unytTrustedSigners) || profile.unytTrustedSigners.length === 0) {
    throw new Error(`universes.json: ${universe}.unytTrustedSigners is not a non-empty list`)
  }
}

/** The seed of `universe`: its trusted agents, the language fields of `languages`, then `universe` and its profile. */
export function buildSeed(universe, profile, languages) {
  if (!UNIVERSES.includes(universe)) throw new Error(`the universe is ${JSON.stringify(universe)}: it is ${UNIVERSES.join(', ')}`)
  checkProfile(universe, profile)
  const seed = { trustedAgents: profile.trustedAgents }
  for (const field of LANGUAGE_FIELDS) {
    if (languages[field] === undefined) throw new Error(`the languages of ${universe} have no ${field}`)
    seed[field] = languages[field]
  }
  seed.network = universe
  for (const field of PROFILE_FIELDS) seed[field] = profile[field]
  for (const field of OPTIONAL_PROFILE_FIELDS) if (profile[field] !== undefined) seed[field] = profile[field]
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
 * The reasons the seeds of different universes are not separate universes; empty when they are.
 * `seeds` is `{ universe: seed }` for the universes to compare.
 */
export function checkUniverses(seeds) {
  const problems = []
  const names = Object.keys(seeds)
  // No two universes share a language.
  const owners = new Map()
  for (const universe of names) {
    const seed = seeds[universe]
    const values = [
      ...ADDRESS_FIELDS.map((field) => [field, seed[field]]),
      ...(seed.knownLinkLanguages ?? []).map((address) => ['knownLinkLanguages', address]),
      ['languageLanguageBundle', seed.languageLanguageBundle],
    ]
    for (const [field, value] of values) {
      if (!value) continue
      const key = `${field}:${value.length > 80 ? createHash('sha256').update(value).digest('hex') : value}`
      const other = owners.get(key)
      if (other && other !== universe) problems.push(`${universe} and ${other} share the same ${field}`)
      else owners.set(key, universe)
    }
  }
  // Each language-language bundle carries its own universe's gateway and nobody else's.
  for (const universe of names) {
    const seed = seeds[universe]
    const bundle = seed.languageLanguageBundle
    if (!bundle) continue
    if (universe === 'local') {
      // The server link language in the table was built for this seed's link server.
      if (!bundle.includes(origin(seed.linkServer))) problems.push(`the local language-language bundle does not carry its link server ${origin(seed.linkServer)} (rebuild bootstrap-languages/local/server-link-language.js, see bootstrap-languages/local/README.md)`)
      if (bundle.includes('@ad4m-universe:')) problems.push('the local language-language bundle has an unreplaced @ad4m-universe: token')
      for (const other of names.filter((n) => n !== 'local')) {
        for (const field of URL_FIELDS) {
          const host = new URL(seeds[other][field]).host
          if (bundle.includes(host)) problems.push(`the local language-language bundle names ${other}'s ${field} (${host})`)
        }
      }
      continue
    }
    if (!bundle.startsWith(`// ad4m-universe: ${universe}\n`)) problems.push(`the ${universe} language-language bundle is not built for ${universe} (no \`// ad4m-universe: ${universe}\` banner)`)
    if (bundle.includes('@ad4m-universe:')) problems.push(`the ${universe} language-language bundle has an unreplaced @ad4m-universe: token`)
    const own = origin(seed.bootstrapStoreGateway)
    if (!bundle.includes(own)) problems.push(`the ${universe} language-language bundle does not carry its gateway ${own}`)
    for (const other of names.filter((n) => n !== universe)) {
      const theirs = origin(seeds[other].bootstrapStoreGateway)
      if (theirs !== own && bundle.includes(theirs)) problems.push(`the ${universe} language-language bundle carries ${other}'s gateway ${theirs}`)
    }
  }
  return problems
}

/** How a seed file is written: two-space JSON and no final newline, like the committed seeds. */
export const seedText = (seed) => JSON.stringify(seed, null, 2)

/**
 * Writes (or with `check`, compares) the seeds of `universes`; returns the names that differ.
 * `languages(universe)` gives a universe's language fields. Throws when the seeds, with the other
 * universes' committed ones, are not separate universes.
 */
export function buildSeeds({ universes = UNIVERSES, manifest, languages, dir = SEEDS_DIR, check = false }) {
  const texts = {}
  for (const universe of universes) texts[universe] = seedText(buildSeed(universe, manifest.universes?.[universe], languages(universe)))
  const seeds = {}
  for (const universe of UNIVERSES) {
    if (texts[universe] !== undefined) seeds[universe] = JSON.parse(texts[universe])
    else if (fs.existsSync(seedPath(universe, dir))) seeds[universe] = JSON.parse(fs.readFileSync(seedPath(universe, dir), 'utf8'))
  }
  const problems = checkUniverses(seeds)
  if (problems.length > 0) throw new Error(`the seeds are not separate universes:\n  ${problems.join('\n  ')}`)
  const differ = []
  for (const universe of universes) {
    const file = seedPath(universe, dir)
    const had = fs.existsSync(file) ? fs.readFileSync(file, 'utf8') : null
    if (had === texts[universe]) continue
    differ.push(universe)
    if (!check) fs.writeFileSync(file, texts[universe])
  }
  return differ
}

/** The language fields of `universe`'s own committed seed. */
export function committedLanguages(universe, dir = SEEDS_DIR) {
  const file = seedPath(universe, dir)
  if (!fs.existsSync(file)) throw new Error(`${file} does not exist: publish the ${universe} languages first (--languages <seed>)`)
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
    if (positional[0] === 'universe-of') {
      console.log(universeOfBranch(positional[1]))
      process.exit(0)
    }
    const which = positional[0] ?? 'all'
    if (which !== 'all' && !UNIVERSES.includes(which)) {
      throw new Error('usage: build-universe-seeds.mjs [development|staging|production|local|all] [--languages <seed>] [--check] [--no-placeholders]')
    }
    const universes = which === 'all' ? UNIVERSES : [which]
    if (languagesFlag.at >= 0 && universes.some((n) => n !== 'local') && universes.length !== 1) {
      throw new Error('--languages is for one universe: name it')
    }
    const languages = (universe) => {
      if (universe === 'local') {
        // The local seed carries a committed build of the server link language: refuse one that is old.
        checkServerLinkBuild(ROOT)
        return localLanguageFields()
      }
      if (languagesFlag.at >= 0) return JSON.parse(fs.readFileSync(languagesFlag.value, 'utf8'))
      return committedLanguages(universe)
    }
    const manifest = JSON.parse(fs.readFileSync(UNIVERSES_FILE, 'utf8'))
    const differ = buildSeeds({ universes, manifest, languages, check })
    if (refuse) {
      for (const universe of universes) {
        const missing = placeholders(JSON.parse(fs.readFileSync(seedPath(universe), 'utf8')))
        if (missing.length > 0) throw new Error(`seeds/${universe}.json is a placeholder: it has no ${missing.join(', ')} (the first publish run on dev writes them)`)
      }
    }
    if (check && differ.length > 0) throw new Error(`seeds out of date: ${differ.join(', ')} (run node scripts/build-universe-seeds.mjs)`)
    console.log(check ? 'build-universe-seeds: seeds are up to date' : `build-universe-seeds: wrote ${differ.length ? differ.join(', ') : 'nothing (up to date)'}`)
  } catch (error) {
    console.error(`build-universe-seeds: ${error.message}`)
    process.exit(1)
  }
}
