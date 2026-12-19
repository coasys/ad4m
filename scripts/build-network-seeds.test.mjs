// node --test scripts/build-network-seeds.test.mjs
import test from 'node:test'
import assert from 'node:assert'
import fs from 'node:fs'
import os from 'node:os'
import path from 'node:path'
import {
  NETWORKS,
  NETWORKS_FILE,
  LANGUAGE_FIELDS,
  buildSeed,
  buildSeeds,
  checkUniverses,
  committedLanguages,
  networkOfBranch,
  placeholders,
  seedPath,
  seedText,
} from './build-network-seeds.mjs'
import { localLanguageFields, readLocalLanguages } from '../bootstrap-languages/local/languages.mjs'

const manifest = JSON.parse(fs.readFileSync(NETWORKS_FILE, 'utf8'))
const seed = (n) => JSON.parse(fs.readFileSync(seedPath(n), 'utf8'))
const committed = Object.fromEntries(NETWORKS.map((n) => [n, seed(n)]))
const languagesOf = (n) => committedLanguages(n)

test('the committed seeds are what networks.json and each network\'s own languages make', () => {
  assert.deepStrictEqual(buildSeeds({ manifest, languages: languagesOf, check: true }), [])
})

test('the local seed holds exactly the plain-JS languages of bootstrap-languages/local', () => {
  const fields = localLanguageFields()
  for (const field of LANGUAGE_FIELDS) assert.deepStrictEqual(committed.local[field], fields[field], field)
  // The language-language bundle carries the other languages, so a fresh executor needs no store.
  const { addresses } = readLocalLanguages()
  for (const role of ['agentLanguage', 'neighbourhoodLanguage', 'perspectiveLanguage', 'linkLanguage', 'fileStorageLanguage']) {
    for (const key of ['bundle', 'meta']) assert.ok(committed.local.languageLanguageBundle.includes(`"${key}-${addresses[role]}"`), `${role} ${key}`)
  }
})

test('every seed names its network and its profile from networks.json', () => {
  for (const network of NETWORKS) {
    assert.strictEqual(committed[network].network, network)
    assert.deepStrictEqual(committed[network].trustedAgents, manifest.networks[network].trustedAgents)
    for (const field of ['holochainBootstrap', 'holochainRelay', 'hostingIndex', 'unytTrustedSigners']) assert.ok(committed[network][field], `${network}.${field}`)
  }
})

test('local refuses a service that is not on this computer', () => {
  const bad = { ...manifest.networks.local, linkServer: 'https://link.coasys.app' }
  assert.throws(() => buildSeed('local', bad, localLanguageFields()), /not a loopback URL/)
})

test('a network that borrows another\'s languages is refused', () => {
  const borrowed = { ...committed, staging: { ...committed.staging, agentLanguage: committed.development.agentLanguage } }
  assert.match(checkUniverses(borrowed).join('\n'), /staging and development share the same agentLanguage/)
  const sameLink = { ...committed, production: { ...committed.production, knownLinkLanguages: committed.staging.knownLinkLanguages } }
  assert.match(checkUniverses(sameLink).join('\n'), /share the same knownLinkLanguages/)
  const foreignBundle = { ...committed, production: { ...committed.production, languageLanguageBundle: committed.development.languageLanguageBundle } }
  assert.match(checkUniverses(foreignBundle).join('\n'), /production and development share the same languageLanguageBundle/)
  // A bundle built for another network, or with the wrong gateway, is not the network's own.
  const unbranded = { ...committed, staging: { ...committed.staging, languageLanguageBundle: committed.staging.languageLanguageBundle.replace(/^\/\/ ad4m-network: staging\n/, '') } }
  assert.match(checkUniverses(unbranded).join('\n'), /not built for staging/)
  const foreignGateway = {
    ...committed,
    development: { ...committed.development, languageLanguageBundle: `${committed.development.languageLanguageBundle}\n// ${committed.staging.bootstrapStoreGateway}` },
  }
  assert.match(checkUniverses(foreignGateway).join('\n'), /development language-language bundle carries staging's gateway/)
  assert.throws(
    () => buildSeeds({ networks: ['staging'], manifest, languages: () => languagesOf('development'), dir: fs.mkdtempSync(path.join(os.tmpdir(), 'network-seeds-')), check: true }),
    /not separate universes/,
  )
})

test('a seed without languages is a placeholder', () => {
  assert.deepStrictEqual(placeholders(committed.development), [])
  assert.deepStrictEqual(placeholders({ ...committed.development, agentLanguage: '', knownLinkLanguages: [], languageLanguageBundle: '' }), [
    'agentLanguage',
    'knownLinkLanguages',
    'languageLanguageBundle',
  ])
})

test('a profile that lacks a field, or names a plain-http service, is refused', () => {
  const dev = manifest.networks.development
  const languages = languagesOf('development')
  const { hostingIndex: _drop, ...lacking } = dev
  assert.throws(() => buildSeed('development', lacking, languages), /has no hostingIndex/)
  assert.throws(() => buildSeed('development', { ...dev, linkServer: 'http://link.example' }, languages), /not https/)
  assert.throws(() => buildSeed('development', { ...dev, unytTrustedSigners: [] }, languages), /unytTrustedSigners/)
  assert.throws(() => buildSeed('testnet', dev, languages), /development, staging, production, local/)
  // The Holochain rendezvous is the reviewed plain-http exception.
  assert.strictEqual(buildSeed('development', dev, languages).holochainBootstrap, dev.holochainBootstrap)
})

test('build writes one network into a folder and --check reports what differs', () => {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'network-seeds-'))
  const staging = languagesOf('staging')
  assert.deepStrictEqual(buildSeeds({ networks: ['staging'], manifest, languages: () => staging, dir }), ['staging'])
  assert.strictEqual(fs.readFileSync(seedPath('staging', dir), 'utf8'), seedText(buildSeed('staging', manifest.networks.staging, staging)))
  assert.ok(!fs.existsSync(seedPath('development', dir)))
  const changed = { ...staging, agentLanguage: 'bafkreinew' }
  assert.deepStrictEqual(buildSeeds({ networks: ['staging'], manifest, languages: () => changed, dir, check: true }), ['staging'])
  assert.notStrictEqual(JSON.parse(fs.readFileSync(seedPath('staging', dir), 'utf8')).agentLanguage, 'bafkreinew', '--check writes nothing')
})

test('a branch publishes for its own network; any other branch is refused', () => {
  assert.strictEqual(networkOfBranch('dev'), 'development')
  assert.strictEqual(networkOfBranch('staging'), 'staging')
  assert.strictEqual(networkOfBranch('main'), 'production')
  for (const b of ['feat/network-seeds', 'toString', '', undefined]) assert.throws(() => networkOfBranch(b), /no network/)
})
