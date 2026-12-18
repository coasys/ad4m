// node --test scripts/build-network-seeds.test.mjs
import test from 'node:test'
import assert from 'node:assert'
import fs from 'node:fs'
import os from 'node:os'
import path from 'node:path'
import { NETWORKS, NETWORKS_FILE, LANGUAGE_FIELDS, buildSeed, buildSeeds, networkOfBranch, seedPath, seedText } from './build-network-seeds.mjs'

const manifest = JSON.parse(fs.readFileSync(NETWORKS_FILE, 'utf8'))
const languages = JSON.parse(fs.readFileSync(seedPath('development'), 'utf8'))

test('the committed seeds are what networks.json and the language seed make', () => {
  assert.deepStrictEqual(buildSeeds({ manifest, check: true }), [])
})

test('every seed names its network and has every language field', () => {
  for (const network of NETWORKS) {
    const seed = JSON.parse(fs.readFileSync(seedPath(network), 'utf8'))
    assert.strictEqual(seed.network, network)
    for (const field of LANGUAGE_FIELDS) assert.ok(seed[field] !== undefined, `${network}.${field}`)
    for (const field of ['holochainBootstrap', 'holochainRelay', 'hostingIndex', 'unytTrustedSigners']) assert.ok(seed[field], `${network}.${field}`)
  }
})

test('the network values: development on coasys.app, staging on today\'s services, production on #2206\'s store', () => {
  const s = (n) => JSON.parse(fs.readFileSync(seedPath(n), 'utf8'))
  assert.strictEqual(s('development').hostingIndex, 'https://hosting-dev.coasys.app')
  assert.deepStrictEqual(s('development').unytTrustedSigners, ['uhCAkNQsJqZDDNbrMkH9iCWDzLIwvK541Oxd1h1tBvoMcGLO4afgy'], 'the dev signer is hosting-dev\'s test signer')
  assert.deepStrictEqual(s('development').identityStore.keys, ['z6Mkgy6ktQoSb5o5gmCs2Z9Pbd5nADKiAb2iQnjg1SV1e166'], 'the dev store key is store-dev\'s head key')
  assert.strictEqual(s('staging').identityStore.url, 'https://store.ad4m.dev')
  assert.strictEqual(s('staging').hostingIndex, 'https://hosting.ad4m.dev')
  assert.strictEqual(s('production').identityStore.url, 'https://store.coasys.id')
  assert.deepStrictEqual(s('production').identityStore.keys, [], 'production keys come from the seal step')
  for (const n of ['development', 'staging', 'production']) assert.ok(!s(n).unytTrustedSigners.some((k) => k.startsWith('TODO')))
})

test('a profile that lacks a field, or names a plain-http service, is refused', () => {
  const dev = manifest.networks.development
  const { hostingIndex: _drop, ...lacking } = dev
  assert.throws(() => buildSeed('development', lacking, languages), /has no hostingIndex/)
  assert.throws(() => buildSeed('development', { ...dev, linkServer: 'http://link.example' }, languages), /not https/)
  assert.throws(() => buildSeed('development', { ...dev, unytTrustedSigners: [] }, languages), /unytTrustedSigners/)
  assert.throws(() => buildSeed('testnet', dev, languages), /development, staging, production/)
  // The Holochain rendezvous is the reviewed plain-http exception.
  assert.strictEqual(buildSeed('development', dev, languages).holochainBootstrap, 'http://bootstrap.ad4m.dev:4433')
})

test('build writes one network into a folder and --check reports what differs', () => {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'network-seeds-'))
  assert.deepStrictEqual(buildSeeds({ networks: ['staging'], manifest, languages, dir }), ['staging'])
  assert.strictEqual(fs.readFileSync(seedPath('staging', dir), 'utf8'), seedText(buildSeed('staging', manifest.networks.staging, languages)))
  assert.ok(!fs.existsSync(seedPath('development', dir)))
  const changed = { ...languages, agentLanguage: 'bafkreinew' }
  assert.deepStrictEqual(buildSeeds({ networks: ['staging'], manifest, languages: changed, dir, check: true }), ['staging'])
  assert.notStrictEqual(JSON.parse(fs.readFileSync(seedPath('staging', dir), 'utf8')).agentLanguage, 'bafkreinew', '--check writes nothing')
})

test('without --languages each network keeps its own languages; with it only the named network changes', () => {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'network-seeds-'))
  const own = (n) => ({ ...languages, agentLanguage: `bafkrei-${n}` })
  for (const n of NETWORKS) fs.writeFileSync(seedPath(n, dir), seedText(buildSeed(n, manifest.networks[n], own(n))))
  assert.deepStrictEqual(buildSeeds({ manifest, dir }), [], 'regenerating keeps every network\'s languages')
  const published = { ...languages, agentLanguage: 'bafkrei-new-dev' }
  assert.deepStrictEqual(buildSeeds({ networks: ['development'], manifest, languages: published, dir }), ['development'])
  const read = (n) => JSON.parse(fs.readFileSync(seedPath(n, dir), 'utf8'))
  assert.strictEqual(read('development').agentLanguage, 'bafkrei-new-dev')
  assert.strictEqual(read('staging').agentLanguage, 'bafkrei-staging')
  assert.strictEqual(read('production').agentLanguage, 'bafkrei-production')
  // The profile is networks.json's, whatever the language seed carried.
  assert.strictEqual(read('development').linkServer, manifest.networks.development.linkServer)
})

test('dev publishes development, staging staging, main production; no other branch publishes', () => {
  assert.strictEqual(networkOfBranch('dev'), 'development')
  assert.strictEqual(networkOfBranch('staging'), 'staging')
  assert.strictEqual(networkOfBranch('main'), 'production')
  for (const b of ['feat/network-seeds', 'toString', '', undefined]) assert.throws(() => networkOfBranch(b), /no network/)
})
