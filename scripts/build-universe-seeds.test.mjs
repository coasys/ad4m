// node --test scripts/build-universe-seeds.test.mjs
import test from 'node:test'
import assert from 'node:assert'
import fs from 'node:fs'
import os from 'node:os'
import path from 'node:path'
import {
  UNIVERSES,
  UNIVERSES_FILE,
  LANGUAGE_FIELDS,
  buildSeed,
  buildSeeds,
  checkUniverses,
  committedLanguages,
  universeOfBranch,
  placeholders,
  seedPath,
  seedText,
} from './build-universe-seeds.mjs'
import { SERVER_LINK_SOURCES, checkServerLinkBuild, localLanguageFields, readLocalLanguages, serverLinkBuild } from '../bootstrap-languages/local/languages.mjs'

const manifest = JSON.parse(fs.readFileSync(UNIVERSES_FILE, 'utf8'))
const seed = (n) => JSON.parse(fs.readFileSync(seedPath(n), 'utf8'))
const committed = Object.fromEntries(UNIVERSES.map((n) => [n, seed(n)]))
const languagesOf = (n) => committedLanguages(n)

test('the committed seeds are what universes.json and each universe\'s own languages make', () => {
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

test('the local seed\'s first link language is the server link language, built for the local link server', () => {
  const { addresses, bundles } = readLocalLanguages()
  assert.deepStrictEqual(committed.local.knownLinkLanguages, [addresses.serverLinkLanguage, addresses.linkLanguage])
  const linkServer = manifest.universes.local.linkServer.replace(/\/+$/, '')
  assert.ok(bundles.serverLinkLanguage.startsWith('// ad4m-universe: local\n'))
  assert.ok(bundles.serverLinkLanguage.includes(`"${linkServer}"`))
  assert.ok(!bundles.serverLinkLanguage.includes('@ad4m-universe:'))
  // The meta in the language-language table is a JSON string inside JSON: WE lists a template that declares SERVER_URL as a server language.
  const table = committed.local.languageLanguageBundle
  const at = table.indexOf(`"meta-${addresses.serverLinkLanguage}"`)
  assert.ok(at > 0)
  assert.ok(table.slice(at, at + 700).includes('\\"possibleTemplateParams\\":[\\"SERVER_URL\\",\\"UID\\"]'))
})

test('a local seed whose server link language names another link server is refused', () => {
  const moved = { ...manifest.universes.local, linkServer: 'http://127.0.0.1:3999' }
  assert.throws(() => buildSeeds({ universes: ['local'], manifest: { universes: { ...manifest.universes, local: moved } }, languages: () => localLanguageFields(), check: true }), /does not carry its link server http:\/\/127.0.0.1:3999/)
})

test('every seed names its universe and its profile from universes.json', () => {
  for (const universe of UNIVERSES) {
    assert.strictEqual(committed[universe].network, universe)
    assert.deepStrictEqual(committed[universe].trustedAgents, manifest.universes[universe].trustedAgents)
    for (const field of ['holochainBootstrap', 'holochainRelay', 'hostingIndex', 'unytTrustedSigners']) assert.ok(committed[universe][field], `${universe}.${field}`)
  }
})

test('local refuses a service that is not on this computer', () => {
  const bad = { ...manifest.universes.local, linkServer: 'https://link.coasys.app' }
  assert.throws(() => buildSeed('local', bad, localLanguageFields()), /not a loopback URL/)
})

test('a universe that borrows another\'s languages is refused', () => {
  const borrowed = { ...committed, staging: { ...committed.staging, agentLanguage: committed.development.agentLanguage } }
  assert.match(checkUniverses(borrowed).join('\n'), /staging and development share the same agentLanguage/)
  const sameLink = { ...committed, production: { ...committed.production, knownLinkLanguages: committed.staging.knownLinkLanguages } }
  assert.match(checkUniverses(sameLink).join('\n'), /share the same knownLinkLanguages/)
  const foreignBundle = { ...committed, production: { ...committed.production, languageLanguageBundle: committed.development.languageLanguageBundle } }
  assert.match(checkUniverses(foreignBundle).join('\n'), /production and development share the same languageLanguageBundle/)
  // A bundle built for another universe, or with the wrong gateway, is not the universe's own.
  const unbranded = { ...committed, staging: { ...committed.staging, languageLanguageBundle: committed.staging.languageLanguageBundle.replace(/^\/\/ ad4m-universe: staging\n/, '') } }
  assert.match(checkUniverses(unbranded).join('\n'), /not built for staging/)
  const foreignGateway = {
    ...committed,
    development: { ...committed.development, languageLanguageBundle: `${committed.development.languageLanguageBundle}\n// ${committed.staging.bootstrapStoreGateway}` },
  }
  assert.match(checkUniverses(foreignGateway).join('\n'), /development language-language bundle carries staging's gateway/)
  assert.throws(
    () => buildSeeds({ universes: ['staging'], manifest, languages: () => languagesOf('development'), dir: fs.mkdtempSync(path.join(os.tmpdir(), 'universe-seeds-')), check: true }),
    /not separate universes/,
  )
})

test('a seed without languages is a placeholder', () => {
  assert.deepStrictEqual(placeholders(committed.development), [])
  assert.deepStrictEqual(placeholders({ ...committed.development, agentLanguage: '', fileStorageLanguage: '', knownLinkLanguages: [], languageLanguageBundle: '' }), [
    'agentLanguage',
    'fileStorageLanguage',
    'knownLinkLanguages',
    'languageLanguageBundle',
  ])
})

test('every seed names a file storage language of its own, and a seed without one is refused', () => {
  const addresses = UNIVERSES.map((n) => committed[n].fileStorageLanguage)
  for (const address of addresses) assert.ok(address, 'a file storage language')
  assert.strictEqual(new Set(addresses).size, UNIVERSES.length)
  const { fileStorageLanguage: _drop, ...lacking } = languagesOf('development')
  assert.throws(() => buildSeed('development', manifest.universes.development, lacking), /have no fileStorageLanguage/)
  const shared = { ...committed, staging: { ...committed.staging, fileStorageLanguage: committed.development.fileStorageLanguage } }
  assert.match(checkUniverses(shared).join('\n'), /staging and development share the same fileStorageLanguage/)
})

test('a profile that lacks a field, or names a plain-http service, is refused', () => {
  const dev = manifest.universes.development
  const languages = languagesOf('development')
  const { hostingIndex: _drop, ...lacking } = dev
  assert.throws(() => buildSeed('development', lacking, languages), /has no hostingIndex/)
  assert.throws(() => buildSeed('development', { ...dev, linkServer: 'http://link.example' }, languages), /not https/)
  assert.throws(() => buildSeed('development', { ...dev, unytTrustedSigners: [] }, languages), /unytTrustedSigners/)
  // An optional Unyt URL that is not a string is refused, not coerced into the seed.
  assert.throws(() => buildSeed('development', { ...dev, unytAuthUrl: ['https://auth.example'] }, languages), /unytAuthUrl is not a string/)
  assert.throws(() => buildSeed('development', { ...dev, unytBootstrapUrl: 443 }, languages), /unytBootstrapUrl is not a string/)
  assert.throws(() => buildSeed('testnet', dev, languages), /development, staging, production, local/)
  // The Holochain rendezvous is the reviewed plain-http exception.
  assert.strictEqual(buildSeed('development', dev, languages).holochainBootstrap, dev.holochainBootstrap)
})

test("identityServices is each deployed universe's own https base URL, the loopback one in local, and a plain-http one is refused", () => {
  assert.deepStrictEqual(
    ['development', 'staging', 'production'].map((n) => committed[n].identityServices),
    ['https://dev.coasys.id', 'https://staging.coasys.id', 'https://coasys.id'],
  )
  assert.strictEqual(committed.local.identityServices, 'http://127.0.0.1:8082')
  const dev = manifest.universes.development
  const languages = languagesOf('development')
  assert.strictEqual(buildSeed('development', dev, languages).identityServices, 'https://dev.coasys.id')
  assert.throws(() => buildSeed('development', { ...dev, identityServices: 'http://dev.coasys.id' }, languages), /identityServices is not https/)
  assert.throws(() => buildSeed('development', { ...dev, identityServices: 'dev.coasys.id' }, languages), /identityServices is not a URL/)
  assert.throws(() => buildSeed('development', { ...dev, identityServices: 'https://dev.coasys.id/api' }, languages), /identityServices has a path/)
})

test("relayLogin is the https base URL of the development and staging relay login, and production and local have none", () => {
  assert.deepStrictEqual(
    ['development', 'staging', 'production', 'local'].map((n) => committed[n].relayLogin),
    ['https://relay-dev.coasys.app', 'https://relay-staging.coasys.app', undefined, undefined],
  )
  const dev = manifest.universes.development
  const languages = languagesOf('development')
  assert.strictEqual(buildSeed('development', dev, languages).relayLogin, 'https://relay-dev.coasys.app')
  assert.ok(!('relayLogin' in buildSeed('development', { ...dev, relayLogin: undefined }, languages)))
  assert.throws(() => buildSeed('development', { ...dev, relayLogin: 'http://relay-dev.coasys.app' }, languages), /relayLogin is not https/)
  assert.throws(() => buildSeed('development', { ...dev, relayLogin: 'relay-dev.coasys.app' }, languages), /relayLogin is not a URL/)
  assert.throws(() => buildSeed('development', { ...dev, relayLogin: 'https://relay-dev.coasys.app/v1' }, languages), /relayLogin has a path/)
  const local = manifest.universes.local
  assert.strictEqual(buildSeed('local', { ...local, relayLogin: 'http://127.0.0.1:8788' }, languagesOf('local')).relayLogin, 'http://127.0.0.1:8788')
  assert.throws(() => buildSeed('local', { ...local, relayLogin: 'http://relay.example' }, languagesOf('local')), /local.relayLogin is not a loopback URL/)
})

test('build writes one universe into a folder and --check reports what differs', () => {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'universe-seeds-'))
  const staging = languagesOf('staging')
  assert.deepStrictEqual(buildSeeds({ universes: ['staging'], manifest, languages: () => staging, dir }), ['staging'])
  assert.strictEqual(fs.readFileSync(seedPath('staging', dir), 'utf8'), seedText(buildSeed('staging', manifest.universes.staging, staging)))
  assert.ok(!fs.existsSync(seedPath('development', dir)))
  const changed = { ...staging, agentLanguage: 'bafkreinew' }
  assert.deepStrictEqual(buildSeeds({ universes: ['staging'], manifest, languages: () => changed, dir, check: true }), ['staging'])
  assert.notStrictEqual(JSON.parse(fs.readFileSync(seedPath('staging', dir), 'utf8')).agentLanguage, 'bafkreinew', '--check writes nothing')
})

test('a branch publishes for its own universe; any other branch is refused', () => {
  assert.strictEqual(universeOfBranch('dev'), 'development')
  assert.strictEqual(universeOfBranch('staging'), 'staging')
  assert.strictEqual(universeOfBranch('main'), 'production')
  for (const b of ['feat/universe-seeds', 'toString', '', undefined]) assert.throws(() => universeOfBranch(b), /no universe/)
})

test('the committed server link build is the recorded one, built from the sources as they are now', () => {
  checkServerLinkBuild(path.join(import.meta.dirname, '..'))
})

test('a changed source or a changed build makes the server link build old', () => {
  const root = fs.mkdtempSync(path.join(os.tmpdir(), 'server-link-build-'))
  try {
    for (const source of SERVER_LINK_SOURCES) {
      const file = path.extname(source) ? path.join(root, source) : path.join(root, source, 'a.ts')
      fs.mkdirSync(path.dirname(file), { recursive: true })
      fs.writeFileSync(file, `// ${source}\n`)
    }
    const dir = path.join(root, 'local')
    fs.mkdirSync(dir)
    fs.writeFileSync(path.join(dir, 'server-link-language.js'), '// build\n')
    const record = path.join(dir, 'record.json')
    fs.writeFileSync(record, JSON.stringify(serverLinkBuild(root, dir)))
    checkServerLinkBuild(root, dir, record)
    fs.writeFileSync(path.join(root, 'bootstrap-languages/server-link-language/src/b.ts'), 'export {}\n')
    assert.throws(() => checkServerLinkBuild(root, dir, record), /sources changed/)
    fs.writeFileSync(record, JSON.stringify(serverLinkBuild(root, dir)))
    fs.writeFileSync(path.join(dir, 'server-link-language.js'), '// another build\n')
    assert.throws(() => checkServerLinkBuild(root, dir, record), /not the recorded build/)
  } finally {
    fs.rmSync(root, { recursive: true, force: true })
  }
})
