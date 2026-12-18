// node --test bootstrap-languages/network-defines.test.mjs
import test from 'node:test'
import assert from 'node:assert'
import fs from 'node:fs'
import { NETWORKS, NETWORKS_FILE, languageDefines, networkDefines } from './network-defines.mjs'

const manifest = JSON.parse(fs.readFileSync(NETWORKS_FILE, 'utf8'))
const LANGUAGES = ['server-link-language', 'language-language', 'neighbourhood-language', 'centralized-file-storage']

test('each network builds with its own link server and bootstrap-store gateway from networks.json', () => {
  for (const network of NETWORKS) {
    const defines = languageDefines(network, manifest)
    assert.deepStrictEqual(Object.keys(defines).sort(), ['__AD4M_BOOTSTRAP_STORE_GATEWAY__', '__AD4M_LINK_SERVER__'])
    assert.strictEqual(JSON.parse(defines.__AD4M_LINK_SERVER__), manifest.networks[network].linkServer.replace(/\/+$/, ''))
    assert.strictEqual(JSON.parse(defines.__AD4M_BOOTSTRAP_STORE_GATEWAY__), manifest.networks[network].bootstrapStoreGateway.replace(/\/+$/, ''))
  }
})

test('AD4M_NETWORK picks the network; development without it; anything else is refused', () => {
  const quiet = console.log
  console.log = () => {}
  try {
    assert.deepStrictEqual(networkDefines({}), languageDefines('development', manifest))
    assert.deepStrictEqual(networkDefines({ AD4M_NETWORK: 'production' }), languageDefines('production', manifest))
    assert.throws(() => networkDefines({ AD4M_NETWORK: 'testnet' }), /development, staging, production/)
  } finally {
    console.log = quiet
  }
})

test('a missing, malformed or plain-http URL is refused, a trailing slash dropped', () => {
  const dev = manifest.networks.development
  const with_ = (p) => ({ networks: { development: { ...dev, ...p } } })
  assert.throws(() => languageDefines('development', with_({ linkServer: undefined })), /__AD4M_LINK_SERVER__/)
  assert.throws(() => languageDefines('development', with_({ bootstrapStoreGateway: 'nope' })), /__AD4M_BOOTSTRAP_STORE_GATEWAY__/)
  assert.throws(() => languageDefines('development', with_({ linkServer: 'http://link.example' })), /not https/)
  assert.strictEqual(languageDefines('development', with_({ bootstrapStoreGateway: 'https://g.example/' })).__AD4M_BOOTSTRAP_STORE_GATEWAY__, '"https://g.example"')
})

test('no bootstrap language source hard-codes a backend URL; each takes it from the build', () => {
  const url = new URL('.', import.meta.url)
  for (const language of LANGUAGES) {
    const source = fs.readFileSync(new URL(`${language}/index.ts`, url), 'utf8')
    const build = fs.readFileSync(new URL(`${language}/esbuild.ts`, url), 'utf8')
    assert.doesNotMatch(source, /workers\.dev|link\.ad4m\.dev|coasys\.app/, language)
    assert.match(source, /= .*__AD4M_(LINK_SERVER|BOOTSTRAP_STORE_GATEWAY)__/, language)
    assert.match(build, /define: networkDefines\(\)/, language)
  }
})
