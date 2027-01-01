import assert from 'node:assert/strict'
import { execFileSync } from 'node:child_process'
import { mkdtempSync, writeFileSync } from 'node:fs'
import { tmpdir } from 'node:os'
import path from 'node:path'
import test from 'node:test'
import { fileURLToPath } from 'node:url'
import { relayConfig } from './relay-config.mjs'

const HERE = path.dirname(fileURLToPath(import.meta.url))
const SCRIPT = path.join(HERE, 'relay-config.mjs')
const KEY = 'z6MkqKssg6vN33QzZxxa2uAoFk7QCtoHgCtYk6QJDSeKobBN'
const dir = mkdtempSync(path.join(tmpdir(), 'relay-config-'))

/** A wrangler.toml whose [env.u] has these vars. */
function config(vars, name = 'wrangler.toml') {
  const file = path.join(dir, `${Math.random().toString(36).slice(2)}-${name}`)
  const body = Object.entries(vars).map(([key, value]) => `${key} = ${JSON.stringify(value)}`).join(', ')
  writeFileSync(file, `name = "relay-login-local"\nmain = "src/index.js"\ncompatibility_date = "2026-12-01"\n\n[env.u]\nname = "relay-login-u"\nvars = { ${body} }\n`)
  return file
}

test('staging of this repo deploys its relay', () => {
  const relay = relayConfig('staging')
  assert.equal(relay.host, 'turn-staging.coasys.app')
  assert.equal(relay.tlsPort, 443)
  assert.deepEqual(relay.urls, ['turn:turn-staging.coasys.app:3478?transport=udp', 'turns:turn-staging.coasys.app:443?transport=tcp'])
})

test('production of this repo is refused until its identity store has keys', () => {
  // universes.json: production's identityStore.keys is empty, so its STORE_KEYS is too.
  assert.throws(() => relayConfig('production'), /no STORE_KEYS/)
})

test('the host and the port of the turns: URL', () => {
  const relay = relayConfig('u', config({
    STORE_KEYS: KEY,
    TURN_URLS: 'turn:turn.example.org:3478?transport=udp, turns:turn.example.org:8443?transport=tcp',
  }))
  assert.equal(relay.host, 'turn.example.org')
  assert.equal(relay.tlsPort, 8443)
  assert.deepEqual(relay.storeKeys, [KEY])
  // The default port of turns: is 5349 (RFC 7065).
  assert.equal(relayConfig('u', config({ STORE_KEYS: KEY, TURN_URLS: 'turns:turn.example.org' })).tlsPort, 5349)
})

test('a universe whose relay login would answer nothing useful is refused', () => {
  const cases = [
    [{ TURN_URLS: 'turns:turn.example.org:443' }, /no STORE_KEYS/],
    [{ STORE_KEYS: ' , ', TURN_URLS: 'turns:turn.example.org:443' }, /no STORE_KEYS/],
    [{ STORE_KEYS: KEY }, /no TURN_URLS/],
    [{ STORE_KEYS: KEY, TURN_URLS: ' ' }, /no TURN_URLS/],
    [{ STORE_KEYS: KEY, TURN_URLS: 'turn:turn.example.org:3478' }, /one turns: URL, not 0/],
    [{ STORE_KEYS: KEY, TURN_URLS: 'turns:turn.example.org:443,turns:turn.example.org:5349' }, /one turns: URL, not 2/],
    [{ STORE_KEYS: KEY, TURN_URLS: 'turn:a.example.org:3478,turns:b.example.org:443' }, /name 2 hosts/],
    [{ STORE_KEYS: KEY, TURN_URLS: 'turns:203.0.113.7:443' }, /not a turn: or turns: URL with a host name/],
    [{ STORE_KEYS: KEY, TURN_URLS: 'https://turn.example.org' }, /not a turn: or turns: URL/],
    [{ STORE_KEYS: KEY, TURN_URLS: 'turns:turn.example.org:99999' }, /no valid port/],
    [{ STORE_KEYS: KEY, TURN_URLS: 'turns:turn.example.org:443;rm' }, /not a turn: or turns: URL/],
  ]
  for (const [vars, error] of cases) assert.throws(() => relayConfig('u', config(vars)), error, JSON.stringify(vars))
})

test('the command prints the GitHub outputs, or an ::error:: line and exit 1', () => {
  const good = config({ STORE_KEYS: KEY, TURN_URLS: 'turn:turn.example.org:3478,turns:turn.example.org:443' })
  assert.equal(execFileSync(process.execPath, [SCRIPT, 'u', good], { encoding: 'utf8' }), 'host=turn.example.org\ntls-port=443\n')
  const bad = config({ STORE_KEYS: KEY })
  assert.throws(
    () => execFileSync(process.execPath, [SCRIPT, 'u', bad], { encoding: 'utf8', stdio: 'pipe' }),
    (error) => error.status === 1 && /^::error::.*no TURN_URLS/.test(error.stdout),
  )
})
