// node --test scripts/link-we.test.cjs
const assert = require('node:assert')
const { execFileSync } = require('node:child_process')
const fs = require('node:fs')
const os = require('node:os')
const path = require('node:path')
const { test } = require('node:test')

const { link, check } = require('./link-we.cjs')

/** A WE checkout with one package depending on `deps`, installed from "npm", and an ad4m root. */
function fixture(deps) {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'link-we-'))
  const we = path.join(dir, 'we')
  const root = path.join(dir, 'ad4m')
  const app = path.join(we, 'apps/app')
  for (const folder of ['core', 'connect-lib', 'identity-wasm']) fs.mkdirSync(path.join(root, folder), { recursive: true })
  fs.mkdirSync(path.join(app, 'node_modules/@coasys'), { recursive: true })
  fs.writeFileSync(path.join(app, 'package.json'), JSON.stringify({ devDependencies: deps }))
  for (const [name, spec] of Object.entries(deps)) {
    if (spec.startsWith('workspace:')) continue
    const published = path.join(we, 'node_modules/.pnpm', name.replace('/', '+'))
    fs.mkdirSync(published, { recursive: true })
    fs.symlinkSync(published, path.join(app, 'node_modules', name), 'dir')
  }
  execFileSync('git', ['-C', we, 'init', '-q'])
  execFileSync('git', ['-C', we, 'add', 'apps/app/package.json'])
  return { we, root, installed: (name) => path.join(app, 'node_modules', name) }
}

test('links every @coasys dependency to the in-tree package', () => {
  const { we, root, installed } = fixture({
    '@coasys/ad4m': '*',
    '@coasys/connect': '*',
    '@coasys/identity-wasm': '*',
  })
  assert.throws(() => check(we, root), /@coasys\/ad4m resolves to/)
  link(we, root)
  check(we, root)
  assert.equal(fs.realpathSync(installed('@coasys/ad4m')), fs.realpathSync(path.join(root, 'core')))
  assert.equal(fs.realpathSync(installed('@coasys/connect')), fs.realpathSync(path.join(root, 'connect-lib')))
  assert.equal(
    fs.realpathSync(installed('@coasys/identity-wasm')),
    fs.realpathSync(path.join(root, 'identity-wasm')),
  )
})

test('leaves a WE workspace package named @coasys alone', () => {
  const { we, root } = fixture({ '@coasys/ad4m': '*', '@coasys/identity-portal': 'workspace:*' })
  link(we, root)
  check(we, root)
})

test('fails on an @coasys package ad4m has no source for', () => {
  const { we, root } = fixture({ '@coasys/other': '*' })
  assert.throws(() => link(we, root), /@coasys\/other has no in-tree package/)
})

test('fails when a dependency is not installed', () => {
  const { we, root, installed } = fixture({ '@coasys/ad4m': '*' })
  fs.unlinkSync(installed('@coasys/ad4m'))
  assert.throws(() => link(we, root), /is not installed/)
})

test('fails when no WE package depends on ad4m', () => {
  const { we, root } = fixture({})
  assert.throws(() => link(we, root), /depends on an @coasys package/)
})
