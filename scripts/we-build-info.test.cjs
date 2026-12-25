// node --test scripts/we-build-info.test.cjs
const assert = require('node:assert')
const { execFileSync } = require('node:child_process')
const fs = require('node:fs')
const os = require('node:os')
const path = require('node:path')
const { test } = require('node:test')

const script = path.join(__dirname, 'we-build-info.cjs')
const AD4M_SHA = 'a'.repeat(40)
const WE_SHA = 'b'.repeat(40)

function fixture() {
  const we = fs.mkdtempSync(path.join(os.tmpdir(), 'we-build-info-'))
  const dist = path.join(we, 'apps/we-web/dist')
  fs.mkdirSync(dist, { recursive: true })
  fs.writeFileSync(path.join(we, 'package.json'), JSON.stringify({ version: '1.2.3' }))
  fs.writeFileSync(path.join(dist, 'index.html'), '<html><head><title>x</title></head><body></body></html>')
  return { we, dist }
}

test('writes build-info.json and the provenance tag of the page', () => {
  const { we, dist } = fixture()
  execFileSync(process.execPath, [script, we], { env: { ...process.env, AD4M_SHA, WE_SHA }, stdio: 'pipe' })
  const info = JSON.parse(fs.readFileSync(path.join(dist, 'build-info.json'), 'utf8'))
  assert.strictEqual(info.weVersion, '1.2.3')
  assert.strictEqual(info.ad4mSha, AD4M_SHA)
  assert.strictEqual(info.weCommit, WE_SHA)
  const html = fs.readFileSync(path.join(dist, 'index.html'), 'utf8')
  const summary = `WE 1.2.3 (coasys/we@${WE_SHA.slice(0, 9)}), built with coasys/ad4m@${AD4M_SHA.slice(0, 9)}`
  assert.ok(html.includes(`<meta name="we:ad4m-build" content="${summary}">`))
  assert.ok(html.includes('console.info') && html.indexOf('console.info') < html.indexOf('</head>'))
})

test('fails without the two commits, and on a page with no head', () => {
  const { we, dist } = fixture()
  assert.throws(() => execFileSync(process.execPath, [script, we], { env: { ...process.env, AD4M_SHA: '', WE_SHA }, stdio: 'pipe' }))
  fs.writeFileSync(path.join(dist, 'index.html'), '<html></html>')
  assert.throws(() => execFileSync(process.execPath, [script, we], { env: { ...process.env, AD4M_SHA, WE_SHA }, stdio: 'pipe' }))
})
