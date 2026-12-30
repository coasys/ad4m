/**
 * The page of the Coasys browser reaches an executor: it is opened headless against a running
 * executor, by the address and the read token in the fragment of the checks build (`#ad4m=<url>&token=<token>`,
 * web/src/ad4m/door.ts of the browser). It passes when the page settles, its connection to the
 * executor carries frames in both directions, the executor answers a call of the page with a result,
 * and the page logged no error.
 *
 *   node scripts/browser-smoke.mjs <browser checkout> <port of the served checks build> <world folder>
 *
 * The world folder is the one the browser's scripts/ad4m-world.mjs started an executor in
 * (world.json holds its address and token). The page is served by the browser's scripts/serve.sh.
 * Used by scripts/browser-live.sh.
 */
import { existsSync, readFileSync } from 'node:fs'
import { createRequire } from 'node:module'
import path from 'node:path'

const [browserDir, port, worldDir] = process.argv.slice(2)
if (!browserDir || !Number(port) || !worldDir) {
  console.error('usage: browser-smoke.mjs <browser checkout> <port> <world folder>')
  process.exit(2)
}
const { chromium } = createRequire(path.join(path.resolve(browserDir), 'web', 'package.json'))('playwright')
const world = JSON.parse(readFileSync(path.join(worldDir, 'world.json'), 'utf8'))
if (!world.url || !world.token) throw new Error(`${worldDir}/world.json holds no address and token`)
const executorHost = new URL(world.url).host

// The browser's own checks use the same Chrome: CHROME, or the one the system has.
const executablePath = [process.env.CHROME, '/usr/bin/chromium', '/opt/google/chrome/google-chrome'].find((p) => p && existsSync(p))
const browser = await chromium.launch({ executablePath, args: ['--use-gl=angle', '--use-angle=gl-egl', '--ignore-gpu-blocklist'] })
const problems = []
try {
  const page = await browser.newPage({ viewport: { width: 1280, height: 800 } })
  page.on('pageerror', (e) => problems.push(`page error: ${e}`))
  page.on('console', (m) => m.type() === 'error' && problems.push(`console error: ${m.text()}`))
  // The page's token is the read one, so the executor may refuse a call of the page that needs more: that is
  // the page's to handle, and a note here. The page must get answers to its calls.
  const wire = { sent: 0, received: 0, answered: 0 }
  const refused = []
  page.on('websocket', (ws) => {
    if (new URL(ws.url()).host !== executorHost) return
    ws.on('framesent', () => wire.sent++)
    ws.on('framereceived', (f) => {
      wire.received++
      try {
        const body = JSON.parse(f.payload)
        if (body && typeof body === 'object' && body.error) refused.push(JSON.stringify(body.error).slice(0, 200))
        else if (body && typeof body === 'object' && 'result' in body) wire.answered++
      } catch {
        // A frame that is not JSON is not an answer to a call.
      }
    })
  })
  // A failed goto reports its address: keep the token out of the log.
  await page.goto(`http://127.0.0.1:${port}/#ad4m=${world.url}&token=${world.token}`).catch((e) => {
    throw new Error(String(e.message).split(world.token).join('<token>'))
  })
  await page.waitForFunction(() => window.browser?.plane.settled(), null, { timeout: 60000 })
  // The page asked the executor and got answers: the connection is its first call.
  const deadline = Date.now() + 30000
  while ((wire.sent === 0 || wire.received === 0) && Date.now() < deadline) await new Promise((r) => setTimeout(r, 100))
  if (wire.sent === 0) problems.push(`the page sent nothing to ${executorHost}`)
  if (wire.received === 0) problems.push(`${executorHost} sent the page nothing`)
  while (wire.answered === 0 && Date.now() < deadline) await new Promise((r) => setTimeout(r, 100))
  if (wire.answered === 0) problems.push(`${executorHost} answered no call of the page with a result`)
  console.log(`frames to the executor: ${wire.sent}, from it: ${wire.received}, results: ${wire.answered}, refused: ${refused.length}`)
  for (const r of new Set(refused)) console.log(`note the executor refused a call: ${r}`)
} finally {
  await browser.close()
}
if (problems.length) {
  console.error(problems.map((p) => `FAIL ${p}`).join('\n'))
  process.exit(1)
}
console.log('ok   the page reached the executor, and logged no error')
