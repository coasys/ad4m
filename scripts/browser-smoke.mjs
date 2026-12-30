/**
 * The page of the Coasys browser against the executors of this checkout, in two parts. The world is the
 * one of scripts/browser-live-world.mjs: the local universe, with a first executor, a second one (each with
 * a vouched identity) and its link server between them.
 * The page and its helpers come from the browser's own scripts/lib.mjs.
 *
 * 1. The page reaches an executor: it is opened headless against the first one, by the address and the
 *    read token in the fragment of the checks build (`#ad4m=<url>&token=<token>`, web/src/ad4m/door.ts of
 *    the browser). It passes when the page settles, its connection to the executor carries frames in both
 *    directions, the executor answers a call of the page with a result, and the page logged no error.
 * 2. The page writes, and the write stays and travels: the second executor joins the space the first one
 *    shares over the link server and gets its record; the page, with a token that may write, makes a
 *    record in the circle of that space the way the browser's scripts/check-write.mjs does (a press on the
 *    empty circle, the words, Enter). It passes when the page sent a `perspective.mutate`, the first
 *    executor has the record, the page shows it again after a reload, the second executor has it too, and
 *    the page logged no error.
 *
 *   node scripts/browser-smoke.mjs <browser checkout> <port of the served checks build> <world folder>
 *
 * The page is served by the browser's scripts/serve.sh (the page built with VITE_CHECKS=1, which connects to the address in the fragment). Used by scripts/browser-live.sh.
 */
import { readFileSync } from 'node:fs'
import path from 'node:path'

const [browserDir, port, worldDir] = process.argv.slice(2)
if (!browserDir || !Number(port) || !worldDir) {
  console.error('usage: browser-smoke.mjs <browser checkout> <port> <world folder>')
  process.exit(2)
}
// The browser's lib.mjs reads the port of the page when it is loaded.
process.env.PORT = port
const { Ad4mClient, launch, person, poll, sourceOf } = await import(path.join(path.resolve(browserDir), 'scripts', 'lib.mjs'))
const world = JSON.parse(readFileSync(path.join(worldDir, 'world.json'), 'utf8'))
if (!world.url || !world.token || !world.write || !world.two || !world.spaces?.live) throw new Error(`${worldDir}/world.json is not the world of browser-live-world.mjs`)
const executorHost = new URL(world.url).host
const problems = []
const ok = (what) => console.log(`ok   ${what}`)

const browser = await launch()
try {
  // ---- 1. the read token: the page connects and is answered ----
  {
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
    await page.close()
    if (!problems.length) ok('the page reached the executor, and logged no error')
  }

  // ---- 2. the write token: the page writes, the write stays over a reload and reaches the second executor ----
  const live = world.spaces.live
  const TEXT = `A shed for the bicycles ${Date.now()}`
  const titles = (client, uuid) => client.perspective.modelQuery(uuid, 'work://Topic', '{}').then((r) => JSON.parse(JSON.stringify(r)).instances.map((i) => i.title), () => [])
  const first = new Ad4mClient(world.url, world.admin)
  const second = new Ad4mClient(world.two.url, world.two.admin)
  const joined = (await second.neighbourhood.joinFromUrl(live.url)).uuid
  // The second executor has the space as the first one made it before anything is written: the way over the link server works.
  if (await poll(async () => (await titles(second, joined)).includes('The roof before winter'), 60_000)) ok('the second executor joined the shared space and has its record')
  else problems.push('the second executor did not get the record of the shared space over the link server')

  const S = sourceOf(world, live.uuid)
  const a = await person(await browser.newContext({ viewport: { width: 1600, height: 900 } }), { url: world.url, token: world.write })
  await a.go(`${S}|`, `${S}|Topic`)
  await a.tap(`${S}|Topic/+create`)
  await a.type(TEXT)
  if (a.writes() > 0) ok('the page sent a write (perspective.mutate)')
  else problems.push('the page sent no perspective.mutate')
  if (await poll(async () => (await titles(first, live.uuid)).includes(TEXT), 30_000)) ok('the first executor has what the page wrote')
  else problems.push(`the first executor has no Topic "${TEXT}" after the page wrote it`)

  await a.page.reload()
  const shown = await a.page
    .waitForFunction(([id, text]) => window.browser?.world.has(id) && window.browser.world.links(id).some((l) => window.browser.world.label(l.child).name === text), [`${S}|Topic`, TEXT], { timeout: 60_000 })
    .then(() => true, () => false)
  if (shown) ok('after a reload the page shows what it wrote')
  else problems.push('after a reload the page does not show what it wrote')

  if (await poll(async () => (await titles(second, joined)).includes(TEXT), 60_000)) ok('the second executor has what the page wrote')
  else problems.push(`the second executor has no Topic "${TEXT}" over the link server`)

  if (a.errors.length) problems.push(`the page logged: ${a.errors.join('; ')}`)
  first.close()
  second.close()
} finally {
  await browser.close()
}
if (problems.length) {
  console.error(problems.map((p) => `FAIL ${p}`).join('\n'))
  process.exit(1)
}
console.log('ok   the write of the page stayed over a reload and reached the second executor')
