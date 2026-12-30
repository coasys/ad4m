/**
 * The throwaway world of scripts/browser-live.sh: the local universe with two executors of this checkout that
 * share a space over its link server. It is the world of the sync phase of `pnpm local:e2e`, built with the same
 * functions of scripts/local-universe/stack.mjs: `startUniverse` starts the identity store, the identity services'
 * Worker, the mail catcher, the identity site, the link server and the bootstrap store gateway (no hosting index,
 * the captcha off), and `executorWithIdentity` starts each executor with its own `ad4m-custody` and a vouched
 * identity made through the email check. Every service takes a free port, except the gateway, which keeps the fixed
 * port of universes.json (8787): one world at a time per machine. The link server takes a room's creator and a
 * joiner only with a pass of the universe's identity store, and the gateway takes a write only with one; the store
 * gives a pass only to a vouched identity, so an executor with no identity (`agent.generate` alone) cannot share a
 * space here. The browser's scripts/world-write.mjs fills its spaces with the first known link language and the
 * template parameters `uid` and `name`, which the seed's server link language does not take (`SERVER_URL`, `UID`),
 * so the space is made here, with the browser's scripts/shapes.mjs.
 *
 *   AD4M_WORLD     an empty folder, outside the repo; the universe's state folder is its `universe/`
 *   BROWSER_DIR    the browser checkout, whose web/ has @coasys/ad4m installed
 *   AD4M_LOCAL_IDENTITY_SERVICES  the coasys/identity-services checkout (default: ../identity-services of this
 *                  checkout; see scripts/local-universe/README.md)
 *   AD4M_EXECUTOR, AD4M_CUSTODY, AD4M_IDENTITY_STORE, AD4M_TARGET_DIR  the programs, as `findProgram` of stack.mjs
 *                  finds them (default: target/release or target/debug of this checkout)
 *
 *   node scripts/browser-live-world.mjs start | stop
 *
 * `start` writes world.json into the folder, in the shape the browser's scripts/ad4m-world.mjs gives it: `url`,
 * `admin`, `token` (a token that may only read), `write` (one that may write), `me` of the first executor (the
 * page's), `spaces.live` (`uuid`, `url`: a space with a Topic, shared over the link server); and `two` (`url`,
 * `admin`, `me`) of the second, `linkUrl`, and `universe`, the state folder. It stops both custody services before
 * it ends: the identities are made, and the executors keep their agents. `stop` stops every process of the universe,
 * the executors included, through the state record of that folder, and fails when a port is still held.
 */
import { existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs'
import { createRequire } from 'node:module'
import { randomBytes } from 'node:crypto'
import path from 'node:path'

import { freePort } from './local-universe/processes.mjs'
import { executorWithIdentity, findProgram, freePorts, readState, startUniverse, stopFromState } from './local-universe/stack.mjs'

const dir = process.env.AD4M_WORLD
if (!dir) throw new Error('AD4M_WORLD names the folder for the throwaway world')
const file = path.join(dir, 'world.json')
const stateDir = path.join(dir, 'universe')

if (process.argv[2] === 'stop') {
  // The caller removes the folder next, so stop returns only when every process is gone and its port is free.
  const state = readState(JSON.parse(readFileSync(file, 'utf8')).universe)
  const held = state ? await stopFromState(state) : []
  if (held.length) throw new Error(`these ports of the world are still held: ${JSON.stringify(held)}`)
  process.exit(0)
}
if (process.argv[2] !== 'start') throw new Error('usage: browser-live-world.mjs start | stop')

const browserDir = process.env.BROWSER_DIR
if (!browserDir) throw new Error('BROWSER_DIR is needed, see the head of this file')
const { Ad4mClient, Perspective } = createRequire(path.join(path.resolve(browserDir), 'web', 'package.json'))('@coasys/ad4m')
const { ns, shape } = await import(path.join(path.resolve(browserDir), 'scripts', 'shapes.mjs'))
for (const program of ['ad4m-executor', 'ad4m-custody']) {
  if (!findProgram(program)) throw new Error(`no ${program} found: build it, or set AD4M_${program === 'ad4m-executor' ? 'EXECUTOR' : 'CUSTODY'}`)
}
mkdirSync(dir, { recursive: true })
if (existsSync(file) || existsSync(stateDir)) throw new Error(`${dir} is not empty`)
const world = { universe: stateDir }
const save = () => writeFileSync(file, JSON.stringify(world), { mode: 0o600 })
// world.json exists before anything starts, so the caller's `stop` runs and stops the universe,
// also when the start is cut off while it waits for a service.
save()

const universe = await startUniverse({ stateDir, captcha: 'off', skip: ['hosting-index'], ...(await freePorts()) })
const custodies = []
try {
  // Ports picked now, with the universe up: a port that a service holds is not free.
  const taken = new Set()
  const executor = async (name) => {
    const made = await executorWithIdentity(universe, { name, port: await freePort(taken) })
    custodies.push(made.custody)
    const client = new Ad4mClient(made.executor.url, made.executor.adminCredential)
    return { url: made.executor.url, admin: made.executor.adminCredential, client, me: (await client.agent.me()).did }
  }
  const one = await executor('one')
  const two = await executor('two')
  const linkUrl = universe.services['link-server'].url

  // ---- a space shared over the link server, its shapes those of the browser's test spaces (scripts/shapes.mjs) ----

  const space = await one.client.perspective.add('Live')
  await space.registerShapes([shape('Topic', { title: 'text!', notes: 'text' })])
  await space.mutate([{ op: 'create', class: 'Topic', id: `${ns}roof`, values: { title: 'The roof before winter' } }])
  // The server link language of the seed: its room is the UID, its server the SERVER_URL.
  const serverLanguage = (await one.client.runtime.knownLinkLanguageTemplates()).find((t) => t.possibleTemplateParams?.includes('SERVER_URL'))
  if (!serverLanguage) throw new Error('no known link language takes SERVER_URL')
  const lang = await one.client.languages.applyTemplateAndPublish(serverLanguage.address, JSON.stringify({ SERVER_URL: linkUrl, UID: randomBytes(8).toString('hex'), name: 'Live' }))
  const sharedUrl = await one.client.neighbourhood.publishFromPerspective(space.uuid, lang.address, new Perspective([]))

  // ---- the tokens of the page: one that may only read, one that may read and write, as the page asks for them at its door ----

  const may = (domain, can = ['READ']) => ({ with: { domain, pointers: ['*'] }, can })
  const grant = async (appDesc, capabilities) => {
    const auth = { appName: 'Coasys Browser', appDesc, appDomain: 'browser.coasys.org', capabilities }
    const requestId = await one.client.agent.requestCapability(auth)
    return one.client.agent.generateJwt(requestId, await one.client.agent.permitCapability(JSON.stringify({ requestId, auth })))
  }
  const token = await grant('Shows this agent’s spaces, read only', [may('agent'), may('perspective', ['READ', 'SUBSCRIBE'])])
  const write = await grant('Reads and writes', [may('agent'), may('perspective', ['READ', 'SUBSCRIBE', 'CREATE', 'UPDATE', 'DELETE']), may('neighbourhood', ['READ', 'UPDATE'])])
  Object.assign(world, { url: one.url, admin: one.admin, token, write, me: one.me, spaces: { live: { uuid: space.uuid, url: sharedUrl } }, two: { url: two.url, admin: two.admin, me: two.me }, linkUrl })
  save()
  console.log(`${one.url} (${one.me}) and ${two.url} (${two.me}), links over ${linkUrl}`)
  one.client.close()
  two.client.close()
} finally {
  for (const custody of custodies) await custody.stop()
}
process.exit(0)
