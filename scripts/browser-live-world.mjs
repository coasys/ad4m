/**
 * The throwaway world of scripts/browser-live.sh: two executors of this checkout that share their
 * profiles through a folder (as tests/js/utils/sharedStores.ts does), the local universe's bootstrap
 * store gateway, which holds their languages and neighbourhoods (startGateway of
 * scripts/local-universe/stack.mjs, on the fixed port of universes.json: one world at a time per
 * machine), and a link server between them, on 127.0.0.1, with their data in one folder. The browser's own
 * scripts/ad4m-world.mjs starts one executor and cannot share a store with a second, so the two
 * executors are started here. The browser's scripts/world-write.mjs fills its spaces with the first
 * known link language and the template parameters `uid` and `name`, which the seed's server link
 * language does not take (`SERVER_URL`, `UID`), so the space is made here, with the browser's
 * scripts/shapes.mjs.
 *
 *   AD4M_WORLD     an empty folder, outside the repo
 *   AD4M_EXECUTOR  the built ad4m-executor
 *   AD4M_LINKS     the built link server, link-server/dist/index.js
 *   BROWSER_DIR    the browser checkout, whose web/ has @coasys/ad4m installed
 *   AD4M_LOCAL_IDENTITY_SERVICES  the coasys/identity-services checkout whose wrangler runs the gateway
 *                  (default: ../identity-services of this checkout; see scripts/local-universe/README.md)
 *   AD4M_PORT      the first of five ports (default 14180): the first executor, its SFU port, the second
 *                  executor, its SFU port, the link server (the fifth)
 *
 *   node scripts/browser-live-world.mjs start | stop
 *
 * `start` writes world.json into the folder, in the shape ad4m-world.mjs gives it: `url`, `admin`,
 * `token` (a token that may only read), `write` (one that may write), `me` of the first executor (the
 * page's), `spaces.live` (`uuid`, `url`: a space with a Topic, shared over the link server); and `two`
 * (`url`, `admin`, `me`) of the second, and `linkUrl`. `stop` ends what `start` started, by pid and start time,
 * and the gateway through the state record of its folder (`gateway/`).
 */
import { spawn, execFileSync } from 'node:child_process'
import { randomBytes } from 'node:crypto'
import { existsSync, mkdirSync, openSync, readFileSync, writeFileSync } from 'node:fs'
import { createRequire } from 'node:module'
import path from 'node:path'

import { isPortFree, portOwner } from './local-universe/processes.mjs'
import { createContext, readState, startGateway, stopFromState } from './local-universe/stack.mjs'

const dir = process.env.AD4M_WORLD
if (!dir) throw new Error('AD4M_WORLD names the folder for the throwaway world')
const file = path.join(dir, 'world.json')
const gatewayState = path.join(dir, 'gateway')
const wait = (ms) => new Promise((r) => setTimeout(r, ms))
/** When a process started, in the kernel's ticks: a pid can be another process by now, its start time then is another too. */
const startOf = (pid) => (existsSync(`/proc/${pid}/stat`) ? readFileSync(`/proc/${pid}/stat`, 'utf8').split(') ')[1].split(' ')[19] : undefined)

if (process.argv[2] === 'stop') {
  // The caller removes the folder next, so stop waits until the processes are gone: an executor
  // takes a few seconds to shut down. One that is still there after 15 s is killed.
  const ours = JSON.parse(readFileSync(file, 'utf8')).pids.filter(([pid, since]) => startOf(pid) === since)
  for (const [pid] of ours) process.kill(pid, 'SIGTERM')
  const alive = () => ours.filter(([pid, since]) => startOf(pid) === since)
  for (const end = Date.now() + 15_000; alive().length && Date.now() < end; ) await wait(100)
  for (const [pid] of alive()) process.kill(pid, 'SIGKILL')
  for (const end = Date.now() + 5_000; alive().length && Date.now() < end; ) await wait(100)
  if (alive().length) throw new Error(`these processes of the world did not end: ${alive().map(([pid]) => pid).join(' ')}`)
  const gateway = readState(gatewayState)
  const held = gateway ? await stopFromState(gateway) : []
  if (held.length) throw new Error(`the gateway did not free its port: ${JSON.stringify(held)}`)
  process.exit(0)
}
if (process.argv[2] !== 'start') throw new Error('usage: browser-live-world.mjs start | stop')

const { AD4M_EXECUTOR: bin, AD4M_LINKS: links, BROWSER_DIR: browserDir } = process.env
if (!bin || !links || !browserDir) throw new Error('AD4M_EXECUTOR, AD4M_LINKS and BROWSER_DIR are needed, see the head of this file')
const { Ad4mClient } = createRequire(path.join(path.resolve(browserDir), 'web', 'package.json'))('@coasys/ad4m')
const first = Number(process.env.AD4M_PORT ?? 14180)
if (existsSync(path.join(dir, 'one'))) throw new Error(`${dir} is not empty`)
const world = { pids: [] }
const save = () => writeFileSync(file, JSON.stringify(world), { mode: 0o600 })
const started = (child) => {
  child.unref()
  world.pids.push([child.pid, startOf(child.pid)])
  save()
  return child
}
const log = (name) => openSync(path.join(dir, `${name}.log`), 'w', 0o600)
const poll = async (f, ms) => {
  for (const t = Date.now(); Date.now() - t < ms; await wait(100)) if (await f()) return true
  return false
}

// ---- what the executors share: profiles, as a folder (languages and neighbourhoods are in the gateway) ----

/** The settings file an executor reads when it loads a language: a `storagePath` makes the local agent language keep its records in a folder. */
function share(data) {
  const { agentLanguage } = JSON.parse(readFileSync(path.join(data, 'mainnet_seed.seed'), 'utf8'))
  const shared = path.join(dir, 'shared', 'profiles')
  mkdirSync(shared, { recursive: true })
  const at = path.join(data, 'ad4m', 'languages', agentLanguage)
  mkdirSync(at, { recursive: true })
  writeFileSync(path.join(at, 'settings.json'), JSON.stringify({ storagePath: shared }))
}

async function executor(name, port) {
  const data = path.join(dir, name)
  mkdirSync(data, { recursive: true })
  const admin = randomBytes(24).toString('hex')
  const env = { ...process.env, HOME: data, AD4M_UNIVERSE: 'local', RUST_LOG: 'info', XDG_DATA_HOME: path.join(data, 'xdg'), AD4M_ADMIN_CREDENTIAL: admin }
  for (const k of ['AD4M_PORT', 'AD4M_WORLD', 'AD4M_EXECUTOR', 'AD4M_LINKS', 'BROWSER_DIR']) delete env[k]
  execFileSync(bin, ['init', '--data-path', data, '--universe', 'local'], { env, stdio: 'ignore' })
  share(data)
  // A config file, so that the node's settings can be written, as ad4m-world.mjs of the browser does.
  writeFileSync(path.join(dir, `${name}-config.json`), JSON.stringify({ local_ai_autostart: false, mcp_port: port + 1000 }), { mode: 0o600 })
  const out = log(name)
  const args = ['run', '--config', path.join(dir, `${name}-config.json`), '--app-data-path', data, '--port', String(port), '--language-language-only', 'false', '--run-dapp-server', 'false', '--run-holochain', 'false', '--enable-mcp', 'false', '--sfu-bind-addr', '127.0.0.1', '--sfu-udp-port', String(port + 1), '--log-dir', path.join(dir, `${name}-log`)]
  const child = started(spawn(bin, args, { cwd: dir, env, stdio: ['ignore', out, out], detached: true }))
  // The executor says so on its stdout, or in its own log file when it is given a folder for it.
  const up = () => [path.join(dir, `${name}.log`), path.join(dir, `${name}-log`, 'executor-0.log')].some((f) => existsSync(f) && readFileSync(f, 'utf8').includes('API server starting on'))
  if (!(await poll(() => child.exitCode !== null || up(), 300_000)) || child.exitCode !== null) throw new Error(`${name} did not start, see ${dir}/${name}.log`)
  const url = `http://127.0.0.1:${port}`
  const client = new Ad4mClient(url, admin)
  await client.agent.generate('throwaway')
  return { url, admin, client, pid: child.pid, me: (await client.agent.me()).did }
}

// ---- the gateway, the link server, then the two executors ----

// The gateway's port is that of universes.json; a gateway already there would answer for this one.
const ctx = createContext({ stateDir: gatewayState, skip: ['hosting-index'] })
if (!(await isPortFree(ctx.ports.gateway))) throw new Error(`port ${ctx.ports.gateway} (the gateway) is held by ${portOwner(ctx.ports.gateway) ?? 'a process this user cannot see'}`)
mkdirSync(gatewayState, { recursive: true, mode: 0o700 })
// world.json exists before the gateway starts, so the caller's `stop` runs and stops the gateway too,
// also when the start is cut off while it waits for the gateway.
save()
await startGateway(ctx)

const linkUrl = `http://127.0.0.1:${first + 4}`
if (await fetch(`${linkUrl}/health`).then((r) => r.ok, () => false)) throw new Error(`something answers at ${linkUrl} already`)
started(spawn(process.execPath, [links, '--host', '127.0.0.1', '--port', String(first + 4), '--data', path.join(dir, 'links')], { detached: true, cwd: dir, env: { ...process.env, AUTO_ADMIT: 'true' }, stdio: ['ignore', log('links'), log('links-errors')] }))
if (!(await poll(() => fetch(`${linkUrl}/health`).then((r) => r.ok, () => false), 20_000))) throw new Error(`the link server did not start, see ${dir}/links-errors.log`)

const one = await executor('one', first)
const two = await executor('two', first + 2)

// ---- a space shared over the link server, its shapes those of the browser's test spaces (scripts/shapes.mjs) ----

const { Perspective } = createRequire(path.join(path.resolve(browserDir), 'web', 'package.json'))('@coasys/ad4m')
const { ns, shape } = await import(path.join(path.resolve(browserDir), 'scripts', 'shapes.mjs'))
const space = await one.client.perspective.add('Live')
await space.registerShapes([shape('Topic', { title: 'text!', notes: 'text' })])
await space.mutate([{ op: 'create', class: 'Topic', id: `${ns}roof`, values: { title: 'The roof before winter' } }])
// The server link language of the seed is the first template: its room is the UID, its server the SERVER_URL.
const [serverLanguage] = await one.client.runtime.knownLinkLanguageTemplates()
if (!serverLanguage.possibleTemplateParams.includes('SERVER_URL')) throw new Error(`the first known link language is no server language: ${JSON.stringify(serverLanguage)}`)
const lang = await one.client.languages.applyTemplateAndPublish(serverLanguage.address, JSON.stringify({ SERVER_URL: linkUrl, UID: randomBytes(8).toString('hex'), name: 'Live' }))
const sharedUrl = await one.client.neighbourhood.publishFromPerspective(space.uuid, lang.address, new Perspective([]))

// ---- the tokens of the page: one that may only read, one that may read and write, as the page asks for them at its door ----

const may = (domain, can = ['READ']) => ({ with: { domain, pointers: ['*'] }, can })
async function grant(appDesc, capabilities) {
  const auth = { appName: 'Coasys Browser', appDesc, appDomain: 'browser.coasys.org', capabilities }
  const requestId = await one.client.agent.requestCapability(auth)
  return one.client.agent.generateJwt(requestId, await one.client.agent.permitCapability(JSON.stringify({ requestId, auth })))
}
const token = await grant('Shows this agent’s spaces, read only', [may('agent'), may('perspective', ['READ', 'SUBSCRIBE'])])
const write = await grant('Reads and writes', [may('agent'), may('perspective', ['READ', 'SUBSCRIBE', 'CREATE', 'UPDATE', 'DELETE']), may('neighbourhood', ['READ', 'UPDATE'])])
Object.assign(world, { url: one.url, pid: one.pid, admin: one.admin, token, write, me: one.me, spaces: { live: { uuid: space.uuid, url: sharedUrl } }, two: { url: two.url, admin: two.admin, me: two.me }, linkUrl })
save()
console.log(`${one.url} and ${two.url}, links over ${linkUrl}`)
one.client.close()
two.client.close()
process.exit(0)
