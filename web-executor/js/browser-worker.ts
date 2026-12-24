// The web executor's dedicated Worker in a browser (started by browser.ts as a module Worker).
// It loads the browser glue from web-executor/pkg/web (`bash scripts/web-executor/build.sh web`).
// browser.ts names the executor in its first message, `{op: 'identity', name, persist}` (a bundler
// needs constant Worker options, so they cannot carry it); a Worker `name` with the same JSON is
// the fallback. `{"name": "<executor name>", "persist": true}` restores the core's files from the
// IndexedDB database of that name, writes them through to it and opens the OPFS database of that name (`identity.ts`); `"persist": false` keeps both
// in memory. `"assets"` is the real URL of each file this script sits next to, for when
// the script itself is a blob: URL (a package or cross-origin worker.js runs from one): a blob:
// URL is no base, so each Wasm URL goes to its init explicitly and the `ad4m:host` shim is made
// per language (worker-assets.ts).

import init, * as glue from '../pkg/web/web_executor.js'
import { serveCore, consoleTail, type WebExecutorCore } from './worker.ts'
import { indexedDbFileStore, type FileStore } from './file-store.ts'
import { DEFAULT_EXECUTOR_NAME, executorNames } from './identity.ts'
import { installBrotliShim } from './brotli-shim.ts'
import { BROTLI_WASM_FILE, EXECUTOR_WASM_FILE, setWorkerAssets } from './worker-assets.ts'

const scope = self as unknown as {
  name: string
  fetch: typeof fetch
  postMessage(message: unknown): void
  addEventListener(type: string, listener: (event: any) => void): void
  removeEventListener(type: string, listener: (event: any) => void): void
  close(): void
}

// The name browser.ts gave the Worker (defaults when it is not ours).
const workerName: { name?: string; persist?: boolean; assets?: Record<string, string> } = (() => {
  try { return JSON.parse(scope.name || '{}') } catch { return {} }
})()
const assets = setWorkerAssets(workerName.assets)

// Every line this Worker writes to the console, kept (bounded), for Connect's
// "Copy diagnostics". Installed before anything logs: the Wasm load's lines land too.
const logTail = consoleTail()

// The languages run in this Worker's global scope. Without native brotli in CompressionStream
// (Chromium), they get the Wasm one (brotli-shim.ts), loaded on the first brotli stream only.
// brotli-wasm's web glue (not its index, whose init() resolves the Wasm against
// import.meta.url) gets the Wasm URL explicitly.
installBrotliShim(globalThis as never, async () => {
  const brotli = await import('./node_modules/brotli-wasm/pkg.web/brotli_wasm.js')
  await brotli.default(assets.url(BROTLI_WASM_FILE, () => new URL(BROTLI_WASM_FILE, import.meta.url)))
  return brotli as never
})

/** How long a Worker waits for the previous one's storage lock before its boot fails. */
const STORAGE_WAIT_MS = 30_000

/**
 * One Worker at a time opens a store (OPFS SAHPool: one owner; the file store: one snapshot
 * writer). The Worker holds this lock until it is gone; the browser lets go of it only when the
 * Worker ended, and with it its OPFS handles. The next leader's Worker waits for it here, so it
 * never opens the store while the previous Worker still holds it, whatever the tab lock did.
 *
 * It is never stolen: a steal does not stop the previous Worker or release its handles, so the
 * new one would boot beside a live writer. On a takeover (multitab.ts) the previous Worker is
 * asked to step down over its own BroadcastChannel; it quiesces, flushes and closes, which
 * releases the lock. If it has not after `waitMs` (a frozen page whose Worker cannot run), this
 * boot fails with that reason — the executor reports unavailable rather than serving a fresh
 * database beside the old one.
 */
async function holdStorageLock(lockName: string, waitMs = STORAGE_WAIT_MS): Promise<void> {
  const locks = (globalThis as { navigator?: { locks?: { request: Function } } }).navigator?.locks
  if (!locks) return
  const abort = new AbortController()
  let granted = false
  const got = new Promise<void>((resolve, reject) => {
    void locks.request(lockName, { mode: 'exclusive', signal: abort.signal }, () => {
      granted = true
      resolve()
      return new Promise<never>(() => {})
    }).catch(reject)
  })
  const warn = setTimeout(() => {
    if (!granted) console.warn('[ad4m boot] waiting for the previous executor to release its storage')
  }, 4000)
  let timer: ReturnType<typeof setTimeout> | undefined
  const timedOut = new Promise<never>((_, reject) => {
    timer = setTimeout(() => {
      abort.abort()
      reject(new Error(
        `the executor's storage is still held by a previous Worker after ${Math.round(waitMs / 1000)} s ` +
        '(a frozen or unresponsive tab?): not opening a second writer',
      ))
    }, waitMs)
  })
  try {
    await Promise.race([got, timedOut])
  } finally {
    clearTimeout(timer)
    clearTimeout(warn)
  }
}

// The identity message comes first, before anything the core sees: this listener is the first one.
let identity: { name?: unknown; persist?: unknown } | null = null
let resolveIdentityReady!: () => void
const identityReady = new Promise<void>((resolve) => { resolveIdentityReady = resolve })
scope.addEventListener('message', (event) => {
  if (event.data?.op !== 'identity') return
  identity = event.data
  resolveIdentityReady()
  event.stopImmediatePropagation()
})

// `{name, persist}` the executor was opened under: the identity message's, else the Worker
// `name`'s JSON, else the defaults. `opened`, the storage lock and the channel all take this
// one answer, so the early store read names the same store the boot restores.
async function resolvedIdentity(): Promise<{ name: string; persist: boolean }> {
  await identityReady
  const named = identity ?? workerName
  return {
    name: typeof named.name === 'string' ? named.name : DEFAULT_EXECUTOR_NAME,
    persist: named.persist !== false,
  }
}

// The agent file's path on the core's virtual fs (rust-executor `web::boot`'s
// VIRTUAL_APP_PATH + ad4m/agent.json): what `agent.peek` and `restore_files` read.
const AGENT_FILE = '/ad4m-web/ad4m/agent.json'
const UTF8 = new TextDecoder()

export interface AgentPeek { initialized: boolean; did: string | null }

// The file store, opened as soon as the executor's name is known — its read runs beside the
// Wasm fetch, so `agent.peek` answers even while the executor itself still downloads. That
// early read is for the peek
// only: `files` hands `restore_files` the store itself, which loads again once the storage
// lock is held — a previous owner may still flush until it lets go, and a restore from the
// early read would bring back the older image and later write it over the newer one. A store
// that fails to open or to load rejects here: the boot then ends (`serveCore`'s files callback
// awaits this), as before — a page that asked for persistence must not run on an empty agent
// it would write over the stored one.
const opened = (async (): Promise<{ store: FileStore | null; peek: AgentPeek }> => {
  const { name, persist } = await resolvedIdentity()
  if (!persist || typeof indexedDB === 'undefined') {
    return { store: null, peek: { initialized: false, did: null } }
  }
  const store = await indexedDbFileStore(executorNames(name).files)
  const entries = await store.load()
  const agent = entries.find(([path]) => path === AGENT_FILE)?.[1]
  let did: string | null = null
  if (agent) {
    try { did = JSON.parse(UTF8.decode(agent)).did ?? null } catch {}
  }
  return { store, peek: { initialized: agent !== undefined, did } }
})()
const peek = opened.then(({ peek }) => peek)
// A fast store failure rejects `opened` before the boot's files callback awaits it: the
// boot still dies on it then — this only keeps the wait from reading as unhandled.
void opened.catch(() => {})

// Messages that come before the core loaded wait here; the queue listener goes once the core
// listens, so later messages are not kept for the Worker's lifetime. `agent.peek` is answered
// out of the queue too: the unlock prompt asks it while the Wasm still fetches.
const queued: MessageEvent[] = []
const queue = (event: MessageEvent) => {
  resolveIdentityReady()
  const message = event.data
  if (message?.op === 'call' && message.call === 'agent.peek') {
    void peek.then(
      (result) => scope.postMessage({ op: 'reply', id: message.id, ok: true, result }),
      (error) => scope.postMessage({ op: 'reply', id: message.id, ok: false, error: String(error) }),
    )
    return
  }
  queued.push(event)
}
scope.addEventListener('message', queue)

/**
 * Streams the executor Wasm's compile over its fetch (`compileStreaming` compiles as the
 * bytes arrive where the fetch answers `application/wasm` — the blob: URL carries that MIME,
 * and a same-origin deploy should send it). Where the response cannot stream (a dev server
 * serving octet-stream, a failed status read as a stream error), falls back to a buffered
 * compile: the fetch's own error message survives either way.
 */
async function compileExecutorModule(url: URL): Promise<WebAssembly.Module> {
  const buffered = async (): Promise<WebAssembly.Module> => {
    const response = await fetch(url)
    if (!response.ok) throw new Error(`failed to fetch Wasm: ${response.status} ${response.statusText} fetching '${url}'`)
    return WebAssembly.compile(await response.arrayBuffer())
  }
  if (typeof WebAssembly.compileStreaming !== 'function') return buffered()
  try {
    return await WebAssembly.compileStreaming(fetch(url))
  } catch {
    return buffered()
  }
}

const wasmAt = performance.now()
const wasmUrl = assets.url(EXECUTOR_WASM_FILE, () => new URL(EXECUTOR_WASM_FILE, import.meta.url))
try {
  scope.postMessage({ op: 'progress', progress: { phase: 'wasm' } })
  const module = await compileExecutorModule(wasmUrl)
  const compiledAt = performance.now()
  console.log(`[ad4m boot] phase wasm-compile took ${Math.round(compiledAt - wasmAt)} ms`)
  await init({ module_or_path: module })
  console.log(`[ad4m boot] phase wasm-instantiate took ${Math.round(performance.now() - compiledAt)} ms`)
} catch (error) {
  const message = String((error as Error)?.message ?? error)
  console.error(`[ad4m boot] the executor Wasm could not be fetched or instantiated (${wasmUrl}): ${message}`)
  scope.postMessage({ op: 'dead', reason: `web executor did not load (${wasmUrl}): ${message}`.slice(0, 120) })
  throw error
}
const served = serveCore(glue as unknown as WebExecutorCore, {
  post: (message) => scope.postMessage(message),
  listen: (handler) => {
    scope.removeEventListener('message', queue)
    scope.addEventListener('message', (event) => handler(event.data))
    for (const event of queued.splice(0)) handler(event.data)
  },
}, async () => {
  const { store } = await opened
  const { name } = await resolvedIdentity()
  const names = executorNames(name)
  await holdStorageLock(names.storageLock)
  // Before `open_storage`: the OPFS pool this executor's database lives in.
  glue.set_database_directory(names.database)
  return store
}, () => scope.close(), {
  // The ops Connect's "ADAM status" panel and its unlock prompt call while boot's storage
  // wait still queues every RPC frame (`serveCore`'s `early` calls).
  'agent.peek': async () => {
    // The restored fs knows an agent made this session, the store read what a reload kept.
    let live: AgentPeek = { initialized: false, did: null }
    try { live = JSON.parse(glue.agent_peek()) } catch {}
    const stored = await peek
    return live.initialized ? live : stored
  },
  'executor.status': async () => JSON.parse(glue.executor_status()),
  'log.tail': async () => ({ lines: logTail.slice() }),
})

// The takeover path of multitab.ts: a follower that steals the tab lock posts 'stepdown' on
// the executor's channel first. The page this Worker belongs to may be frozen — unable to run
// its own stepdown — but this Worker's channel still delivers, so the store's writer gets out
// of the way: it flushes, ends every connection and closes, letting go of the storage lock
// and the OPFS handles. (The page must not pong back on this channel; the follower would
// read it as the leader being alive.)
let steppingDown = false
void resolvedIdentity().then(({ name }) => {
  const takeover = typeof BroadcastChannel === 'function' ? new BroadcastChannel(executorNames(name).channel) : null
  takeover?.addEventListener('message', (event) => {
    if (steppingDown || (event.data as { t?: string })?.t !== 'stepdown') return
    steppingDown = true
    void served.stop('the leader tab was taken over')
  })
})

// A trap in a task of the core surfaces as an uncaught error or rejection of the Worker.
scope.addEventListener('error', (event) => {
  if (served.fatal(event.error ?? event.message)) event.preventDefault()
})
scope.addEventListener('unhandledrejection', (event) => {
  if (served.fatal(event.reason)) event.preventDefault()
})
