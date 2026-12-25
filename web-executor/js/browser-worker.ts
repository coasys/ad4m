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
import { serveCore, type WebExecutorCore } from './worker.ts'
import { indexedDbFileStore } from './file-store.ts'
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

// The languages run in this Worker's global scope. Without native brotli in CompressionStream
// (Chromium), they get the Wasm one (brotli-shim.ts), loaded on the first brotli stream only.
// brotli-wasm's web glue (not its index, whose init() resolves the Wasm against
// import.meta.url) gets the Wasm URL explicitly.
installBrotliShim(globalThis as never, async () => {
  const brotli = await import('./node_modules/brotli-wasm/pkg.web/brotli_wasm.js')
  await brotli.default(assets.url(BROTLI_WASM_FILE, () => new URL(BROTLI_WASM_FILE, import.meta.url)))
  return brotli as never
})

/**
 * One Worker at a time opens a store (OPFS SAHPool: one owner). The Worker holds this lock
 * until it is gone; the browser lets go of it only when the Worker ended, and with it its OPFS
 * handles. The next leader's Worker waits for it here, so it never opens the pool while the
 * previous Worker still holds it, whatever the tab lock did.
 */
async function holdStorageLock(lockName: string): Promise<void> {
  const locks = (globalThis as { navigator?: { locks?: { request: Function } } }).navigator?.locks
  if (!locks) return
  await new Promise<void>((granted) => {
    void locks.request(lockName, { mode: 'exclusive' }, () => {
      granted()
      return new Promise<never>(() => {})
    })
  })
}

// The identity message comes first, before anything the core sees: this listener is the first one.
let identity: { name?: unknown; persist?: unknown } | null = null
scope.addEventListener('message', (event) => {
  if (event.data?.op !== 'identity') return
  identity = event.data
  event.stopImmediatePropagation()
})

// Messages that come before the core loaded wait here; the queue listener goes once the core
// listens, so later messages are not kept for the Worker's lifetime.
const queued: MessageEvent[] = []
const queue = (event: MessageEvent) => queued.push(event)
scope.addEventListener('message', queue)

try {
  scope.postMessage({ op: 'progress', progress: { phase: 'wasm' } })
  await init({ module_or_path: assets.url(EXECUTOR_WASM_FILE, () => new URL(EXECUTOR_WASM_FILE, import.meta.url)) })
} catch (error) {
  scope.postMessage({ op: 'dead', reason: `web executor did not load: ${String((error as Error)?.message ?? error)}`.slice(0, 120) })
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
  let name = DEFAULT_EXECUTOR_NAME
  let persist = true
  try {
    const named = (identity ?? JSON.parse(scope.name || '{}')) as { name?: unknown; persist?: unknown }
    if (typeof named.name === 'string') name = named.name
    if (named.persist === false) persist = false
  } catch { /* not ours: the default */ }
  if (!persist || typeof indexedDB === 'undefined') return null
  const names = executorNames(name)
  await holdStorageLock(names.storageLock)
  // Before `open_storage`: the OPFS pool this executor's database lives in.
  glue.set_database_directory(names.database)
  return indexedDbFileStore(names.files)
}, () => scope.close())

// A trap in a task of the core surfaces as an uncaught error or rejection of the Worker.
scope.addEventListener('error', (event) => {
  if (served.fatal(event.error ?? event.message)) event.preventDefault()
})
scope.addEventListener('unhandledrejection', (event) => {
  if (served.fatal(event.reason)) event.preventDefault()
})
