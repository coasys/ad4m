// The web executor's dedicated Worker in a browser (started by browser.ts as a module Worker).
// It loads the browser glue from web-executor/pkg/web (`bash scripts/web-executor/build.sh web`).
// The Worker's `name` is the JSON browser.ts gives it: `{"files": "<IndexedDB name>"}` restores
// the core's files from that database and writes them through to it; `{"files": null}` keeps
// them in memory. `"assets"` is the real URL of each file this script sits next to, for when
// the script itself is a blob: URL (a cross-origin worker.js is loaded through one):
// `import.meta.url` then names no directory, and the Wasm and `ad4m:host` shim the bundles
// resolve beside it come out dead without the redirect worker-assets.ts installs.

import init, * as glue from '../pkg/web/web_executor.js'
import { serveCore, type WebExecutorCore } from './worker.ts'
import { indexedDbFileStore } from './file-store.ts'
import { installBrotliShim } from './brotli-shim.ts'
import { installWorkerAssets } from './worker-assets.ts'

// The languages run in this Worker's global scope. Without native brotli in CompressionStream
// (Chromium), they get the Wasm one (brotli-shim.ts). brotli-wasm's web glue fetches
// `brotli_wasm_bg.wasm` next to this Worker's script, on the first brotli stream only.
installBrotliShim(globalThis as never, async () => (await import('brotli-wasm')).default)

const scope = self as unknown as {
  name: string
  fetch: typeof fetch
  postMessage(message: unknown): void
  addEventListener(type: string, listener: (event: any) => void): void
  removeEventListener(type: string, listener: (event: any) => void): void
  close(): void
}

// The name browser.ts gave the Worker (defaults when it is not ours). Parsed here, before
// the Wasm init below, because its fetch is the first request the redirect must catch.
const workerName: { files?: string | null; assets?: Record<string, string> } = (() => {
  try { return JSON.parse(scope.name || '{}') } catch { return {} }
})()
if (workerName.assets !== undefined) installWorkerAssets(scope, workerName.assets)

/**
 * One Worker at a time opens a store (OPFS SAHPool: one owner). The Worker holds this lock
 * until it is gone; the browser lets go of it only when the Worker ended, and with it its OPFS
 * handles. The next leader's Worker waits for it here, so it never opens the pool while the
 * previous Worker still holds it, whatever the tab lock did.
 */
async function holdStorageLock(files: string): Promise<void> {
  const locks = (globalThis as { navigator?: { locks?: { request: Function } } }).navigator?.locks
  if (!locks) return
  await new Promise<void>((granted) => {
    void locks.request(`ad4m-web-storage:${files}`, { mode: 'exclusive' }, () => {
      granted()
      return new Promise<never>(() => {})
    })
  })
}

// Messages that come before the core loaded wait here; the queue listener goes once the core
// listens, so later messages are not kept for the Worker's lifetime.
const queued: MessageEvent[] = []
const queue = (event: MessageEvent) => queued.push(event)
scope.addEventListener('message', queue)

try {
  await init()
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
  const files = workerName.files === undefined ? 'ad4m-web' : workerName.files
  if (files === null || typeof indexedDB === 'undefined') return null
  await holdStorageLock(files)
  return indexedDbFileStore(files)
}, () => scope.close())

// A trap in a task of the core surfaces as an uncaught error or rejection of the Worker.
scope.addEventListener('error', (event) => {
  if (served.fatal(event.error ?? event.message)) event.preventDefault()
})
scope.addEventListener('unhandledrejection', (event) => {
  if (served.fatal(event.reason)) event.preventDefault()
})
