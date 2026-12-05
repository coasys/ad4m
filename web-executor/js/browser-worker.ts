// The web executor's dedicated Worker in a browser (started by browser.ts as a module Worker).
// It loads the browser glue from web-executor/pkg/web (`bash scripts/web-executor/build.sh web`).
// The Worker's `name` is the JSON browser.ts gives it: `{"files": "<IndexedDB name>"}` restores
// the core's files from that database and writes them through to it; `{"files": null}` keeps
// them in memory.

import init, * as glue from '../pkg/web/web_executor.js'
import { serveCore, type WebExecutorCore } from './worker.ts'
import { indexedDbFileStore } from './file-store.ts'
import { installBrotliShim } from './brotli-shim.ts'

// The languages run in this Worker's global scope. Without native brotli in CompressionStream
// (Chromium), they get the Wasm one (brotli-shim.ts). brotli-wasm's web glue fetches
// `brotli_wasm_bg.wasm` next to this Worker's script, on the first brotli stream only.
installBrotliShim(globalThis as never, async () => (await import('brotli-wasm')).default)

const scope = self as unknown as {
  name: string
  postMessage(message: unknown): void
  addEventListener(type: string, listener: (event: any) => void): void
  removeEventListener(type: string, listener: (event: any) => void): void
  close(): void
}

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
  let files: string | null = 'ad4m-web'
  try {
    const named = JSON.parse(scope.name || '{}') as { files?: string | null }
    if (named.files !== undefined) files = named.files
  } catch { /* not ours: the default */ }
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
