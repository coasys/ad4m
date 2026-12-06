// The page side of the real-browser e2e (phase A5): `run.mjs` bundles this file with esbuild
// and serves it. It puts one object on `window.e2e` that Playwright drives with
// `page.evaluate`. JSON-RPC frames go over the executor's WorkerSocket ({id, type, params} →
// {id, result | error}), the frames `Ad4mClient` sends; the core/lib build is not needed.

import { startWebExecutor, startTabExecutor, type WebExecutor } from '../../../web-executor/js/browser.ts'
import type { Tab } from '../../../web-executor/js/multitab.ts'
import { executorNames } from '../../../web-executor/js/identity.ts'
import { indexedDbFileStore } from '../../../web-executor/js/file-store.ts'

const WORKER_URL = new URL('./worker.js', location.href)
// The core's console log level: `?log=debug` (run.mjs passes E2E_CORE_LOG).
const LOG_LEVEL = new URLSearchParams(location.search).get('log') ?? 'error'

let executor: WebExecutor | null = null
let tab: Tab | null = null
let Socket: (new (url: string) => WebSocket) | null = null
let socket: WebSocket | null = null
let opening: Promise<WebSocket> | null = null
let nextId = 0
let releaseStorage: (() => void) | null = null
const pending = new Map<string, { resolve: (v: unknown) => void; reject: (e: Error) => void }>()

function open(): Promise<WebSocket> {
  if (socket && socket.readyState === 1) return Promise.resolve(socket)
  if (opening) return opening
  if (!Socket) return Promise.reject(new Error('no executor started'))
  opening = new Promise((resolve, reject) => {
    const ws = new Socket!('ws://web-executor.invalid')
    ws.onopen = () => { socket = ws; opening = null; resolve(ws) }
    ws.onmessage = (event: MessageEvent) => {
      const msg = JSON.parse(event.data)
      const waiter = msg.id !== undefined ? pending.get(msg.id) : undefined
      if (!waiter) return
      pending.delete(msg.id)
      if (msg.error) waiter.reject(new Error(`${msg.error.code} ${msg.error.message}`))
      else waiter.resolve(msg.result)
    }
    ws.onclose = (event: CloseEvent) => {
      if (socket === ws) socket = null
      if (opening) { opening = null; reject(new Error(`socket closed before open: ${event.code}`)) }
      // A leader change closes a follower's socket with 1012: the calls in flight fail and the
      // next `rpc` redials, as `Ad4mClient` does.
      for (const [id, waiter] of [...pending]) {
        pending.delete(id)
        waiter.reject(new Error(`socket closed ${event.code} ${event.reason}`))
      }
    }
  })
  return opening
}

async function rpc(type: string, params: unknown = {}): Promise<any> {
  const ws = await open()
  const id = `e2e-${++nextId}`
  return new Promise((resolve, reject) => {
    pending.set(id, { resolve, reject })
    ws.send(JSON.stringify({ id, type, params }))
  })
}

/** Every file name under this origin's OPFS root, recursively (the SAHPool's directory). */
async function opfsEntries(): Promise<string[]> {
  const out: string[] = []
  const walk = async (dir: any, prefix: string) => {
    for await (const [name, handle] of dir.entries()) {
      out.push(prefix + name + (handle.kind === 'directory' ? '/' : ''))
      if (handle.kind === 'directory') await walk(handle, `${prefix}${name}/`)
    }
  }
  await walk(await navigator.storage.getDirectory(), '')
  return out
}

const e2e = {
  /** One executor in this tab (`startWebExecutor`). */
  async single(files: string | null = 'ad4m-e2e') {
    executor = await startWebExecutor({ files, workerUrl: WORKER_URL, logLevel: LOG_LEVEL })
    Socket = executor.WorkerSocket as any
    return { storage: executor.storage, persistent: executor.persistent }
  },
  /** The shared executor of the origin (`startTabExecutor`): leader or follower. */
  startTab(files: string | null = 'ad4m-e2e') {
    tab = startTabExecutor({ files, workerUrl: WORKER_URL, logLevel: LOG_LEVEL })
    Socket = tab.WorkerSocket as any
    return tab.role
  },
  role: () => tab?.role ?? null,
  leading: () => tab!.leading.then(() => tab!.role),
  /** A worker op (`storage.status`, `files.flush`, `localLanguage.load`, ...). */
  call: (name: string, args?: unknown) => (tab ? tab.call(name, args) : executor!.host.call(name, args)),
  rpc,
  opfsEntries,
  /**
   * Holds the executor's storage lock from the page, as a previous owner still flushing would:
   * the Worker's boot waits at the lock until `releaseStorageLock`.
   */
  holdStorageLock(name = 'ad4m-e2e') {
    return new Promise<void>((granted) => {
      void navigator.locks.request(executorNames(name).storageLock, { mode: 'exclusive' }, () => {
        granted()
        return new Promise<void>((release) => { releaseStorage = release })
      })
    })
  },
  releaseStorageLock() { releaseStorage?.(); releaseStorage = null },
  /** Writes one file into the executor's IndexedDB file store, as its owner's flush would. */
  async putStoredFile(path: string, text: string, name = 'ad4m-e2e') {
    const store = await indexedDbFileStore(executorNames(name).files)
    await store.put(path, new TextEncoder().encode(text))
  },
  persisted: () => navigator.storage.persisted(),
}

;(globalThis as any).e2e = e2e
document.title = 'ad4m web executor e2e: ready'
