// The web executor in a dedicated Worker of a page:
//
//   const host = await startWebExecutor()
//   const ad4m = new Ad4mClient(location.origin, '', { webSocketImpl: host.WorkerSocket })
//
// Every WorkerSocket is one operator connection in the core (no token, decision 6): any
// script on the page is the operator. Bundle this file with its Worker (`new URL(...,
// import.meta.url)` is the pattern Vite, webpack and esbuild follow).

import { WorkerHost } from './WorkerSocket.ts'
import { requestPersistentStorage } from './file-store.ts'
import { startTab, type Tab } from './multitab.ts'
import { plannedStop } from './stop.ts'

export interface WebExecutorOptions {
  config?: object
  logLevel?: string
  /**
   * The IndexedDB database the core's files (agent file, profiles) persist in (default
   * `ad4m-web`); `null` keeps them in memory, so a reload starts with no agent.
   */
  files?: string | null
  /** Where the Worker script is, if not next to this file. */
  workerUrl?: string | URL
  /**
   * The real URL of each file the Worker resolves beside its own script, for when `workerUrl`
   * is a blob: URL — a blob: URL is no base, so `new URL(<file>, import.meta.url)` throws there.
   * A package or cross-origin worker.js is loaded that way (a Worker script cannot come from
   * another origin): map each file's name (`web_executor_bg.wasm`, `brotli_wasm_bg.wasm`,
   * `ad4m-host-shim.mjs`) to its URL; the Worker passes each to its loader (`worker-assets.ts`).
   */
  assets?: Record<string, string>
}

export interface StorageStatus {
  backend: 'opfs' | 'file-store' | 'memory'
  persistent: boolean
  skipped: { backend: string; reason: string }[]
}

export interface WebExecutor {
  WorkerSocket: WorkerHost['WorkerSocket']
  dead: Promise<string>
  /**
   * Whether the browser keeps this origin's storage under pressure (`navigator.storage.persist`).
   * `false`: incognito, a refusal, or `files: null`; the agent may not survive.
   */
  persistent: boolean
  /**
   * Where the database (settings, API keys, perspectives' records) lives (phase A2):
   * `opfs`, `file-store` (a snapshot in the IndexedDB file store; a tab killed before
   * `flush` can lose up to a second of writes), or `memory` (`files: null`, the OPFS
   * database is held by another tab, or the recorded backend is missing). The backend an
   * earlier boot chose is reused. Unencrypted at rest, API keys included. `skipped` says why each
   * earlier choice was passed over.
   */
  storage: StorageStatus
  /** Waits for the core's file and database writes to reach their store. */
  flush(): Promise<void>
  /**
   * A planned stop: flushes the database and the files, waits for the Worker's closed ack,
   * then terminates it. Rejects, after stopping it, when a write failed (that write is lost).
   * `pagehide` runs it best effort: the page may be gone before the flush lands.
   */
  terminate(): Promise<void>
  worker: Worker
  /** The Worker's host: the backend a multi-tab leader serves followers from (`multitab.ts`). */
  host: WorkerHost
}

export async function startWebExecutor(options: WebExecutorOptions = {}): Promise<WebExecutor> {
  const url = options.workerUrl ?? new URL('./browser-worker.ts', import.meta.url)
  const files = options.files === undefined ? 'ad4m-web' : options.files
  const worker = new Worker(url, { type: 'module', name: JSON.stringify({ files, assets: options.assets }) })
  const persistent = files === null ? Promise.resolve(false) : requestPersistentStorage()
  const host = new WorkerHost((message) => worker.postMessage(message))
  worker.addEventListener('message', (event) => host.receive(event.data))
  // A script that does not load (404, CSP, cross-origin) fires `error` with no message.
  worker.addEventListener('error', (event) =>
    host.died(`web executor Worker failed: ${event.message || `could not load ${String(url)}`}`))
  worker.addEventListener('messageerror', () => host.died('web executor Worker sent a message that could not be read'))
  host.boot(options.config ?? {}, options.logLevel)
  try {
    await host.ready
  } catch (error) {
    // The caller gets no handle to a Worker that did not boot: stop it here.
    worker.terminate()
    throw error
  }
  return {
    WorkerSocket: host.WorkerSocket,
    dead: host.dead,
    persistent: await persistent,
    storage: await host.call('storage.status') as StorageStatus,
    flush: async () => { await host.call('files.flush') },
    terminate: () => plannedStop(host, () => worker.terminate()),
    worker,
    host,
  }
}

export interface TabExecutorOptions extends WebExecutorOptions {
  /** The Web Lock and BroadcastChannel name (default `ad4m-web-executor`): one leader per name. */
  name?: string
}

/**
 * The web executor shared by every tab of this origin (phase A4): the tab that holds the Web
 * Lock runs the Worker, the others reach it over a BroadcastChannel. Only the leader opens
 * storage. On a leader change, follower sockets close with 1012 and `Ad4mClient` redials:
 *
 *   const tab = startTabExecutor()
 *   const ad4m = new Ad4mClient(location.origin, '', { webSocketImpl: tab.WorkerSocket })
 *
 * `options` (config, files, workerUrl) apply to whichever tab boots the Worker: give every tab
 * the same ones.
 */
export function startTabExecutor(options: TabExecutorOptions = {}): Tab {
  const name = options.name ?? 'ad4m-web-executor'
  const tab = startTab({
    lockName: name,
    channelName: name,
    startLeader: async () => {
      const executor = await startWebExecutor(options)
      return { host: executor.host, stop: () => executor.terminate() }
    },
  })
  // A tab that goes away stops its Worker (flush, closed ack), then lets go of the lock;
  // `pagehide` also tells the followers (a crash does not: they learn it from the next
  // leader's announcement). At `pagehide` this is best effort: the browser may end the page
  // before the flush lands. A tab kept in the bfcache (`persisted`) keeps the role and the lock.
  globalThis.addEventListener?.('pagehide', (event: Event) => {
    if (!(event as PageTransitionEvent).persisted) tab.close()
  })
  return tab
}
