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
  terminate(): void
  worker: Worker
}

export async function startWebExecutor(options: WebExecutorOptions = {}): Promise<WebExecutor> {
  const url = options.workerUrl ?? new URL('./browser-worker.ts', import.meta.url)
  const files = options.files === undefined ? 'ad4m-web' : options.files
  const worker = new Worker(url, { type: 'module', name: JSON.stringify({ files }) })
  const persistent = files === null ? Promise.resolve(false) : requestPersistentStorage()
  const host = new WorkerHost((message) => worker.postMessage(message))
  worker.addEventListener('message', (event) => host.receive(event.data))
  worker.addEventListener('error', (event) => host.died(`web executor Worker failed: ${event.message}`))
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
    terminate: () => {
      host.shutDown()
      worker.terminate()
    },
    worker,
  }
}
