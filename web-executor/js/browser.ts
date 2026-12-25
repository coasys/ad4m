// The web executor in a dedicated Worker of a page:
//
//   const host = await startWebExecutor()
//   const ad4m = new Ad4mClient(location.origin, '', { webSocketImpl: host.WorkerSocket })
//
// Each WorkerSocket is one connection in the core, for the token in its URL (`?token=`, where
// `Ad4mClient` puts it), as on the native socket. An empty token is the operator: a script on
// the page that has none is the operator. Bundle this file with its Worker (`new URL(...,
// import.meta.url)` is the pattern Vite, webpack and esbuild follow).

import { WorkerHost } from './WorkerSocket.ts'
import type { BootProgress } from './protocol.ts'
import { requestPersistentStorage } from './file-store.ts'
import { startTab, type Tab } from './multitab.ts'
import { plannedStop } from './stop.ts'
import { executorNames, resolveExecutorName } from './identity.ts'

export interface WebExecutorOptions {
  config?: object
  logLevel?: string
  /**
   * The executor's one name on this origin (default `ad4m-web`, `identity.ts`): its Web Lock,
   * its IndexedDB file store and its OPFS database are all derived from it. Two names, two
   * separate executors; the same name, the same storage.
   */
  name?: string
  /**
   * `null` keeps the core's files and database in memory, so a reload starts with no agent.
   * A string is the older spelling of `name` (it must equal `name` when both are given).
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
  /**
   * Called for every `{op:'progress'}` the Worker posts, from the first ('wasm'): wired
   * before `boot` so the early phases reach it — assigning `host.onProgress` after
   * `startWebExecutor` resolves would miss everything up to 'ready'.
   */
  onProgress?: (update: BootProgress) => void
  /**
   * Gets the Worker's host right after it is created, before the boot finishes: boot progress
   * and the early ops reach the caller from there. `startTabExecutor` uses it. The `abort`
   * stops the Worker before its `ready` (this tab lost the leader lock mid-boot).
   */
  onHost?: (host: WorkerHost, abort: () => void) => void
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
  const { name, persist } = resolveExecutorName(options)
  const workerAt = performance.now()
  // The inline `new Worker(new URL(...), { type: 'module' })` is the shape bundlers recognise as a
  // Worker entry; Vite also needs the options constant. So name and persist go in the first message.
  // `assets` still ride the Worker's `name`: a blob: script is no base for the files it resolves.
  const worker = options.workerUrl != null
    ? new Worker(options.workerUrl, { type: 'module', name: JSON.stringify({ name, persist, assets: options.assets }) })
    : new Worker(new URL('./browser-worker.ts', import.meta.url), { type: 'module' })
  const persistent = persist ? requestPersistentStorage() : Promise.resolve(false)
  const host = new WorkerHost((message) => worker.postMessage(message))
  worker.addEventListener('message', (event) => host.receive(event.data))
  // A script that does not load (404, CSP, cross-origin) fires `error` with no message.
  worker.addEventListener('error', (event) =>
    host.died(`web executor Worker failed: ${event.message || `could not load ${String(options.workerUrl ?? './browser-worker.ts')}`}`))
  worker.addEventListener('messageerror', () => host.died('web executor Worker sent a message that could not be read'))
  // The Worker's first progress post ends the worker-start measurement: script fetched and
  // evaluated (its own phases — 'wasm' on — follow). This watches once, hands the post on,
  // and leaves `onProgress` to the caller's.
  let started = false
  host.onProgress = (update) => {
    if (!started) {
      started = true
      console.log(`[ad4m boot] phase worker-start took ${Math.round(performance.now() - workerAt)} ms`)
    }
    try { options.onProgress?.(update) } catch {}
  }
  // After the timing hook: `onHost` (startTabExecutor's attach) chains onto it.
  // Before `ready` an abort kills the Worker outright (nothing ran on storage yet). After it, the
  // Worker may already have completed writes (ops moved to it at attach): an abort during the
  // post-ready awaits below goes through the one planned stop (flush first), which `terminate`
  // then returns too.
  let ready = false
  let stopping: Promise<void> | null = null
  const stop = () => (stopping ??= plannedStop(host, () => worker.terminate()))
  let signalAbort!: () => void
  const aborted = new Promise<'aborted'>((resolve) => { signalAbort = () => resolve('aborted') })
  options.onHost?.(host, () => {
    signalAbort()
    if (ready) { void stop().catch(() => {}); return }
    worker.terminate()
    host.died('the web executor boot was aborted: this tab lost the leader lock')
  })
  try {
    worker.postMessage({ op: 'identity', name, persist })
    host.boot(options.config ?? {}, options.logLevel)
    await host.ready
    console.log('[ad4m boot] worker started')
    ready = true
  } catch (error) {
    console.error(`[ad4m boot] worker failed: ${error instanceof Error ? error.message : String(error)}`)
    // The caller gets no handle to a Worker that did not boot: stop it here.
    worker.terminate()
    throw error
  }
  let storage: StorageStatus
  let isPersistent: Awaited<typeof persistent>
  try {
    // A permission prompt can leave `persist()` pending forever: the abort ends the wait.
    const interrupted = Symbol('aborted')
    const raced = <T,>(p: Promise<T>) =>
      Promise.race([p, aborted.then(() => interrupted as typeof interrupted)])
    const first = await raced(persistent)
    if (first === interrupted) throw new Error('the web executor start was aborted: this tab lost the leader lock')
    isPersistent = first as boolean
    const status = await raced(host.call('storage.status') as Promise<StorageStatus>)
    if (status === interrupted) throw new Error('the web executor start was aborted: this tab lost the leader lock')
    storage = status as StorageStatus
  } catch (error) {
    // Aborted meanwhile: the caller (holding the lock) must not go on before the flush ended.
    if (stopping) await (stopping as Promise<void>).catch(() => {})
    else await stop().catch(() => {})
    throw error
  }
  return {
    WorkerSocket: host.WorkerSocket,
    dead: host.dead,
    persistent: isPersistent,
    storage,
    flush: async () => { await host.call('files.flush') },
    terminate: stop,
    worker,
    host,
  }
}

/** `name` also names the Web Lock and BroadcastChannel: one leader per name. */
export interface TabExecutorOptions extends WebExecutorOptions {
  /** How often a follower pings the lock holder (default 2000 ms; `multitab.ts`). */
  pingMs?: number
  /** Leader silence past this flags `tab.leader.unresponsive` (default 3000 ms). */
  silentMs?: number
  /** Leader silence past this takes the lock over (default 6000 ms). */
  takeoverMs?: number
  /** `false`: take over only on `tab.takeover()` (the status panel's button), never on silence. */
  autoTakeover?: boolean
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
  const { name } = resolveExecutorName(options)
  const names = executorNames(name)
  const tab = startTab({
    lockName: names.lock,
    channelName: names.channel,
    pingMs: options.pingMs,
    silentMs: options.silentMs,
    takeoverMs: options.takeoverMs,
    autoTakeover: options.autoTakeover,
    startLeader: async (attach) => {
      const executor = await startWebExecutor({ ...options, name, onProgress: undefined, onHost: attach })
      return { host: executor.host, stop: () => executor.terminate() }
    },
  })
  // The caller's hook as the tab's listener: every update reaches it, the Worker's early
  // posts (through `startLeader`'s attach hook) and the leader's later ones alike.
  tab.onProgress = options.onProgress ?? null
  // A tab that goes away stops its Worker (flush, closed ack), then lets go of the lock;
  // `pagehide` also tells the followers (a crash does not: they learn it from the next
  // leader's announcement). At `pagehide` this is best effort: the browser may end the page
  // before the flush lands. A tab kept in the bfcache (`persisted`) keeps the role and the lock.
  globalThis.addEventListener?.('pagehide', (event: Event) => {
    if (!(event as PageTransitionEvent).persisted) tab.close()
  })
  return tab
}
