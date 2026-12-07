// The page side of the real-browser e2e (phase A5): `run.mjs` bundles this file with esbuild
// and serves it. It puts one object on `window.e2e` that Playwright drives with
// `page.evaluate`. JSON-RPC frames go over the executor's WorkerSocket ({id, type, params} →
// {id, result | error}), the frames `Ad4mClient` sends; the core/lib build is not needed.

import { startWebExecutor, startTabExecutor, type WebExecutor, type TabExecutorOptions } from '../../../web-executor/js/browser.ts'
import type { Tab } from '../../../web-executor/js/multitab.ts'

const WORKER_URL = new URL('./worker.js', location.href)
// A cross-origin-isolated document (`?coi=1`) only runs a Worker whose script response
// carries COEP too; the server adds the COI headers on requests that keep the marker.
if (globalThis.crossOriginIsolated) WORKER_URL.searchParams.set('coi', '1')
// The core's console log level: `?log=debug` (run.mjs passes E2E_CORE_LOG).
const LOG_LEVEL = new URLSearchParams(location.search).get('log') ?? 'error'

let executor: WebExecutor | null = null
let tab: Tab | null = null
let Socket: (new (url: string) => WebSocket) | null = null
let socket: WebSocket | null = null
let opening: Promise<WebSocket> | null = null
let nextId = 0
const pending = new Map<string, { resolve: (v: unknown) => void; reject: (e: Error) => void }>()
const pushedEvents: { type: string; [k: string]: unknown }[] = []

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
      if (!waiter) {
        // A pushed event carries `type` and no `id` (`transcription-text`, ...).
        if (msg.type !== undefined) pushedEvents.push(msg)
        return
      }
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

// The release side of `block`: a blocked page cannot hear a BroadcastChannel, so the block's
// worker listens for this name and flips the shared flag the busy loop polls.
const RELEASE_CHANNEL = 'ad4m-e2e-release'
let releaseFlag: Int32Array | null = null
let releaseWorker: Worker | null = null

const e2e = {
  /** One executor in this tab (`startWebExecutor`). */
  async single(files: string | null = 'ad4m-e2e') {
    executor = await startWebExecutor({ files, workerUrl: WORKER_URL, logLevel: LOG_LEVEL })
    Socket = executor.WorkerSocket as any
    return { storage: executor.storage, persistent: executor.persistent }
  },
  /** The shared executor of the origin (`startTabExecutor`): leader or follower. */
  startTab(files: string | null = 'ad4m-e2e', options?: TabExecutorOptions) {
    tab = startTabExecutor({ files, workerUrl: WORKER_URL, logLevel: LOG_LEVEL, ...options })
    Socket = tab.WorkerSocket as any
    return tab.role
  },
  role: () => tab?.role ?? null,
  leading: () => tab!.leading.then(() => tab!.role),
  /** The leader this tab follows (`{id, version, commit, unresponsive}`), or null. */
  leader: () => tab?.leader ?? null,
  /** `tab.takeover()`: ask the leader to step down and steal the lock. */
  takeover: () => tab?.takeover(),
  /**
   * Arm `block`: the release path must exist BEFORE the main thread freezes — a Worker
   * does not start while the page busy-loops — so this awaits the worker's handshake.
   * Needs cross-origin isolation (run.mjs serves `?coi=1` with COOP+COEP) for the
   * SharedArrayBuffer flag it watches.
   */
  async armBlock(): Promise<string> {
    if (typeof SharedArrayBuffer === 'undefined') return 'no-shared-array-buffer'
    const flag = new Int32Array(new SharedArrayBuffer(4))
    const source = `
      let flag = null
      onmessage = (event) => { flag = new Int32Array(event.data); postMessage('ready') }
      new BroadcastChannel(${JSON.stringify(RELEASE_CHANNEL)}).onmessage = () => {
        if (flag) Atomics.store(flag, 0, 1)
      }`
    releaseWorker = new Worker(URL.createObjectURL(new Blob([source], { type: 'text/javascript' })))
    await new Promise<void>((resolve, reject) => {
      releaseWorker!.onmessage = () => resolve()
      releaseWorker!.onerror = (event) => reject(new Error(event.message))
      releaseWorker!.postMessage(flag.buffer)
    })
    releaseFlag = flag
    return 'armed'
  },
  /**
   * A real main-thread block for up to `seconds` (as a frozen or bfcached page looks to the
   * other tabs: no channel delivery, no pongs, the Web Lock stays held). Another tab's
   * `releaseBlock` ends it early — `armBlock` must have armed it first.
   */
  block(seconds: number): string {
    const flag = releaseFlag
    if (!flag) return 'not-armed'
    const until = Date.now() + seconds * 1000
    while (Date.now() < until && Atomics.load(flag, 0) === 0) { /* frozen */ }
    releaseWorker?.terminate()
    releaseWorker = null
    releaseFlag = null
    return 'unblocked'
  },
  /** Ends another tab's `block` early (the broadcast reaches its block worker, not the page). */
  releaseBlock: () => new BroadcastChannel(RELEASE_CHANNEL).postMessage('go'),
  /** A worker op (`storage.status`, `files.flush`, `localLanguage.load`, ...). */
  call: (name: string, args?: unknown) => (tab ? tab.call(name, args) : executor!.host.call(name, args)),
  /** The binary utterance feed: Float32 samples to the `ai.transcriptionFeed` op — the
   * worker-op half of `POST /api/v1/ai/transcription/feed` (connect's `makeBrowserFetch`
   * routes to the same op). */
  feed: (streamIds: string[], samples: number[]) => {
    const audio = new Uint8Array(new Float32Array(samples).buffer)
    return tab ? tab.call('ai.transcriptionFeed', { streamIds, audio })
               : executor!.host.call('ai.transcriptionFeed', { streamIds, audio })
  },
  /** The pushed event frames the socket got ({type, ...payload}), in order. */
  events: () => pushedEvents.slice(),
  rpc,
  opfsEntries,
  persisted: () => navigator.storage.persisted(),
}

;(globalThis as any).e2e = e2e
document.title = 'ad4m web executor e2e: ready'
