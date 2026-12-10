// The page side of the real-browser e2e (phase A5): `run.mjs` bundles this file with esbuild
// and serves it. It puts one object on `window.e2e` that Playwright drives with
// `page.evaluate`. JSON-RPC frames go over the executor's WorkerSocket ({id, type, params} →
// {id, result | error}), the frames `Ad4mClient` sends; the core/lib build is not needed.

import { startWebExecutor, startTabExecutor, type WebExecutor, type TabExecutorOptions } from '../../../web-executor/js/browser.ts'
import type { Tab } from '../../../web-executor/js/multitab.ts'
import { executorNames } from '../../../web-executor/js/identity.ts'
import { indexedDbFileStore } from '../../../web-executor/js/file-store.ts'
import { Ad4mClient } from '../../../core/src/index.ts'
import type { Session } from '../../../core/src/index.ts'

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
let releaseStorage: (() => void) | null = null
let opfsHolder: Worker | null = null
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

// ── Call sessions (the mesh-over-TURN case) ───────────────────────────────
//
// The same surface WE drives: `Ad4mClient` → `NeighbourhoodProxy.sfuConfig` +
// `createSession` → `Session` → `MeshManager`. Everything runs in this page,
// on this page's RTCPeerConnection — `forceIcePolicy` below wraps it, which is
// the lever "media must go over the relay" needs.

let ad4m: Ad4mClient | null = null
let callSession: Session | null = null
let callSelf = ''
const callTiles = new Map<string, HTMLVideoElement>()

function callClient(): Ad4mClient {
  if (ad4m) return ad4m
  if (!Socket) throw new Error('no executor started')
  ad4m = new Ad4mClient('ws://web-executor.invalid', '', { webSocketImpl: Socket as any })
  return ad4m
}

/** A video element per participant, so a page screenshot shows whose frames arrived. */
function attachTile(participant: { participantId: string; stream: MediaStream }) {
  if (callTiles.has(participant.participantId)) return
  const video = document.createElement('video')
  video.muted = true
  video.autoplay = true
  ;(video as any).playsInline = true
  video.srcObject = participant.stream
  video.dataset.peer = participant.participantId
  video.style.cssText = 'width:320px;height:240px;background:#111;display:block'
  const label = document.createElement('div')
  label.textContent = participant.participantId.slice(-12)
  label.style.cssText = 'color:#9f9;font:12px monospace'
  const tile = document.createElement('div')
  tile.append(video, label)
  document.body.append(tile)
  callTiles.set(participant.participantId, video)
}

const e2e = {
  /** One executor in this tab (`startWebExecutor`). `config` is the boot config (`iceServers`, ...). */
  async single(files: string | null = 'ad4m-e2e', config?: object) {
    executor = await startWebExecutor({ files, workerUrl: WORKER_URL, logLevel: LOG_LEVEL, config })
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
  /**
   * Holds sync access handles on every file of the executor's OPFS pool from another Worker,
   * as a previous executor Worker that has not ended would. Resolves with the number held.
   */
  holdOpfs(name = 'ad4m-e2e') {
    const directory = executorNames(name).database
    const source = `
      const handles = []
      const walk = async (dir) => {
        for await (const [, handle] of dir.entries()) {
          if (handle.kind === 'directory') await walk(handle)
          else handles.push(await handle.createSyncAccessHandle())
        }
      }
      onmessage = async (event) => {
        if (event.data === 'release') { for (const h of handles) h.close(); postMessage('released'); return }
        const root = await navigator.storage.getDirectory()
        await walk(await root.getDirectoryHandle(${JSON.stringify(directory)}))
        postMessage(handles.length)
      }`
    opfsHolder = new Worker(URL.createObjectURL(new Blob([source], { type: 'text/javascript' })))
    return new Promise<number>((resolve) => {
      opfsHolder!.onmessage = (event) => resolve(event.data)
      opfsHolder!.postMessage('hold')
    })
  },
  releaseOpfs() {
    return new Promise<void>((resolve) => {
      opfsHolder!.onmessage = () => { opfsHolder!.terminate(); opfsHolder = null; resolve() }
      opfsHolder!.postMessage('release')
    })
  },
  /** `single`, but answers the start's error instead of throwing it. */
  async trySingle(files: string | null = 'ad4m-e2e') {
    try {
      return { ok: true, ...(await e2e.single(files)) }
    } catch (error) {
      return { ok: false, error: String((error as Error)?.message ?? error) }
    }
  },
  async stopSingle() { await executor?.terminate(); executor = null; Socket = null; socket = null },
  /** Writes one file into the executor's IndexedDB file store, as its owner's flush would. */
  async putStoredFile(path: string, text: string, name = 'ad4m-e2e') {
    const store = await indexedDbFileStore(executorNames(name).files)
    await store.put(path, new TextEncoder().encode(text))
  },
  /**
   * Wrap `RTCPeerConnection` so every connection the SDK builds gets the given
   * `iceTransportPolicy` — 'relay' makes only relayed candidates usable, which
   * is what proves media can only be flowing over TURN.
   */
  forceIcePolicy(policy: string) {
    const Native = globalThis.RTCPeerConnection as any
    globalThis.RTCPeerConnection = class extends Native {
      constructor(config: RTCConfiguration) {
        super({ ...config, iceTransportPolicy: policy })
      }
    }
    return true
  },
  /**
   * Join a mesh call session on this page's executor — the path WE's call
   * store takes (`nhProxy.sfuConfig` + `nhProxy.createSession` + `join`), on a
   * canvas's video stream. Remote participants become <video> tiles in the
   * page, so a screenshot shows whose media arrived.
   */
  async callJoin(opts: { perspectiveUuid: string; callId: string; neighbourhoodUrl: string }) {
    const client = callClient()
    const perspective = await client.perspective.byUUID(opts.perspectiveUuid)
    if (!perspective) throw new Error(`no perspective ${opts.perspectiveUuid}`)
    const nhProxy = perspective.getNeighbourhoodProxy()
    // Exactly what WE's callPort does: read the config, hand the session all of it.
    let sfuConfig
    try { sfuConfig = await nhProxy.sfuConfig(opts.neighbourhoodUrl) } catch { sfuConfig = undefined }
    callSession = await nhProxy.createSession(opts.callId, {
      neighbourhoodUrl: opts.neighbourhoodUrl,
      topology: 'mesh',
      sfuConfig,
    })
    callSession.on('participant-joined', (p: { participantId: string; stream: MediaStream }) => attachTile(p))
    callSession.on('participant-left', (p: { participantId: string }) => {
      callTiles.get(p.participantId)?.closest('div')?.remove()
      callTiles.delete(p.participantId)
    })
    // A canvas stream is a real video source: moving pixels at ~5 fps, labelled
    // with the caller's DID tail so a remote tile proves whose frames they are.
    const canvas = document.createElement('canvas')
    canvas.width = 320; canvas.height = 240
    const ctx = canvas.getContext('2d')!
    const status = await client.agent.status()
    callSelf = status?.did ?? ''
    const draw = () => {
      ctx.fillStyle = `hsl(${(Date.now() / 30) % 360} 70% 45%)`
      ctx.fillRect(0, 0, 320, 240)
      ctx.fillStyle = '#fff'
      ctx.font = '20px monospace'
      ctx.fillText(`me:${callSelf.slice(-8)}`, 8, 28)
    }
    draw()
    const timer = setInterval(draw, 200)
    const stream = canvas.captureStream(5)
    stream.getTracks().forEach((t) => t.addEventListener('ended', () => clearInterval(timer)))
    await callSession.join(stream)
    return { did: callSelf, sfuIceServers: sfuConfig?.iceServers?.length ?? 0 }
  },
  /** The call's roster, per-peer connection state, transport (host/srflx/relay) and tile readiness. */
  async callStatus() {
    if (!callSession) return { participants: [] }
    const participants = await Promise.all(callSession.participants.map(async (p) => ({
      id: p.participantId,
      agent: p.agentDid,
      transport: await callSession!.transportOf(p.participantId),
      video: (() => {
        const v = callTiles.get(p.participantId)
        return v ? { width: v.videoWidth, readyState: v.readyState } : null
      })(),
    })))
    return {
      state: callSession.getState(),
      states: Object.fromEntries(callSession.peerStates()),
      participants,
    }
  },
  async callLeave() {
    await callSession?.leave()
    for (const video of callTiles.values()) video.closest('div')?.remove()
    callTiles.clear()
    callSession = null
  },
  persisted: () => navigator.storage.persisted(),
}

;(globalThis as any).e2e = e2e
document.title = 'ad4m web executor e2e: ready'
