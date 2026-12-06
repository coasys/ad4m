// Multi-tab (phase A4): one leader tab per origin runs the web executor's Worker; every other
// tab of the origin reaches that Worker over a BroadcastChannel.
//
// - Election: Web Locks. Each tab asks for one exclusive lock (`lockName`) and holds it for its
//   lifetime. The browser grants it to one tab; when that tab closes (or crashes), the browser
//   lets go of the lock and grants it to the next waiting tab. Only the lock holder starts the
//   Worker, so only one tab ever opens the OPFS SAHPool and the file store (A2: SAHPool has
//   one owner).
// - Transport: `tab.WorkerSocket` has the same WebSocket surface as `WorkerHost.WorkerSocket`,
//   so `new Ad4mClient(url, '', { webSocketImpl: tab.WorkerSocket })` is unchanged. In the
//   leader a socket is a plain Worker connection; in a follower it is a connection the leader
//   opens on its Worker for that follower and relays over the channel (messages below).
// - Leader change: the follower's open sockets close with 1012 ("service restart"); the
//   client's reconnect then dials again, lands on the new leader (or on its own Worker, if
//   this tab won the lock), and replays its `events.watch` and its reconnect callbacks there.
//   Calls in flight on the old leader fail with the close, as on any dropped socket. Live
//   query subscriptions are per connection in the core: whoever holds one must subscribe
//   again on `onReconnect` (the same rule as a native socket drop).
//
// Limits:
// - A leader kept in the bfcache (`pagehide` with `persisted`) or frozen keeps the lock and the
//   role: the followers' sockets and calls wait until it resumes or the browser evicts it. The
//   lock is not stolen from it (stealing would run two Workers on one store).
// - `tab.call` and socket frames have no timeout of their own (see `call`).
// - The stop at a planned close is complete (flush, closed ack, terminate); at `pagehide` it is
//   best effort, and a crash has none.
// - BroadcastChannel messages are not authenticated: any same-origin script can act as an
//   operator connection (as it could reach the Worker before A4). Two apps on one origin pass
//   different `name`s.
//
// Channel messages (every tab sees every message; `to` / `from` address them):
//   follower -> leader: {t:'hello', tab}                     who leads? (sent at start)
//                       {t:'connect'|'close', tab, cid}      open / end connection `cid`
//                       {t:'send', tab, cid, text}           one client frame
//                       {t:'call', tab, id, call, args}      a worker op (flush, status)
//                       {t:'gone', tab}                      the follower closes: end its connections
//   leader -> follower: {t:'leader', from, progress}         I lead (on taking the lock, on
//                                                            hello); `progress` is the Worker's
//                                                            latest boot progress, or absent
//                       {t:'bye', from}                      I stop leading (tab close)
//                       {t:'progress', from, progress}       one boot-progress update (all tabs; also
//                                                            from the booting tab before it leads)
//                       {t:'frame', from, to, cid, text}
//                       {t:'closed', from, to, cid, code, reason}
//                       {t:'reply', from, to, id, ok, result|error}

import { makeWorkerSocket, type SocketBackend, type SocketEnd, type WorkerHost } from './WorkerSocket.ts'
import type { BootProgress } from './protocol.ts'
import { executorNames } from './identity.ts'

/** The close code of a follower's socket at a leader change (RFC 6455 "service restart"). */
export const CLOSE_LEADER_CHANGED = 1012
const CLOSE_GOING_AWAY = 1001

/** What `startLeader` gives back: the booted Worker's host, and how to stop that Worker. */
export interface Leader {
  host: WorkerHost
  stop(): void | Promise<void>
}

export interface ChannelLike {
  postMessage(message: unknown): void
  close(): void
  onmessage: ((event: { data: any }) => void) | null
}

export interface LocksLike {
  request(name: string, options: { mode?: 'exclusive'; signal?: AbortSignal },
    callback: (lock: unknown) => Promise<void>): Promise<unknown>
}

export interface TabOptions {
  /** Boots this tab's Worker once the tab leads (`startWebExecutor`'s host). */
  /**
   * Boots this tab's Worker. `attach` gets the WorkerHost as soon as it exists, before its
   * boot finishes, so boot progress reaches this tab's `onProgress` through the wasm, files,
   * storage and boot phases rather than only after `host.ready`.
   */
  startLeader: (attach: (host: WorkerHost) => void) => Promise<Leader>
  /** The Web Lock name (default `ad4m-web`, `identity.ts`): one leader per name. */
  lockName?: string
  /** The BroadcastChannel name (default `ad4m-web`, `identity.ts`). */
  channelName?: string
  /** Injected for tests; default `navigator.locks`. */
  locks?: LocksLike
  /** Injected for tests; default `BroadcastChannel`. */
  makeChannel?: (name: string) => ChannelLike
}

export type TabRole = 'follower' | 'leader' | 'closed'

export interface Tab {
  /** A WebSocket class for `Ad4mClient`: in this tab's Worker or in the leader's. */
  WorkerSocket: new (url: string, protocols?: string | string[]) => WebSocket
  /** The leader's latest boot-progress update, or null before the first. */
  readonly progress: BootProgress | null
  /** Runs on every boot-progress update of the current leader. */
  onProgress: ((progress: BootProgress) => void) | null
  readonly role: TabRole
  /** Resolves once this tab leads and its Worker booted; rejects if that boot failed. */
  leading: Promise<void>
  /**
   * A worker op (`files.flush`, `storage.status`), here or relayed to the leader. No timeout:
   * it settles with the reply, a leader change, or `close()`. A frozen leader (below) leaves it
   * pending; race it with a timer if that matters.
   */
  call(name: string, args?: unknown): Promise<unknown>
  /** In the leader: the number of connections it serves for followers. */
  readonly served: number
  /** Called after each role change. */
  onRoleChange: ((role: TabRole) => void) | null
  /** Ends this tab's part: lets go of the lock (a leader stops its Worker), ends its sockets. */
  close(): void
}

/** Worker ops answered before boot ends (`worker.ts`'s `early`); the others wait for `ready`. */
const EARLY_OPS = new Set(['agent.peek', 'executor.status', 'log.tail'])

const newId = (): string =>
  (globalThis.crypto as Crypto | undefined)?.randomUUID?.() ?? `${Date.now()}-${Math.random()}`

/** A follower's backend: connections relayed to whichever tab leads now. */
class RemoteBackend implements SocketBackend {
  #tab: string
  #post: (message: object) => void
  #leader: string | null = null
  #sockets = new Map<number, { end: SocketEnd; connected: boolean; queue: string[] }>()
  #calls = new Map<number, { call: string; args: unknown; sent: boolean; resolve: (r: unknown) => void; reject: (e: Error) => void }>()
  #nextCid = 0
  #nextCall = 0
  #endedReason: string | null = null
  /** The leader's latest boot-progress update. */
  progress: BootProgress | null = null
  /** Runs on every boot-progress update the leader relays. */
  onProgress: ((progress: BootProgress) => void) | null = null

  constructor(tab: string, post: (message: object) => void) {
    this.#tab = tab
    this.#post = post
  }

  get deadReason(): string | null { return this.#endedReason }
  get deadCode(): number { return CLOSE_LEADER_CHANGED }
  /** A leader announced and has not left: ops sent now go out to it. */
  get hasLeader(): boolean { return this.#leader !== null }

  _open(end: SocketEnd): number | null {
    if (this.#endedReason !== null) return null
    const cid = ++this.#nextCid
    this.#sockets.set(cid, { end, connected: false, queue: [] })
    if (this.#leader !== null) this.#connect(cid)
    return cid
  }

  _send(cid: number, text: string): void {
    const socket = this.#sockets.get(cid)
    if (!socket) return
    if (socket.connected) this.#post({ t: 'send', tab: this.#tab, cid, text })
    else socket.queue.push(text)
  }

  /**
   * Hands over the sockets that never reached a leader (this tab's own, opened before its
   * lock grant): they leave this backend unclosed, with the frames they queued.
   */
  takeWaiting(): Array<{ cid: number; end: SocketEnd; queue: string[] }> {
    const waiting = []
    for (const [cid, socket] of [...this.#sockets]) {
      if (socket.connected) continue
      this.#sockets.delete(cid)
      waiting.push({ cid, end: socket.end, queue: socket.queue })
    }
    return waiting
  }

  _close(cid: number, tellWorker: boolean): void {
    const socket = this.#sockets.get(cid)
    if (!socket) return
    this.#sockets.delete(cid)
    if (tellWorker && socket.connected) this.#post({ t: 'close', tab: this.#tab, cid })
  }

  call(name: string, args: unknown): Promise<unknown> {
    if (this.#endedReason !== null) return Promise.reject(new Error(this.#endedReason))
    const id = ++this.#nextCall
    return new Promise((resolve, reject) => {
      this.#calls.set(id, { call: name, args, sent: false, resolve, reject })
      if (this.#leader !== null) this.#sendCall(id)
    })
  }

  /** One channel message, as a follower. */
  receive(m: any): void {
    if (this.#endedReason !== null) return
    switch (m.t) {
      case 'leader':
        if (m.from === this.#leader) return
        if (this.#leader !== null) this.#lost('the leader tab changed')
        this.#leader = m.from
        if (m.progress) this.#progress(m.progress as BootProgress)
        for (const cid of this.#sockets.keys()) this.#connect(cid)
        for (const id of this.#calls.keys()) this.#sendCall(id)
        return
      case 'bye':
        if (m.from === this.#leader) {
          this.#lost('the leader tab closed')
          this.#leader = null
        }
        return
      case 'progress':
        // Before any leader announced, the only tab that posts progress is the one booting
        // under the lock (one lock holder): a tab that opened mid-boot follows it live.
        if (m.from === this.#leader || this.#leader === null) this.#progress(m.progress as BootProgress)
        return
    }
    if (m.from !== this.#leader || m.to !== this.#tab) return
    switch (m.t) {
      case 'frame': this.#sockets.get(m.cid)?.end.deliver(m.text); break
      case 'closed': this.#sockets.get(m.cid)?.end.ended(m.code, m.reason, true); break
      case 'reply': {
        const pending = this.#calls.get(m.id)
        if (!pending) break
        this.#calls.delete(m.id)
        if (m.ok) pending.resolve(m.result)
        else pending.reject(new Error(m.error ?? 'the call op failed'))
        break
      }
    }
  }

  /** Ends every socket and call: this tab stops following (it leads now, or it closes). */
  end(code: number, reason: string): void {
    if (this.#endedReason !== null) return
    this.#endedReason = reason
    if (code === CLOSE_GOING_AWAY && this.#leader !== null) this.#post({ t: 'gone', tab: this.#tab })
    this.#endAll(code, reason)
  }

  // The connections and calls of the old leader are gone with it: close the sockets (the
  // client redials), fail the calls that went out. Sockets opened from now on wait for the
  // next leader.
  #lost(reason: string): void {
    this.#endAll(CLOSE_LEADER_CHANGED, reason, true)
  }

  #endAll(code: number, reason: string, onlySent = false): void {
    for (const socket of [...this.#sockets.values()]) socket.end.ended(code, reason, true)
    this.#sockets.clear()
    for (const [id, pending] of [...this.#calls]) {
      if (onlySent && !pending.sent) continue
      this.#calls.delete(id)
      pending.reject(new Error(reason))
    }
  }

  #progress(update: BootProgress): void {
    this.progress = update
    try { this.onProgress?.(update) } catch {}
  }

  #connect(cid: number): void {
    const socket = this.#sockets.get(cid)!
    this.#post({ t: 'connect', tab: this.#tab, cid })
    socket.connected = true
    for (const text of socket.queue.splice(0)) this.#post({ t: 'send', tab: this.#tab, cid, text })
  }

  #sendCall(id: number): void {
    const pending = this.#calls.get(id)!
    pending.sent = true
    this.#post({ t: 'call', tab: this.#tab, id, call: pending.call, args: pending.args })
  }
}

/** The leader's side: one Worker connection per follower socket. */
class FollowerServer {
  #id: string
  #host: WorkerHost
  #post: (message: object) => void
  #conns = new Map<string, number>()

  constructor(id: string, host: WorkerHost, post: (message: object) => void) {
    this.#id = id
    this.#host = host
    this.#post = post
  }

  get served(): number { return this.#conns.size }

  announce(): void { this.#post({ t: 'leader', from: this.#id, progress: this.#host.progress }) }

  receive(m: any): void {
    const key = `${m.tab}\u0000${m.cid}`
    switch (m.t) {
      case 'hello': this.announce(); break
      case 'connect': {
        if (this.#conns.has(key)) break
        const to = m.tab
        const cid = m.cid
        const local = this.#host._open({
          deliver: (text) => this.#post({ t: 'frame', from: this.#id, to, cid, text }),
          ended: (code, reason) => {
            this.#conns.delete(key)
            this.#post({ t: 'closed', from: this.#id, to, cid, code, reason })
          },
        })
        if (local === null) {
          this.#post({ t: 'closed', from: this.#id, to, cid, code: this.#host.deadCode, reason: this.#host.deadReason ?? 'the web executor is dead' })
        } else {
          this.#conns.set(key, local)
        }
        break
      }
      case 'send': {
        const local = this.#conns.get(key)
        if (local !== undefined) this.#host._send(local, m.text)
        break
      }
      case 'close': {
        const local = this.#conns.get(key)
        if (local === undefined) break
        this.#conns.delete(key)
        this.#host._close(local, true)
        break
      }
      case 'gone': {
        const prefix = `${m.tab}\u0000`
        for (const [k, local] of [...this.#conns]) {
          if (!k.startsWith(prefix)) continue
          this.#conns.delete(k)
          this.#host._close(local, true)
        }
        break
      }
      case 'call': {
        const reply = (fields: object) => this.#post({ t: 'reply', from: this.#id, to: m.tab, id: m.id, ...fields })
        this.#host.call(m.call, m.args).then(
          (result) => reply({ ok: true, result }),
          (error) => reply({ ok: false, error: error instanceof Error ? error.message : String(error) }),
        )
        break
      }
    }
  }

  /** The leader stops: followers learn it, then the Worker connections close. */
  stop(): void {
    this.#post({ t: 'bye', from: this.#id })
    for (const local of this.#conns.values()) this.#host._close(local, true)
    this.#conns.clear()
  }
}

/** Joins this tab to the origin's web executor: as follower now, as leader once it holds the lock. */
export function startTab(options: TabOptions): Tab {
  const lockName = options.lockName ?? executorNames().lock
  const locks = options.locks ?? (globalThis.navigator as unknown as { locks: LocksLike }).locks
  const makeChannel = options.makeChannel ?? ((name: string) => new BroadcastChannel(name) as unknown as ChannelLike)
  const id = newId()
  const channel = makeChannel(options.channelName ?? executorNames().channel)
  const post = (message: object) => { if (role !== 'closed') channel.postMessage(message) }

  let role: TabRole = 'follower'
  const remote = new RemoteBackend(id, post)
  let backend: SocketBackend = remote
  let leader: Leader | null = null
  /** The host `startLeader` is booting, from its creation until this tab leads. */
  let booting: WorkerHost | null = null
  /** Ops sent on the relay before this tab booted: `attach` moves them to its Worker. */
  type Early = { name: string; args: unknown; moved: boolean; held: boolean; resolve: (v: unknown) => void; reject: (e: Error) => void }
  const startup = new Set<Early>()
  let server: FollowerServer | null = null
  let releaseLock: (() => void) | null = null
  const abort = new AbortController()
  let leadingHooks!: { resolve: () => void; reject: (e: Error) => void }
  const leading = new Promise<void>((resolve, reject) => { leadingHooks = { resolve, reject } })
  leading.catch(() => {})

  // Each outer socket keeps the backend it opened on: a socket from before a role change
  // still talks to (and is closed by) the old one.
  const owned = new Map<number, { backend: SocketBackend; inner: number }>()
  let nextCid = 0
  const switching: SocketBackend = {
    get deadReason() { return role === 'closed' ? 'this tab closed its web executor' : backend.deadReason },
    get deadCode() { return role === 'closed' ? CLOSE_GOING_AWAY : backend.deadCode },
    _open(end) {
      if (role === 'closed') return null
      const inner = backend._open(end)
      if (inner === null) return null
      const cid = ++nextCid
      owned.set(cid, { backend, inner })
      return cid
    },
    _send(cid, text) {
      const o = owned.get(cid)
      if (o) o.backend._send(o.inner, text)
    },
    _close(cid, tellWorker) {
      const o = owned.get(cid)
      if (!o) return
      owned.delete(cid)
      o.backend._close(o.inner, tellWorker)
    },
  }

  const tab: Tab = {
    WorkerSocket: makeWorkerSocket(switching),
    get progress() { return leader ? leader.host.progress : booting?.progress ?? remote.progress },
    onProgress: null,
    get role() { return role },
    leading,
    call(name, args = {}) {
      if (role === 'closed') return Promise.reject(new Error('this tab closed its web executor'))
      if (leader) return leader.host.call(name, args)
      // While this tab boots, every op goes to its own Worker: the early ones answer at once,
      // the rest wait there for `ready` (`worker.ts`). The relay would hold them until a leader
      // announces, and this tab's own announce comes only after boot.
      if (booting) return booting.call(name, args)
      // Before this tab's lock grant (Connect calls `agent.peek` right after `startTab`): the
      // op waits on the relay for a leader, but if this tab gets the lock first, `attach`
      // moves it to the booting Worker. One a leader may already run stays (unless it is an
      // early read); a failed early read retries once on this tab's Worker.
      return new Promise((resolve, reject) => {
        const early: Early = { name, args, moved: false, held: remote.hasLeader && !EARLY_OPS.has(name), resolve, reject }
        startup.add(early)
        remote.call(name, args).then(
          (result) => { if (!early.moved) { startup.delete(early); resolve(result) } },
          (error) => {
            if (early.moved) return
            startup.delete(early)
            const host = leader?.host ?? booting
            if (host && role !== 'closed' && EARLY_OPS.has(name)) host.call(name, args).then(resolve, reject)
            else reject(error)
          },
        )
      })
    },
    get served() { return server?.served ?? 0 },
    onRoleChange: null,
    close() {
      if (role === 'closed') return
      server?.stop()
      remote.end(CLOSE_GOING_AWAY, 'this tab closed its web executor')
      const stopping = leader
      role = 'closed'
      channel.close()
      abort.abort()
      leadingHooks.reject(new Error('this tab closed before it led'))
      // The lock goes only after the Worker stopped: the next leader must not open the store
      // (OPFS SAHPool: one owner) while this Worker still holds it.
      const release = releaseLock
      if (stopping) void Promise.resolve().then(() => stopping.stop()).catch(() => {}).finally(() => release?.())
      else release?.()
      notify()
    },
  }

  channel.onmessage = (event) => {
    if (role === 'closed') return
    // A tab that opens while this one boots: give it the latest update now, the rest follows live.
    const hello = event.data as { t?: string }
    if (!server && booting?.progress && hello?.t === 'hello') {
      post({ t: 'progress', from: id, progress: booting.progress })
    }
    if (server) server.receive(event.data)
    else remote.receive(event.data)
  }

  // A listener bug must not decide the lock: its error is reported, as `WorkerSocket` does.
  const report = (error: unknown) => {
    const raise = (globalThis as { reportError?: (error: unknown) => void }).reportError
    if (typeof raise === 'function') raise(error)
    else queueMicrotask(() => { throw error })
  }
  const notify = () => {
    try {
      tab.onRoleChange?.(role)
    } catch (error) {
      report(error)
    }
  }
  const progress = (update: BootProgress) => {
    try {
      tab.onProgress?.(update)
    } catch (error) {
      report(error)
    }
  }
  remote.onProgress = progress

  const becomeLeader = async (): Promise<void> => {
    if (role === 'closed') return
    let started: Leader
    // Progress is wired at host creation: the booting Worker's updates reach this tab (and the
    // followers, which take them once this tab announces) from the first one, and the latest is
    // kept on the host for whoever attaches `onProgress` later.
    const attach = (host: WorkerHost) => {
      booting = host
      host.onProgress = (update) => {
        if (role === 'closed') return
        post({ t: 'progress', from: id, progress: update })
        progress(update)
      }
      if (host.progress) progress(host.progress)
      // This tab holds the lock, so no leader will answer the relay: its sockets that wait for
      // one move to this Worker, which queues their frames until boot ends, and new sockets
      // open there. A mutation sent from an early prompt then runs on this tab's own core.
      if (backend === remote) {
        backend = host
        for (const waiting of remote.takeWaiting()) {
          const outer = [...owned].find(([, o]) => o.backend === remote && o.inner === waiting.cid)
          if (!outer) continue
          const inner = host._open(waiting.end)
          if (inner === null) { waiting.end.ended(host.deadCode, host.deadReason ?? 'the web executor is dead', false); owned.delete(outer[0]); continue }
          owned.set(outer[0], { backend: host, inner })
          for (const text of waiting.queue) host._send(inner, text)
        }
      }
      for (const early of [...startup]) {
        if (early.held) continue
        startup.delete(early)
        early.moved = true
        host.call(early.name, early.args).then(early.resolve, early.reject)
      }
    }
    try {
      started = await options.startLeader(attach)
    } catch (error) {
      booting = null
      // No Worker here: new sockets wait on the relay again (the dead host ends its own).
      if (role === 'follower') backend = remote
      // No Worker here: give the lock up, so another tab may try; this tab keeps following.
      leadingHooks.reject(error instanceof Error ? error : new Error(String(error)))
      return
    }
    if (role !== 'follower') {
      // Closed while booting: the lock goes only once this Worker stopped (one store owner).
      await Promise.resolve().then(() => started.stop()).catch(() => {})
      return
    }
    // The release promise exists before anything outside runs: a `close()` from a listener
    // then finds `releaseLock` set and lets the lock go after the stop.
    const held = new Promise<void>((resolve) => { releaseLock = resolve })
    leader = started
    // Our follower sockets talked to the old leader (or waited for one): close them so the
    // clients redial, now on this tab's own Worker.
    remote.end(CLOSE_LEADER_CHANGED, 'this tab now leads the web executor')
    backend = started.host
    if (booting !== started.host) attach(started.host)
    booting = null
    server = new FollowerServer(id, started.host, post)
    role = 'leader'
    server.announce()
    leadingHooks.resolve()
    notify()
    await held
  }

  locks.request(lockName, { mode: 'exclusive', signal: abort.signal }, becomeLeader).catch(() => {})
  post({ t: 'hello', tab: id })
  return tab
}
