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
// - Liveness: while it follows, a tab pings the lock holder every `pingMs` and takes any
//   leader-sourced traffic (the pong, a frame, a call reply, progress) as the leader being
//   alive. `silentMs` without traffic — a leader whose page is frozen or bfcached answers
//   nothing — shows up as `tab.leader.unresponsive` (what Connect's status panel reports).
// - Takeover: `takeoverMs` of silence (or `tab.takeover()`) and the follower posts 'stepdown'
//   — the leader's Worker listens on its own BroadcastChannel, so even a dead page's Worker
//   hears it, flushes and closes, letting go of the storage lock and the OPFS handles — and
//   steals the tab lock (`{steal: true}`: a frozen page cannot release it itself). Its own
//   Worker then boots; the queued worker ops are re-issued on it and the follower sockets
//   close 1012, so the clients redial.
// - A leader whose lock was stolen never learns it from the lock itself (the callback's
//   promise never settles): it learns it from the usurper's 'stepdown' or 'leader' message,
//   verified against `locks.query` (a stale announce must not depose a live leader). It then
//   stops its Worker — still one store writer — and follows the new leader.
// - Leader change: the follower's open sockets close with 1012 ("service restart"); the
//   client's reconnect then dials again, lands on the new leader (or on its own Worker, if
//   this tab won the lock), and replays its `events.watch` and its reconnect callbacks there.
//   Calls in flight on the old leader fail with the close, as on any dropped socket. Live
//   query subscriptions are per connection in the core: whoever holds one must subscribe
//   again on `onReconnect` (the same rule as a native socket drop).
// - Crashes: each tab also holds a lifetime lock (`lockName:f:<tab>`). The leader keeps a
//   pending request on it per follower that connects; the grant is the drop signal a
//   crashed tab cannot send (`gone` covers a clean close). A leader whose own Worker
//   died releases the lead lock and follows again — the lock must not outlive the Worker.
//
// Limits:
// - A leader kept in the bfcache (`pagehide` with `persisted`) or frozen keeps the lock and the
//   role for `takeoverMs`; after that a follower takes it over (above).
// - `tab.call` and socket frames have no timeout of their own (see `call`).
// - The stop at a planned close is complete (flush, closed ack, terminate); at `pagehide` it is
//   best effort, and a crash has none.
// - BroadcastChannel messages are not authenticated: any same-origin script can act as an
//   operator connection (as it could reach the Worker before A4). Two apps on one origin pass
//   different `name`s.
//
// Channel messages (every tab sees every message; `to` / `from` address them):
//   follower -> leader: {t:'hello', tab}                     who leads? (sent at start)
//                       {t:'ping', tab}                      are you alive? (every `pingMs`)
//                       {t:'stepdown', from}                 give the lock up: I take it over
//                       {t:'connect', tab, cid, token}       open connection `cid` with its URL token
//                       {t:'close', tab, cid}                end connection `cid`
//                       {t:'send', tab, cid, text}           one client frame
//                       {t:'call', tab, id, call, args}      a worker op (flush, status)
//                       {t:'gone', tab}                      the follower closes: end its connections
//   leader -> follower: {t:'leader', from, progress,         I lead (on taking the lock, on
//                          version, commit}                    hello); `progress` is the Worker's
//                                                            latest boot progress, `version`/
//                                                            `commit` its build (`executor.status`)
//                       {t:'pong', from, to, progress,       I hold the lock — leader or still
//                          version, commit}                    booting (the leader's proof of life)
//                       {t:'bye', from}                      I stop leading (tab close, stepdown)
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

/** How long a new leader waits for its Worker's `executor.status` before announcing without a build. */
const BUILD_PROBE_MS = 1000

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
  request(name: string, options: { mode?: 'exclusive'; steal?: boolean; signal?: AbortSignal },
    callback: (lock: unknown) => Promise<void>): Promise<unknown>
  /** The lock table — a leader checks it still holds the lock before believing a 'leader' claim. */
  query?(): Promise<{ held: { name: string; clientId: string }[]; pending: { name: string }[] }>
}

export interface TabOptions {
  /**
   * Boots this tab's Worker once the tab leads (`startWebExecutor`'s host). `attach` gets the
   * WorkerHost as soon as it exists, before its boot finishes, so boot progress reaches this
   * tab's `onProgress` through the wasm, files, storage and boot phases rather than only
   * after `host.ready` — assigning `host.onProgress` once the start resolves would miss
   * everything up to 'ready'. `abort` ends that Worker at once: the tab calls it when it
   * loses the lock mid-boot (no writes were served yet).
   */
  startLeader: (attach: (host: WorkerHost, abort?: () => void) => void) => Promise<Leader>
  /** The Web Lock name (default `ad4m-web`, `identity.ts`): one leader per name. */
  lockName?: string
  /** The BroadcastChannel name (default `ad4m-web`, `identity.ts`). */
  channelName?: string
  /** How often a follower pings the lock holder (default 2000 ms). */
  pingMs?: number
  /** Silence past this flags the leader `unresponsive` (default 3000 ms). */
  silentMs?: number
  /** Silence past this takes the lock over (default 6000 ms); `autoTakeover: false` keeps it manual. */
  takeoverMs?: number
  autoTakeover?: boolean
  /** Injected for tests; default `navigator.locks`. */
  locks?: LocksLike
  /** Injected for tests; default `BroadcastChannel`. */
  makeChannel?: (name: string) => ChannelLike
}

export type TabRole = 'follower' | 'leader' | 'closed'

/** What a follower knows of the tab that leads (`tab.leader`, `onLeaderChange`). */
export interface LeaderInfo {
  /** The leader tab's id; null while none has answered yet (still searching, or none alive). */
  id: string | null
  /** The leader's executor build (its `executor.status`); null until it announces one. */
  version: string | null
  commit: string | null
  /** No pong or other leader traffic inside `silentMs`: the leader's page is likely frozen. */
  unresponsive: boolean
}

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
  /** The leader this tab follows, or null once this tab leads (or is closed). */
  readonly leader: LeaderInfo | null
  /** Runs when `leader` changes: a new leader, its build arriving, `unresponsive` flipping. */
  onLeaderChange: ((leader: LeaderInfo | null) => void) | null
  /**
   * A worker op (`files.flush`, `storage.status`), here or relayed to the leader. No timeout:
   * it settles with the reply, a leader change, or `close()`. A frozen leader (above) leaves it
   * pending until the takeover re-issues it on the new leader — race it with a timer if that
   * is not soon enough.
   */
  call(name: string, args?: unknown): Promise<unknown>
  /** In the leader: the number of connections it serves for followers. */
  readonly served: number
  /** Called after each role change. */
  onRoleChange: ((role: TabRole) => void) | null
  /** Take the leader lock over now: the holder is asked to step down, the lock is stolen. */
  takeover(): void
  /** Ends this tab's part: lets go of the lock (a leader stops its Worker), ends its sockets. */
  close(): void
}

/** Worker ops answered before boot ends (`worker.ts`'s `early`); the others wait for `ready`. */
const EARLY_OPS = new Set(['agent.peek', 'executor.status', 'log.tail'])

const newId = (): string =>
  (globalThis.crypto as Crypto | undefined)?.randomUUID?.() ?? `${Date.now()}-${Math.random()}`

type CallTarget = { call(name: string, args: unknown): Promise<unknown> }

/** A follower's backend: connections relayed to whichever tab leads now. */
class RemoteBackend implements SocketBackend {
  #tab: string
  #post: (message: object) => void
  #leader: string | null = null
  #leaderBuild: { version: string | null; commit: string | null } = { version: null, commit: null }
  /** The last time any traffic came from a lock holder — a pong, a frame, a reply, progress. */
  #lastHeard = Date.now()
  #sockets = new Map<number, { end: SocketEnd; token: string | null; connected: boolean; queue: string[] }>()
  #calls = new Map<number, { call: string; args: unknown; sent: boolean; resolve: (r: unknown) => void; reject: (e: Error) => void }>()
  #nextCid = 0
  #nextCall = 0
  #endedReason: string | null = null
  /** The leader's latest boot-progress update. */
  progress: BootProgress | null = null
  /** Runs on every boot-progress update the leader relays. */
  onProgress: ((progress: BootProgress) => void) | null = null
  /** Runs when the known leader changes: id, its build, or it went away. */
  onLeader: (() => void) | null = null

  constructor(tab: string, post: (message: object) => void) {
    this.#tab = tab
    this.#post = post
  }

  get deadReason(): string | null { return this.#endedReason }
  get deadCode(): number { return CLOSE_LEADER_CHANGED }
  /** The announced leader's id, or null while none is known. */
  get leaderId(): string | null { return this.#leader }
  get leaderVersion(): string | null { return this.#leaderBuild.version }
  get leaderCommit(): string | null { return this.#leaderBuild.commit }
  /** Milliseconds since a lock holder last answered or sent anything. */
  get silentMs(): number { return this.#endedReason === null ? Date.now() - this.#lastHeard : 0 }

  /** This tab led and now follows again (it was taken over): followable state back. */
  reset(): void {
    this.#leader = null
    this.#leaderBuild = { version: null, commit: null }
    this.#lastHeard = Date.now()
    this.#endedReason = null
  }

  #heard(): void { this.#lastHeard = Date.now() }
  /** A leader announced and has not left: ops sent now go out to it. */
  get hasLeader(): boolean { return this.#leader !== null }

  _register(end: SocketEnd): number | null {
    if (this.#endedReason !== null) return null
    const cid = ++this.#nextCid
    this.#sockets.set(cid, { end, token: null, connected: false, queue: [] })
    return cid
  }

  // The token goes on to the leader, which opens its Worker connection with it: a follower's
  // socket gets the session its URL selects, as a leader's own socket does.
  _connect(cid: number, token: string): void {
    const socket = this.#sockets.get(cid)
    if (!socket || socket.token !== null) return
    socket.token = token
    if (this.#leader !== null) this.#connect(cid)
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
  takeWaiting(): Array<{ cid: number; end: SocketEnd; token: string | null; queue: string[] }> {
    const waiting = []
    for (const [cid, socket] of [...this.#sockets]) {
      if (socket.connected) continue
      this.#sockets.delete(cid)
      waiting.push({ cid, end: socket.end, token: socket.token, queue: socket.queue })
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
    return this.queue(name, args).promise
  }

  /** `call`, with the relay entry's id: `take` can remove it while it is still unsent. */
  queue(name: string, args: unknown): { id: number | null; promise: Promise<unknown> } {
    if (this.#endedReason !== null) return { id: null, promise: Promise.reject(new Error(this.#endedReason)) }
    const id = ++this.#nextCall
    const promise = new Promise((resolve, reject) => {
      this.#calls.set(id, { call: name, args, sent: false, resolve, reject })
      if (this.#leader !== null) this.#sendCall(id)
    })
    return { id, promise }
  }

  /**
   * Removes a queued call that never went out, so it is executed by whoever takes it, and
   * never again by this relay (no later send, no reroute at `end`). False if it went out
   * (a leader may run it) or is already settled; its promise then stays as it is.
   */
  take(id: number): boolean {
    const pending = this.#calls.get(id)
    if (!pending || pending.sent) return false
    this.#calls.delete(id)
    return true
  }

  /** One channel message, as a follower. */
  receive(m: any): void {
    if (this.#endedReason !== null) return
    switch (m.t) {
      case 'leader': this.#heard(); this.#sawLeader(m); return
      case 'pong':
        if (m.to !== this.#tab) return
        this.#heard()
        // A pong is a leadership claim too (the booting leader answers before its first
        // announce). While a leader is known it is only the proof it still lives — and the
        // repair of a 'connect' its boot may have dropped.
        if (this.#leader === null || m.from === this.#leader) this.#sawLeader(m)
        return
      case 'bye':
        if (m.from === this.#leader) {
          this.#heard()
          this.#lost('the leader tab closed')
          this.#leader = null
          this.#leaderBuild = { version: null, commit: null }
          this.onLeader?.()
        }
        return
      case 'progress':
        // Before any leader announced, the only tab that posts progress is the one booting
        // under the lock (one lock holder): a tab that opened mid-boot follows it live.
        if (m.from === this.#leader) { this.#heard(); this.#progress(m.progress as BootProgress) }
        else if (this.#leader === null) this.#progress(m.progress as BootProgress)
        return
    }
    if (m.from !== this.#leader || m.to !== this.#tab) return
    this.#heard()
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

  /**
   * One claim to lead. An announce from another id replaces the leader (the old one's sockets
   * and sent calls close); a pong or a repeated announce of the same one re-issues each
   * 'connect' — the leader's boot may have dropped it, and the server dedups by key.
   */
  #sawLeader(m: any): void {
    if (m.version !== undefined || m.commit !== undefined) {
      const version = m.version ?? null
      const commit = m.commit ?? null
      if (version !== this.#leaderBuild.version || commit !== this.#leaderBuild.commit) {
        this.#leaderBuild = { version, commit }
        this.onLeader?.()
      }
    }
    if (m.from === this.#leader) {
      if (m.progress) this.#progress(m.progress as BootProgress)
      for (const [cid, socket] of this.#sockets) if (socket.token !== null) this.#connect(cid)
      return
    }
    if (this.#leader !== null) this.#lost('the leader tab changed')
    this.#leader = m.from
    if (m.progress) this.#progress(m.progress as BootProgress)
    for (const [cid, socket] of this.#sockets) if (socket.token !== null) this.#connect(cid)
    for (const id of this.#calls.keys()) this.#sendCall(id)
    this.onLeader?.()
  }

  /** Ends every socket and call: this tab stops following (it leads now, or it closes). */
  end(code: number, reason: string, reroute?: CallTarget): void {
    if (this.#endedReason !== null) return
    this.#endedReason = reason
    if (code === CLOSE_GOING_AWAY && this.#leader !== null) this.#post({ t: 'gone', tab: this.#tab })
    this.#endAll(code, reason, { reroute })
  }

  // The connections and calls of the old leader are gone with it: close the sockets (the
  // client redials), fail the calls that went out. Sockets opened from now on wait for the
  // next leader.
  #lost(reason: string): void {
    this.#endAll(CLOSE_LEADER_CHANGED, reason, { onlySent: true })
  }

  #endAll(code: number, reason: string, options?: { onlySent?: boolean; reroute?: CallTarget }): void {
    for (const socket of [...this.#sockets.values()]) socket.end.ended(code, reason, true)
    this.#sockets.clear()
    for (const [id, pending] of [...this.#calls]) {
      if (options?.onlySent && !pending.sent) continue
      this.#calls.delete(id)
      // A call that never went out is re-issued on the new backend (this tab's own Worker when
      // it just took over), not failed: it was queued, not lost.
      if (!pending.sent && options?.reroute) {
        options.reroute.call(pending.call, pending.args).then(pending.resolve, pending.reject)
      } else {
        pending.reject(new Error(reason))
      }
    }
  }

  #progress(update: BootProgress): void {
    this.progress = update
    try { this.onProgress?.(update) } catch {}
  }

  #connect(cid: number): void {
    const socket = this.#sockets.get(cid)!
    this.#post({ t: 'connect', tab: this.#tab, cid, token: socket.token })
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
  #locks: LocksLike | null
  #lockName: string
  #conns = new Map<string, { local: number; end: SocketEnd }>()
  // A crashed follower sends no `gone` (that needs a clean close): each tab holds a
  // lifetime lock `lockName:f:<tab>` and the leader keeps a pending request on it.
  // The browser grants that request exactly when the tab's lock goes — crash or
  // close — which is the drop signal. A `gone` only beats it to it.
  #watched = new Map<string, AbortController>()
  /** This Worker's `executor.status`, announced so a follower can compare builds. */
  build: { version: string | null; commit: string | null } | null = null

  constructor(id: string, host: WorkerHost, post: (message: object) => void,
    locks: LocksLike | null, lockName: string) {
    this.#id = id
    this.#host = host
    this.#post = post
    this.#locks = locks
    this.#lockName = lockName
  }

  get served(): number { return this.#conns.size }

  announce(): void {
    this.#post({
      t: 'leader', from: this.#id, progress: this.#host.progress,
      version: this.build?.version, commit: this.build?.commit,
    })
  }

  #watch(tab: string): void {
    if (!this.#locks || this.#watched.has(tab)) return
    const control = new AbortController()
    this.#watched.set(tab, control)
    // Requested after the follower's own request (it went out before its `connect`),
    // so this grant can only mean the follower's lock was released, not that it was
    // never taken.
    this.#locks.request(`${this.#lockName}:f:${tab}`, { signal: control.signal }, async () => {
      this.#watched.delete(tab)
      this.dropTab(tab)
    }).catch(() => {})
  }

  /** Every connection `tab` opened ends: it closed (`gone`) or its lock went (crash). */
  dropTab(tab: string): void {
    const prefix = `${tab}\u0000`
    for (const [k, conn] of [...this.#conns]) {
      if (!k.startsWith(prefix)) continue
      // `end.ended` is also what posts the follower's `closed`; `_close` then
      // detaches the Worker connection (the Worker's own `closed` finds it gone).
      conn.end.ended(CLOSE_LEADER_CHANGED, 'the follower tab is gone', true)
      this.#host._close(conn.local, true)
    }
  }

  receive(m: any): void {
    const key = `${m.tab}\u0000${m.cid}`
    switch (m.t) {
      case 'hello': this.announce(); break
      case 'connect': {
        if (this.#conns.has(key)) break
        const to = m.tab
        const cid = m.cid
        // A follower's token is honoured as its own socket's would be; a missing or non-string
        // one is refused (policy violation), never turned into the empty operator token.
        if (typeof m.token !== 'string') {
          this.#post({ t: 'closed', from: this.#id, to, cid, code: 1008, reason: 'the connect carried no token' })
          break
        }
        const end: SocketEnd = {
          deliver: (text) => this.#post({ t: 'frame', from: this.#id, to, cid, text }),
          ended: (code, reason) => {
            this.#conns.delete(key)
            this.#post({ t: 'closed', from: this.#id, to, cid, code, reason })
          },
        }
        const local = this.#host._register(end)
        if (local === null) {
          this.#post({ t: 'closed', from: this.#id, to, cid, code: this.#host.deadCode, reason: this.#host.deadReason ?? 'the web executor is dead' })
        } else {
          this.#conns.set(key, { local, end })
          this.#host._connect(local, m.token)
          this.#watch(to)
        }
        break
      }
      case 'send': {
        const conn = this.#conns.get(key)
        if (conn !== undefined) this.#host._send(conn.local, m.text)
        break
      }
      case 'close': {
        const conn = this.#conns.get(key)
        if (conn === undefined) break
        this.#conns.delete(key)
        this.#host._close(conn.local, true)
        break
      }
      case 'gone': {
        this.#watched.get(m.tab)?.abort()
        this.#watched.delete(m.tab)
        this.dropTab(m.tab)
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
    for (const control of this.#watched.values()) control.abort()
    this.#watched.clear()
    for (const conn of this.#conns.values()) this.#host._close(conn.local, true)
    this.#conns.clear()
  }
}

/** Joins this tab to the origin's web executor: as follower now, as leader once it holds the lock. */
export function startTab(options: TabOptions): Tab {
  const lockName = options.lockName ?? executorNames().lock
  const locks = options.locks ?? (globalThis.navigator as unknown as { locks: LocksLike }).locks
  const makeChannel = options.makeChannel ?? ((name: string) => new BroadcastChannel(name) as unknown as ChannelLike)
  const pingMs = options.pingMs ?? 2000
  const silentMs = options.silentMs ?? 3000
  const takeoverMs = options.takeoverMs ?? 6000
  const id = newId()
  const channel = makeChannel(options.channelName ?? executorNames().channel)
  const post = (message: object) => { if (role !== 'closed') channel.postMessage(message) }

  let role: TabRole = 'follower'
  let remote = new RemoteBackend(id, post)
  let backend: SocketBackend = remote
  let leader: Leader | null = null
  /** The host `startLeader` is booting, from its creation until this tab leads. */
  let booting: WorkerHost | null = null
  /** Ops sent on the relay before this tab booted: `attach` moves them to its Worker. */
  type Early = { name: string; args: unknown; relayId: number | null; moved: boolean; held: boolean; resolve: (v: unknown) => void; reject: (e: Error) => void }
  const startup = new Set<Early>()
  let server: FollowerServer | null = null
  let releaseLock: (() => void) | null = null
  /** True while our lock request's callback runs: we hold it (or, if stolen, think we do). */
  let holdingLock = false
  /** The clientId the lock table records for our grant; a 'leader' claim checks against it. */
  let myClientId: string | null = null
  /**
   * The leadership generation: bumped on every grant, on a lock lost mid-boot and on a
   * demotion. A boot checks it after each await (the clientId read, the Worker boot, the build
   * probe) and goes no further — no storage, no announce — once it moved.
   */
  let generation = 0
  /** Ends the Worker `startLeader` is booting (`attach`'s `abort`), until this tab leads. */
  let abortBoot: (() => void) | null = null
  /** The planned stop of a Worker that is ready but not yet announced (the build probe), until
   *  this tab leads. One shared stop: close and the boot both await the same flush. */
  let stopReady: (() => Promise<void>) | null = null
  let stealing = false
  /** A steal grant that landed after a live leader announced: to hand back, not to boot on. */
  let stealCancelled = false
  let lockAbort = new AbortController()
  let unresponsive = false
  let releaseLifeLock: (() => void) | null = null
  /** The lifetime lock's own controller: `lockAbort` is aborted and remade on every lock
   *  transition, this one only when the tab closes — the lock outlives every leadership change. */
  const lifeAbort = new AbortController()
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
    _register(end) {
      if (role === 'closed') return null
      const inner = backend._register(end)
      if (inner === null) return null
      const cid = ++nextCid
      owned.set(cid, { backend, inner })
      return cid
    },
    _connect(cid, token) {
      const o = owned.get(cid)
      if (o) o.backend._connect(o.inner, token)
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

  const tab: Tab = {
    WorkerSocket: makeWorkerSocket(switching),
    get progress() { return leader ? leader.host.progress : booting?.progress ?? remote.progress },
    onProgress: null,
    get role() { return role },
    leading,
    get leader() {
      if (role !== 'follower') return null
      return {
        id: remote.leaderId,
        version: remote.leaderVersion,
        commit: remote.leaderCommit,
        unresponsive,
      }
    },
    onLeaderChange: null,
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
        const relayed = remote.queue(name, args)
        const early: Early = { name, args, relayId: relayed.id, moved: false, held: remote.hasLeader && !EARLY_OPS.has(name), resolve, reject }
        startup.add(early)
        relayed.promise.then(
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
    takeover() { takeOver() },
    close() {
      if (role === 'closed') return
      server?.stop()
      remote.end(CLOSE_GOING_AWAY, 'this tab closed its web executor')
      const stopping = leader
      role = 'closed'
      // Fence a boot in progress at once: a new generation (the boot goes no further after its
      // next await, and stops its Worker), the startup ops rejected, and the attached Worker
      // aborted — its queued ops and socket frames die with it instead of running once storage
      // is ready. The lock stays held by the boot's callback until `startLeader` settled and
      // that Worker stopped (one store owner).
      generation++
      const abort = abortBoot
      const bootHost = booting
      const readyStop = stopReady
      abortBoot = null
      stopReady = null
      booting = null
      for (const early of [...startup]) {
        startup.delete(early)
        early.moved = true
        early.reject(new Error('this tab closed its web executor'))
      }
      // A ready Worker (the build probe still out) may hold completed writes: it stops through
      // the planned stop — flush, worker.close, then the host ends — never a bare shutDown that
      // marks the live host dead first. The boot awaits that same stop before the lock goes.
      if (abort) abort()
      else if (readyStop) void readyStop().catch(() => {})
      else bootHost?.shutDown('this tab closed its web executor')
      channel.close()
      clearInterval(liveness)
      lockAbort.abort()
      lifeAbort.abort()
      releaseLifeLock?.()
      leadingHooks.reject(new Error('this tab closed before it led'))
      // The lock goes only after the Worker stopped: the next leader must not open the store
      // (OPFS SAHPool: one owner) while this Worker still holds it.
      const release = releaseLock
      if (stopping) void Promise.resolve().then(() => stopping.stop()).catch(() => {}).finally(() => release?.())
      else release?.()
      notify()
      leaderChanged()
    },
  }

  const leaderChanged = () => {
    // We were stealing while another tab announced: it won — queue again, as a follower.
    // (`holdingLock`: our own steal already granted and is booting — it is not to abort.)
    if (stealing && role === 'follower' && !holdingLock && remote.leaderId !== null) {
      stealing = false
      // A steal request takes no signal, so it cannot be aborted: if its grant still lands,
      // `becomeLeader` hands it straight back (see stealCancelled).
      stealCancelled = true
      lockAbort.abort()
      lockAbort = new AbortController()
      requestLock(false)
    }
    try {
      tab.onLeaderChange?.(tab.leader)
    } catch (error) {
      report(error)
    }
  }
  remote.onLeader = leaderChanged

  const requestLock = (steal: boolean) => {
    // `signal` and `steal` are mutually exclusive in the Web Locks spec (a steal is
    // unabortable — `stealCancelled` is the release path for a grant that comes too late).
    const opts = steal
      ? { mode: 'exclusive' as const, steal: true }
      : { mode: 'exclusive' as const, signal: lockAbort.signal }
    let granted = false
    void locks.request(lockName, opts, () => { granted = true; return becomeLeader() }).catch(() => {
      if (steal) stealing = false
      // A request that was granted and then rejects had its lock stolen (Web Locks: AbortError).
      if (granted) lockLost()
    })
  }

  /** Our granted lock was stolen: a leader demotes, a boot in progress stops where it is. */
  const lockLost = () => {
    if (role === 'closed') return
    if (role === 'leader') {
      demote('another tab took the leader lock over')
      return
    }
    if (!holdingLock) return
    generation++
    holdingLock = false
    myClientId = null
    const abort = abortBoot
    abortBoot = null
    booting = null
    // Sockets moved to the aborted Worker end with it and redial on the relay.
    backend = remote
    abort?.()
    lockAbort = new AbortController()
    requestLock(false)
  }

  /** Post 'stepdown' (the old Worker's own channel hears it even with the page frozen), then steal. */
  const takeOver = () => {
    if (role !== 'follower' || stealing || holdingLock) return
    stealing = true
    post({ t: 'stepdown', from: id })
    lockAbort.abort()
    lockAbort = new AbortController()
    requestLock(true)
  }

  /** Is the lock held at all — the announced leader, or a holder that never announced? */
  const lockHeld = async (): Promise<boolean> => {
    if (remote.leaderId !== null) return true
    // No `query` to check with: steal grants at once on a free lock, so going ahead is safe.
    if (!locks.query) return true
    try {
      return (await locks.query()).held.some((lock) => lock.name === lockName)
    } catch {
      return false
    }
  }

  // The leader's sign of life, and the takeover: a follower pings; silence past `takeoverMs`
  // while the lock is held elsewhere steals it. A lock that is free (the leader closed, a
  // zombie page's release the browser already ran) just grants our pending request.
  const liveness = setInterval(() => {
    if (role !== 'follower') return
    post({ t: 'ping', tab: id })
    const silent = remote.silentMs > silentMs
    if (silent !== unresponsive) {
      unresponsive = silent
      leaderChanged()
    }
    if (!silent || remote.silentMs <= takeoverMs || options.autoTakeover === false || stealing || holdingLock) return
    void lockHeld().then((held) => {
      if (held) {
        takeOver()
      } else if (role === 'follower' && remote.leaderId === null && remote.silentMs > takeoverMs) {
        // No lock holder and no grant: our request may have been dropped — ask again.
        lockAbort.abort()
        lockAbort = new AbortController()
        requestLock(false)
      }
    })
  }, pingMs)

  /** We led; a 'stepdown' or a verified 'leader' claim ends it: stop the Worker, then follow. */
  const demote = (reason: string) => {
    if (role !== 'leader') return
    const stopping = leader
    generation++
    server?.stop()
    server = null
    leader = null
    holdingLock = false
    const release = releaseLock
    releaseLock = null
    role = 'follower'
    stealing = false
    unresponsive = false
    remote.reset()
    backend = remote
    notify()
    leaderChanged()
    // Its Worker stopped — still one writer on the store — and its 'dead' closes our sockets,
    // so this tab's clients redial and land on the new leader.
    if (stopping) {
      void Promise.resolve().then(() => stopping.stop()).catch(() => {})
      // 'dead' usually ends the host's sockets; if the Worker died without its post landing
      // yet, end them ourselves after a moment so the clients can redial.
      setTimeout(() => {
        if (stopping.host.deadReason === null) stopping.host.shutDown(reason)
      }, 3000)
    }
    release?.()
    post({ t: 'hello', tab: id })
    lockAbort = new AbortController()
    requestLock(false)
  }

  /** Another tab announced while we lead: depose us only if the lock really left our hands. */
  const confirmLoss = async () => {
    if (role !== 'leader') return
    const heldByUs = await locks.query?.().then(
      (q) => q.held.find((l) => l.name === lockName)?.clientId === myClientId,
      () => true,
    ) ?? false
    if (role !== 'leader') return
    if (heldByUs) server?.announce()   // a stale claim: assert we still lead
    else demote('another tab took the leader lock over')
  }

  const becomeLeader = async (): Promise<void> => {
    if (role === 'closed') return
    if (stealCancelled) {
      // The steal request granted after another tab already announced: handing the grant back
      // releases the lock at once — booting on it would be two leaders (the announcer holds
      // nothing yet and confirms the table, but we must not rip its lock away).
      stealCancelled = false
      return
    }
    holdingLock = true
    const gen = ++generation
    // Read right after the grant; a steal in the gap bumps `generation` (lockLost), so a
    // clientId read from the other tab's grant is never kept.
    const clientId = await locks.query?.().then(
      (q) => q.held.find((l) => l.name === lockName)?.clientId ?? null,
      () => null,
    ) ?? null
    if (gen !== generation) return
    myClientId = clientId
    let started: Leader
    // Progress is wired at host creation: the booting Worker's updates reach this tab (and the
    // followers, which take them once this tab announces) from the first one, and the latest is
    // kept on the host for whoever attaches `onProgress` later.
    const attach = (host: WorkerHost, abort?: () => void) => {
      if (gen !== generation) { abort?.(); return }
      booting = host
      abortBoot = abort ?? null
      // Chained: whatever the host already runs on a post (the worker-start timing) keeps running.
      const before = host.onProgress
      host.onProgress = (update) => {
        try { before?.(update) } catch {}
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
          const inner = host._register(waiting.end)
          if (inner === null) { waiting.end.ended(host.deadCode, host.deadReason ?? 'the web executor is dead', false); owned.delete(outer[0]); continue }
          owned.set(outer[0], { backend: host, inner })
          // No token yet: the socket's own timer connects it, through `owned`, with the token
          // its URL names. An empty one here would open an operator session.
          if (waiting.token !== null) host._connect(inner, waiting.token)
          for (const text of waiting.queue) host._send(inner, text)
        }
      }
      for (const early of [...startup]) {
        if (early.held) continue
        // The relay entry moves with it: taken out of the relay's queue, so neither a later
        // leader announce nor the reroute at promotion (`remote.end`) runs it a second time.
        // One that already went out (an early read a leader may answer) runs here too: reads
        // only, and the relay's answer is ignored (`moved`).
        const taken = early.relayId !== null && remote.take(early.relayId)
        if (!taken && !EARLY_OPS.has(early.name)) continue
        startup.delete(early)
        early.moved = true
        host.call(early.name, early.args).then(early.resolve, early.reject)
      }
    }
    try {
      started = await options.startLeader(attach)
    } catch (error) {
      if (gen !== generation) return   // lost mid-boot: lockLost already handled it
      booting = null
      abortBoot = null
      // No Worker here: new sockets wait on the relay again (the dead host ends its own).
      if (role === 'follower') backend = remote
      // No Worker here: give the lock up, so another tab may try; this tab keeps following.
      holdingLock = false
      leadingHooks.reject(error instanceof Error ? error : new Error(String(error)))
      return
    }
    abortBoot = null
    let stopping: Promise<void> | null = null
    const stopStarted = () => (stopping ??= Promise.resolve().then(() => started.stop()))
    stopReady = stopStarted
    if (gen !== generation) {
      // The lock was taken while this Worker booted: it never serves; stop it (lockLost has
      // already asked for the lock again).
      await stopStarted().catch(() => {})
      return
    }
    if (role !== 'follower') {
      // Closed while booting: the lock goes only once this Worker stopped (one store owner).
      holdingLock = false
      await stopStarted().catch(() => {})
      return
    }
    // The build a follower compares its own against; missing on an executor that predates the
    // op, so the announce goes out without it then. Read before this tab takes the role: a
    // lock lost meanwhile leaves nothing to undo. Bounded: leading must not wait on a Worker
    // that never answers the op (a test double, or a Worker still busy) — the announce then
    // goes out without a build.
    let build: { version: string | null; commit: string | null } | null = null
    // Bounded: leading must not wait on a Worker that never answers the op (a test double, or a
    // Worker still busy) — the announce then goes out without a build.
    try {
      const status = await Promise.race([
        started.host.call('executor.status') as Promise<{ version?: string; commit?: string } | undefined>,
        new Promise<undefined>((resolve) => setTimeout(() => resolve(undefined), BUILD_PROBE_MS)),
      ])
      if (status) build = { version: status.version ?? null, commit: status.commit ?? null }
    } catch {}
    if (gen !== generation || role !== 'follower') {
      // Lost during the probe (never announce on a lock another tab holds now), or closed.
      if (gen === generation) holdingLock = false
      await stopStarted().catch(() => {})
      return
    }
    // The release promise exists before anything outside runs: a `close()` from a listener
    // then finds `releaseLock` set and lets the lock go after the stop.
    const held = new Promise<void>((resolve) => { releaseLock = resolve })
    stopReady = null
    leader = started
    backend = started.host
    // Our follower sockets talked to the old leader (or waited for one): close them so the
    // clients redial, now on this tab's own Worker. Calls that never went out are re-issued
    // on it — they were queued, not lost.
    remote.end(CLOSE_LEADER_CHANGED, 'this tab now leads the web executor', started.host)
    if (booting !== started.host) attach(started.host)
    booting = null
    server = new FollowerServer(id, started.host, post, locks ?? null, lockName)
    server.build = build
    role = 'leader'
    stealing = false
    server.announce()
    leadingHooks.resolve()
    notify()
    leaderChanged()
    // A dead Worker answers nothing ever again: stop leading so the lock goes to a
    // tab that boots one. Without it the lock outlives the Worker and no tab leads
    // while this page stays open (a crash of the tab itself releases it anyway).
    const death = started.host.dead.then(() => {
      if (role !== 'leader' || leader !== started) return
      demote('the Worker died')
    })
    await Promise.race([held, death])
    holdingLock = false
  }

  channel.onmessage = (event) => {
    if (role === 'closed') return
    const m = event.data
    if (m?.t === 'ping') {
      // Only a lock holder answers — serving leader or still booting: the pong is what the
      // follower takes as proof of life.
      if (holdingLock) {
        post({
          t: 'pong', from: id, to: m.tab,
          progress: leader?.host.progress ?? null,
          version: server?.build?.version ?? null,
          commit: server?.build?.commit ?? null,
        })
      }
      return
    }
    // A tab that opens while this one boots: give it the latest update now, the rest follows live.
    if (m?.t === 'hello' && !server && booting?.progress) {
      post({ t: 'progress', from: id, progress: booting.progress })
    }
    if (m?.t === 'stepdown' && role === 'leader') {
      demote('this tab was told to step down')
      return
    }
    if (m?.t === 'leader' && role === 'leader' && m.from !== id) {
      void confirmLoss()
      return
    }
    if (server) server.receive(m)
    else remote.receive(m)
  }

  // Held for this tab's life: the leader's pending request on it grants when the tab
  // is gone — the crash signal `gone` cannot send. Requested before `hello` so it is
  // first in the queue and can only ever be granted to this tab before the watch.
  locks?.request(`${lockName}:f:${id}`, { signal: lifeAbort.signal },
    () => new Promise<void>((resolve) => { releaseLifeLock = resolve })).catch(() => {})
  requestLock(false)
  post({ t: 'hello', tab: id })
  return tab
}
