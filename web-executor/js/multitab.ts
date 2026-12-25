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
// - Crashes: each tab also holds a lifetime lock (`lockName:f:<tab>`). The leader keeps a
//   pending request on it per follower that connects; the grant is the drop signal a
//   crashed tab cannot send (`gone` covers a clean close). A leader whose own Worker
//   died releases the lead lock and follows again — the lock must not outlive the Worker.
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
//                       {t:'connect', tab, cid, token}       open connection `cid` with its URL token
//                       {t:'close', tab, cid}               end connection `cid`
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

const newId = (): string =>
  (globalThis.crypto as Crypto | undefined)?.randomUUID?.() ?? `${Date.now()}-${Math.random()}`

/** A follower's backend: connections relayed to whichever tab leads now. */
class RemoteBackend implements SocketBackend {
  #tab: string
  #post: (message: object) => void
  #leader: string | null = null
  #sockets = new Map<number, { end: SocketEnd; token: string | null; connected: boolean; queue: string[] }>()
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
        for (const [cid, socket] of this.#sockets) if (socket.token !== null) this.#connect(cid)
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

  constructor(id: string, host: WorkerHost, post: (message: object) => void,
    locks: LocksLike | null, lockName: string) {
    this.#id = id
    this.#host = host
    this.#post = post
    this.#locks = locks
    this.#lockName = lockName
  }

  get served(): number { return this.#conns.size }

  announce(): void { this.#post({ t: 'leader', from: this.#id, progress: this.#host.progress }) }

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
  const id = newId()
  const channel = makeChannel(options.channelName ?? executorNames().channel)
  const post = (message: object) => { if (role !== 'closed') channel.postMessage(message) }

  let role: TabRole = 'follower'
  let remote = new RemoteBackend(id, post)
  let backend: SocketBackend = remote
  let leader: Leader | null = null
  /** The host `startLeader` is booting, from its creation until this tab leads. */
  let booting: WorkerHost | null = null
  let server: FollowerServer | null = null
  let releaseLock: (() => void) | null = null
  let releaseLifeLock: (() => void) | null = null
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

  const tab: Tab = {
    WorkerSocket: makeWorkerSocket(switching),
    get progress() { return leader ? leader.host.progress : booting?.progress ?? remote.progress },
    onProgress: null,
    get role() { return role },
    leading,
    call(name, args = {}) {
      if (role === 'closed') return Promise.reject(new Error('this tab closed its web executor'))
      return leader ? leader.host.call(name, args) : remote.call(name, args)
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
      releaseLifeLock?.()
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
    }
    try {
      started = await options.startLeader(attach)
    } catch (error) {
      booting = null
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
    server = new FollowerServer(id, started.host, post, locks ?? null, lockName)
    role = 'leader'
    server.announce()
    leadingHooks.resolve()
    notify()
    // A dead Worker answers nothing ever again: stop leading so the lock goes to a
    // tab that boots one. Without it the lock outlives the Worker and no tab leads
    // while this page stays open (a crash of the tab itself releases it anyway).
    const death = started.host.dead.then(async () => {
      if (role !== 'leader' || leader !== started) return
      server?.stop()
      server = null
      leader = null
      await Promise.resolve().then(() => started.stop()).catch(() => {})
      if (role !== 'leader') return
      // Back to following: a fresh remote (the old one ended at the takeover)
      // picks up the next leader's announce.
      remote = new RemoteBackend(id, post)
      backend = remote
      role = 'follower'
      notify()
      releaseLock?.()
    })
    await Promise.race([held, death])
  }

  // Held for this tab's life: the leader's pending request on it grants when the tab
  // is gone — the crash signal `gone` cannot send. Requested before `hello` so it is
  // first in the queue and can only ever be granted to this tab before the watch.
  locks?.request(`${lockName}:f:${id}`, { signal: abort.signal },
    () => new Promise<void>((resolve) => { releaseLifeLock = resolve })).catch(() => {})
  locks.request(lockName, { mode: 'exclusive', signal: abort.signal }, becomeLeader).catch(() => {})
  post({ t: 'hello', tab: id })
  return tab
}
