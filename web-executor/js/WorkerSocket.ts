// The host's side of a web executor Worker: `WorkerHost`, and the `WorkerSocket` class it
// makes, which has the WebSocket surface that `ApiClient` uses (core/src/apiClient.ts
// `_ensureWs`: `onopen`, `onmessage`, `onclose`, `onerror`, `readyState`, `send`, `close`).
// So the unchanged client runs on it:
//
//   new Ad4mClient(url, '', { webSocketImpl: host.WorkerSocket })
//
// The URL and token are ignored: every socket is one operator connection in the core
// (decision 6). As a real socket, it opens on a later task (the client sets its handlers
// first), and closes on a later task too.

import { CLOSE_DEAD, type BootProgress, type FromWorker, type ToWorker } from './protocol.ts'

type Listener = (event: any) => void

const CLOSE_GOING_AWAY = 1001

/** One socket's end as its backend sees it: frames in, and its close. */
export interface SocketEnd {
  deliver(text: string): void
  ended(code: number, reason: string, wasClean: boolean): void
}

/**
 * What a WorkerSocket talks to: a `WorkerHost` (this tab's Worker), or a multi-tab
 * follower's relay to the leader tab (`multitab.ts`).
 */
export interface SocketBackend {
  readonly deadReason: string | null
  readonly deadCode: number
  /** Opens one connection; null when none opens any more. */
  _open(socket: SocketEnd): number | null
  _send(cid: number, text: string): void
  _close(cid: number, tellWorker: boolean): void
}

export class WorkerHost implements SocketBackend {
  /** Resolves with the reason once the Worker is dead; every socket is then closed. */
  readonly dead: Promise<string>
  /** Resolves when the core booted; rejects if the Worker dies first. */
  readonly ready: Promise<void>
  /** A WebSocket class whose sockets are connections to this Worker's core. */
  readonly WorkerSocket: new (url: string, protocols?: string | string[]) => WebSocket
  /** The latest boot-progress update the Worker posted, or null before the first. */
  progress: BootProgress | null = null
  /** Runs on every boot-progress update (assign, or pass at start). */
  onProgress: ((progress: BootProgress) => void) | null = null

  #post: (message: ToWorker) => void
  #sockets = new Map<number, SocketEnd>()
  #nextCid = 0
  #calls = new Map<number, { resolve: (result: unknown) => void; reject: (error: Error) => void }>()
  #nextCallId = 0
  #deadReason: string | null = null
  #deadCode = CLOSE_DEAD
  #resolveDead!: (reason: string) => void
  #readyHooks!: { resolve: () => void; reject: (e: Error) => void }

  constructor(post: (message: ToWorker) => void) {
    this.#post = post
    this.dead = new Promise((resolve) => { this.#resolveDead = resolve })
    this.ready = new Promise((resolve, reject) => { this.#readyHooks = { resolve, reject } })
    this.ready.catch(() => {})
    this.WorkerSocket = makeWorkerSocket(this)
  }

  /** The reason the Worker died, or null while it lives. */
  get deadReason(): string | null { return this.#deadReason }

  /** The close code sockets opened after the end get. */
  get deadCode(): number { return this.#deadCode }

  /** Starts the core: the first message the Worker gets. */
  boot(config: object = {}, logLevel?: string, testFixture?: boolean): void {
    this.#post({ op: 'boot', config: JSON.stringify(config), logLevel, testFixture })
  }

  /** One message from the Worker. */
  receive(message: FromWorker): void {
    switch (message.op) {
      case 'ready': this.#readyHooks.resolve(); break
      case 'progress': {
        this.progress = message.progress
        try { this.onProgress?.(message.progress) } catch {}
        break
      }
      case 'frame': this.#sockets.get(message.cid)?.deliver(message.text); break
      case 'closed': this.#sockets.get(message.cid)?.ended(message.code, message.reason, true); break
      case 'dead': this.died(message.reason); break
      case 'reply': {
        const pending = this.#calls.get(message.id)
        if (!pending) break
        this.#calls.delete(message.id)
        if (message.ok) pending.resolve(message.result)
        else pending.reject(new Error(message.error ?? 'the call op failed'))
        break
      }
    }
  }

  /**
   * A worker op outside the socket protocol (`localLanguage.load`,
   * `localLanguage.unload`, `linkLanguage.attach`, `linkLanguage.detach`):
   * resolves with the op's result, rejects with its error or the Worker's end.
   */
  call(name: string, args: unknown = {}): Promise<unknown> {
    if (this.#deadReason !== null) return Promise.reject(new Error(this.#deadReason))
    const id = ++this.#nextCallId
    const pending = new Promise<unknown>((resolve, reject) => {
      this.#calls.set(id, { resolve, reject })
    })
    this.#post({ op: 'call', id, call: name, args })
    return pending
  }

  /** The Worker is gone (it said so, or it failed or exited): close every socket with `reason`. */
  died(reason: string): void {
    this.#end(CLOSE_DEAD, reason, false)
  }

  /** The host stops the Worker on purpose: every socket closes cleanly, "going away" (1001). */
  shutDown(reason = 'the web executor was stopped'): void {
    this.#end(CLOSE_GOING_AWAY, reason, true)
  }

  #end(code: number, reason: string, wasClean: boolean): void {
    if (this.#deadReason !== null) return
    this.#deadReason = reason
    this.#deadCode = code
    this.#readyHooks.reject(new Error(reason))
    for (const socket of [...this.#sockets.values()]) socket.ended(code, reason, wasClean)
    for (const { reject } of this.#calls.values()) reject(new Error(reason))
    this.#calls.clear()
    this.#resolveDead(reason)
  }

  /** @internal */ _open(socket: SocketEnd): number | null {
    if (this.#deadReason !== null) return null
    const cid = ++this.#nextCid
    this.#sockets.set(cid, socket)
    this.#post({ op: 'connect', cid })
    return cid
  }

  /** @internal */ _send(cid: number, text: string): void {
    this.#post({ op: 'send', cid, text })
  }

  /** @internal */ _close(cid: number, tellWorker: boolean): void {
    if (!this.#sockets.delete(cid)) return
    if (tellWorker && this.#deadReason === null) this.#post({ op: 'close', cid })
  }

  /** @internal */ _post(message: ToWorker): void {
    this.#post(message)
  }
}

/** Calls `listener`; an error it throws goes to the global error handler, not to the caller. */
function callListener(listener: Listener, self: unknown, event: object): void {
  try {
    listener.call(self, event)
  } catch (error) {
    const report = (globalThis as { reportError?: (error: unknown) => void }).reportError
    if (typeof report === 'function') report(error)
    else queueMicrotask(() => { throw error })
  }
}

/** The WebSocket class whose sockets are connections of `host`. */
export function makeWorkerSocket(host: SocketBackend) {
  return class WorkerSocket {
    /**
     * A channel this class makes cannot silently drop: frames cross by
     * postMessage, and every end arrives as a close — the Worker's `dead`
     * (1011), a leader change (1012), a planned stop (1001). Silence on it
     * means the other side is busy, never that the channel died, so ApiClient
     * runs none of the machinery that finds a silently-dead network path on
     * it: no pings, no silence probe, no redial on a network change
     * (`_noSilentDrop` in core/src/apiClient.ts).
     */
    static readonly noSilentDrop = true

    static readonly CONNECTING = 0
    static readonly OPEN = 1
    static readonly CLOSING = 2
    static readonly CLOSED = 3
    readonly CONNECTING = 0
    readonly OPEN = 1
    readonly CLOSING = 2
    readonly CLOSED = 3

    readonly url: string
    readonly protocol = ''
    readonly extensions = ''
    binaryType = 'blob'
    bufferedAmount = 0
    readyState = 0
    onopen: Listener | null = null
    onmessage: Listener | null = null
    onclose: Listener | null = null
    onerror: Listener | null = null

    #cid: number | null = null
    #listeners = new Map<string, Set<Listener>>()

    constructor(url: string) {
      this.url = url
      setTimeout(() => {
        if (this.readyState !== 0) return
        const cid = host._open({
          deliver: (text) => {
            if (this.readyState === 1) this.#emit('message', { type: 'message', data: text })
          },
          ended: (code, reason, wasClean) => this.#ended(code, reason, wasClean),
        })
        if (cid === null) {
          this.#ended(host.deadCode, host.deadReason ?? 'the web executor is dead', false)
          return
        }
        this.#cid = cid
        this.readyState = 1
        this.#emit('open', { type: 'open' })
      }, 0)
    }

    send(text: string): void {
      if (this.readyState === 0) throw new Error("InvalidStateError: WorkerSocket is still CONNECTING")
      if (this.readyState !== 1) return // as WebSocket: data sent after close is dropped
      host._send(this.#cid!, String(text))
    }

    close(code = 1000, reason = ''): void {
      if (this.readyState >= 2) return
      this.readyState = 2
      if (this.#cid !== null) host._close(this.#cid, true)
      setTimeout(() => this.#ended(code, reason, true), 0)
    }

    addEventListener(type: string, listener: Listener): void {
      let set = this.#listeners.get(type)
      if (!set) this.#listeners.set(type, set = new Set())
      set.add(listener)
    }

    removeEventListener(type: string, listener: Listener): void {
      this.#listeners.get(type)?.delete(listener)
    }

    dispatchEvent(event: { type: string }): boolean {
      this.#emit(event.type, event)
      return true
    }

    #ended(code: number, reason: string, wasClean: boolean): void {
      if (this.readyState === 3) return
      this.readyState = 3
      if (this.#cid !== null) host._close(this.#cid, false)
      if (!wasClean) this.#emit('error', { type: 'error', message: reason })
      this.#emit('close', { type: 'close', code, reason, wasClean })
    }

    // As in a real socket, a listener that throws stops neither the other listeners nor the
    // caller (the host closing every socket at a death): its error is reported on its own.
    #emit(type: string, event: object): void {
      const handler = (this as any)['on' + type]
      if (typeof handler === 'function') callListener(handler, this, event)
      for (const listener of [...this.#listeners.get(type) ?? []]) callListener(listener, this, event)
    }
  } as unknown as new (url: string, protocols?: string | string[]) => WebSocket
}
