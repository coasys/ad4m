// The Worker's side, for either entry (node-worker.ts on worker_threads, browser-worker.ts in a
// dedicated Worker): boot the core on the first message, open one core connection per
// `connect`, and pass frames both ways (protocol.ts).
//
// A panic in the core aborts the Wasm module: the JS that called in (often a task on the
// microtask queue) gets a `RuntimeError: unreachable`, and the instance cannot run again.
// The entry hands every uncaught error to `fatal`; once the core panicked (or a call into it
// trapped), the Worker posts `dead` with the panic's message, so the host closes every socket
// with that reason, and it answers any later `connect` the same way.

import { closeReason, CLOSE_DEAD, CLOSE_TOKEN_ENDED, TOKEN_ENDED_REASON, type BootProgress, type FromWorker, type ToWorker } from './protocol.ts'
import { createLanguageHost, testLanguageFixture, TEST_FIXTURE_LANGUAGE } from './language-host.ts'
import { localLanguageCalls, loadFetchedLanguage } from './local-language.ts'
import type { FileStore } from './file-store.ts'

/** The wasm-bindgen exports of the `web-executor` crate this file uses. */
export interface WebExecutorCore {
  boot(config: string, logLevel?: string): void
  restore_files(store: FileStore): Promise<number>
  flush_files(): Promise<void>
  files_persistent(): boolean
  open_storage(persist: boolean): Promise<string>
  storage_status(): string
  agent_peek(): string
  executor_status(): string
  flush_database(): Promise<void>
  connect(token: string, onFrame: (text: string) => void, onClosed: (sessionEnded: boolean) => void): CoreConnection
  on_panic(callback: (message: string) => void): void
  /** Only in a `test-hooks` build (`build.sh node test`); a release core has no such export. */
  panic_for_test?(message: string): void
  register_language_host(
    call: (language: string, exportName: string, argsJson: string) => Promise<string>,
  ): void
  register_language_loader(
    call: (address: string, source: string, settingsJson: string) => Promise<unknown>,
  ): void
  register_boot_progress(call: (progressJson: string) => void): void
  registerLanguage(address: string, exports: string[], name?: string): void
  isLanguageRegistered(address: string): boolean
  unregisterLanguage(address: string): void
  host_agent_did(): string
  host_agent_signing_key_id(): string
  host_agent_sign_string_hex(payload: string): string
  host_agent_sign(payload: Uint8Array): Uint8Array
  host_agent_create_signed_expression(dataJson: string): string
  host_agent_open_sealed(sealedJson: string): string
  host_hash(data: string): string
  language_emit_perspective_diff(language: string, diffJson: string): void
  language_emit_sync_state(language: string, state: string): void
  language_emit_telepresence_signal(
    language: string,
    payloadJson: string,
    recipientDid: string | null,
  ): void
  attach_link_language(uuid: string, linkLanguage: string, creator: boolean): Promise<void>
  detach_link_language(uuid: string): Promise<void>
  transcription_feed(streamIdsJson: string, body: Uint8Array): Promise<string>
}

export interface CoreConnection {
  send(frame: string): boolean
  close(): void
  free?(): void
}

export interface Port {
  post(message: FromWorker): void
  listen(handler: (message: ToWorker) => void): void
}

export interface ServedCore {
  /** An uncaught error in the Worker: ends it when the core trapped. Returns whether it did. */
  fatal(error: unknown): boolean
  /**
   * The Worker's own stop for a leader takeover (multitab.ts): the page may be frozen and
   * unable to stop it, so the Worker flushes, ends every connection and says `dead` — the
   * page ends its sockets whenever it reads it — then `closed` (the entry ends the Worker,
   * letting go of the storage lock and the OPFS handles so the usurper's Worker can open the
   * store).
   */
  stop(reason: string): Promise<void>
}

/**
 * Wrap every `console` level so each line the Worker writes lands in the returned array
 * (bounded), for `log.tail` — what Connect's "Copy diagnostics" attaches. Install before
 * anything logs.
 */
export function consoleTail(max = 300, maxLine = TAIL_LINE_CHARS): string[] {
  const lines: string[] = []
  for (const level of ['debug', 'log', 'info', 'warn', 'error'] as const) {
    const original = console[level].bind(console)
    console[level] = (...args: unknown[]) => {
      lines.push(capLine(`[${level}] ${args.map((arg) => typeof arg === 'string' ? arg : tailArg(arg)).join(' ')}`, maxLine))
      if (lines.length > max) lines.shift()
      original(...args)
    }
  }
  return lines
}
/** One tail line's cap, so 300 lines stay a bounded reply (300 × 2 KiB at most). */
export const TAIL_LINE_CHARS = 2048
/** How long a stop waits for in-flight calls before it fences them and flushes. */
export const QUIESCE_MS = 5000
function capLine(line: string, max: number): string {
  return line.length > max ? `${line.slice(0, max)}… [${line.length - max} more chars]` : line
}
function tailArg(arg: unknown): string {
  try { return JSON.stringify(arg) } catch { return String(arg) }
}

/**
 * `files` opens the store the core's files are restored from and written through to (phase
 * A1), before the core boots; `null` (or no `files`) keeps them in memory only. A store that
 * fails to open or load ends the boot: a page that asked for persistence must not run on an
 * empty agent it would then write over its stored one.
 *
 * `early` holds worker ops answered at any time, booted or not (`agent.peek`,
 * `executor.status`, `log.tail` — what Connect's status panel and its unlock prompt ask while
 * the storage wait still queues every RPC frame). An early op shadows a booted `calls` op of
 * the same name.
 */
export function serveCore(
  core: WebExecutorCore,
  port: Port,
  files?: () => Promise<FileStore | null>,
  /** Runs after the `worker.close` ack was posted: the browser entry closes its Worker. */
  closed?: () => void,
  early?: Record<string, (args: never) => unknown>,
  /** How long the stop's quiesce waits for the calls already running. */
  drainMs = QUIESCE_MS,
): ServedCore {
  const connections = new Map<number, { connection: CoreConnection; end: () => void; ended: Promise<void> }>()
  /** Worker ops (non-early `calls`) still running: a quiesce waits them out. */
  const inFlight = new Set<Promise<unknown>>()
  let calls: Record<string, (args: never) => Promise<unknown>> | null = null
  let booted = false
  let booting = false
  let deadReason: string | null = null
  let closing = false
  /**
   * Set when a quiesce timed out: a writer still running may commit after the final flush,
   * so its result is never reported as a success (its op replies an error, its connection's
   * frames are dropped and the connection closed).
   */
  let fenced = false
  /** The one stop (quiesce, then the final flush): every stop path awaits this promise. */
  let shutdown: Promise<void> | null = null
  let panicMessage: string | null = null
  const waiting: ToWorker[] = []

  core.on_panic((message) => { panicMessage = message })

  const die = (reason: string) => {
    if (deadReason !== null) return
    deadReason = closeReason(reason)
    connections.clear()
    port.post({ op: 'dead', reason: deadReason })
  }

  const fatal = (error: unknown): boolean => {
    const trapped = panicMessage !== null
      || (typeof WebAssembly !== 'undefined' && error instanceof WebAssembly.RuntimeError)
    if (!trapped) return false
    die(`web executor panicked: ${panicMessage ?? String((error as Error)?.message ?? error)}`)
    return true
  }

  /**
   * Stops every writer before a final flush: no new connection, frame or worker op is taken
   * (`closing`), every connection is closed, and the core's `on_closed` for each — which runs
   * once its in-flight calls answered — and every running worker op are waited out. Past
   * `QUIESCE_MS` the ones still running are fenced: none of them reports success (it may
   * commit after the snapshot, which would then not hold it), and the flush goes ahead with
   * what committed. Writers outside any call (a link language's sync) are not tracked: what
   * they commit after the final flush is lost here and comes back from the network.
   */
  const quiesce = async (): Promise<void> => {
    closing = true
    const ended = [...connections.values()].map((entry) => entry.ended)
    // Each close posts `closed` through the core's onClosed: the page's sockets end and redial.
    for (const entry of [...connections.values()]) entry.connection.close()
    const drained = Promise.all([...ended, ...[...inFlight].map((p) => p.catch(() => {}))])
    let timer: ReturnType<typeof setTimeout> | undefined
    const late = await Promise.race([
      drained.then(() => false),
      new Promise<boolean>((resolve) => { timer = setTimeout(() => resolve(true), drainMs) }),
    ])
    clearTimeout(timer)
    if (late) {
      fenced = true
      console.warn(`[ad4m] stop: writers still running after ${drainMs} ms; they report failure, the flush keeps what committed`)
      for (const cid of [...connections.keys()]) {
        connections.delete(cid)
        port.post({ op: 'closed', cid, code: 1001, reason: 'the web executor is stopping' })
      }
    }
  }

  /**
   * The shared stop: the Worker's own (`stop`, a takeover's stepdown) and the page's planned
   * stop (`files.flush`, then `worker.close`) join one quiesce and one final flush, so neither
   * path ends the Worker while the other still drains or writes.
   */
  const shutDown = (): Promise<void> => shutdown ??= (async () => {
    await quiesce()
    await core.flush_database()
  })()

  const stop = async (reason: string): Promise<void> => {
    if (deadReason !== null) return
    try { await shutDown() } catch {}
    die(reason)
    if (closed) setTimeout(closed, 0)
  }

  /** `worker.close`: the shared stop, then the ack; the entry's `closed` ends the Worker. */
  const close = async () => {
    await shutDown()
    if (closed) setTimeout(closed, 0)
    return { closed: true }
  }
  /** While stopping, `files.flush` and `worker.close` join the stop instead of failing. */
  const joinsStop: Record<string, () => Promise<unknown>> = {
    'files.flush': () => shutDown(),
    'worker.close': close,
  }

  /** Calls into the core; a trap there ends the Worker. */
  const guarded = (call: () => void) => {
    try {
      call()
    } catch (error) {
      if (!fatal(error)) throw error
    }
  }

  const handle = (message: ToWorker) => {
    if (deadReason !== null) {
      if (message.op === 'connect') {
        port.post({ op: 'closed', cid: message.cid, code: CLOSE_DEAD, reason: deadReason })
      }
      return
    }
    switch (message.op) {
      case 'connect': guarded(() => {
        const cid = message.cid
        if (closing) {
          port.post({ op: 'closed', cid, code: 1001, reason: 'the web executor is stopping' })
          return
        }
        let connection: CoreConnection
        try {
          let end!: () => void
          const ended = new Promise<void>((resolve) => { end = resolve })
          connection = core.connect(
            message.token ?? '',
            (text) => { if (!fenced) port.post({ op: 'frame', cid, text }) },
            (sessionEnded) => {
              const entry = connections.get(cid)
              end()
              if (entry !== undefined && connections.delete(cid)) {
                // The socket already ended on the core's side; free() only drops the
                // wasm-bindgen object. The map entry is the one owner, so no path frees twice.
                entry.connection.free?.()
                // A token that expired or was revoked closes 1008, as native does; any other end 1000.
                port.post(sessionEnded
                  ? { op: 'closed', cid, code: CLOSE_TOKEN_ENDED, reason: TOKEN_ENDED_REASON }
                  : { op: 'closed', cid, code: 1000, reason: 'the core ended the connection' })
              }
            },
          )
          connections.set(cid, { connection, end, ended })
        } catch (error) {
          // A refused token (or a connect before boot): the core throws `{code, reason}`, the
          // close native sends a refused socket. Anything else is a trap for `guarded`.
          const refused = error as { code?: unknown; reason?: unknown }
          if (typeof refused?.code !== 'number') throw error
          port.post({ op: 'closed', cid, code: refused.code, reason: closeReason(String(refused.reason ?? '')) })
          return
        }
      }); break
      case 'send': guarded(() => { if (!closing) connections.get(message.cid)?.connection.send(message.text) }); break
      case 'close': guarded(() => {
        const entry = connections.get(message.cid)
        connections.delete(message.cid)
        // The worker no longer waits on this one; the core's own end, when it
        // comes, finds no entry and frees nothing twice.
        entry?.end()
        entry?.connection.close()
        entry?.connection.free?.()
      }); break
      // Answered only by a test build of the core; a release core ignores it.
      case 'panic-for-test': {
        const panic = core.panic_for_test
        if (typeof panic === 'function') guarded(() => panic.call(core, message.message))
        break
      }
      case 'call': {
        // A worker op (localLanguage.load, linkLanguage.attach, ...): the reply
        // goes back once it resolves; a missing op or a throw answers the error.
        const op = early?.[message.call] ?? calls?.[message.call]
        if (closing && !early?.[message.call] && joinsStop[message.call]) {
          runCall(message, joinsStop[message.call])
          break
        }
        if (closing && !early?.[message.call]) {
          port.post({ op: 'reply', id: message.id, ok: false, error: 'the web executor is stopping' })
          break
        }
        if (!op) {
          port.post({ op: 'reply', id: message.id, ok: false, error: `unknown call op: ${message.call}` })
          break
        }
        // The stop starts at the op's receipt, not when its body runs a microtask later:
        // calls delivered right behind it in the same batch refuse instead of slipping in.
        if (message.call === 'worker.close') closing = true
        runCall(message, op)
        break
      }
    }
  }

  /** Runs one `call` op and posts its `reply`; a trap in the core ends the Worker. */
  const runCall = (message: Extract<ToWorker, { op: 'call' }>, op: (args: never) => unknown) => {
    const { id, args } = message
    const running = Promise.resolve().then(() => op(args as never))
    // The close op's own promise would wait on itself: it alone is never tracked. A call
    // started before the stop (a files.flush still running) is drained like any writer.
    const writer = !early?.[message.call] && message.call !== 'worker.close' && !closing
    if (writer) {
      inFlight.add(running)
      void running.catch(() => {}).finally(() => inFlight.delete(running))
    }
    void running.then(
      (result) => {
        if (writer && fenced) {
          port.post({ op: 'reply', id, ok: false, error: 'the web executor stopped before this op finished; it may not be saved' })
        } else port.post({ op: 'reply', id, ok: true, result })
      },
      (error) => {
        const text = String((error as Error)?.message ?? error)
        if (!fatal(error)) port.post({ op: 'reply', id, ok: false, error: text })
      },
    )
  }

  // Declared before port.listen: the browser entry's listen replays the queued
  // 'boot' message synchronously, so bootWith can run inside the listen call.
  //
  // Every phase change also logs how long the phase that just ended took
  // (`[ad4m boot] phase X took N ms`): the console is the diagnostics the
  // "ADAM status" panel copies, and a boot that stalls says where it stopped.
  // The 'wasm' phase's own timing is logged by the entry (it loads the glue).
  let phaseStartedAt: { phase: string; at: number } | null = null
  const progress = (update: BootProgress) => {
    const now = performance.now()
    if (update.phase !== phaseStartedAt?.phase) {
      if (phaseStartedAt !== null) {
        console.log(`[ad4m boot] phase ${phaseStartedAt.phase} took ${Math.round(now - phaseStartedAt.at)} ms`)
      }
      phaseStartedAt = { phase: update.phase, at: now }
    }
    // A phase's own free-form line (a restore's split: rows, rebuild, the proofs it
    // verified) — logged as sent, since `phase` repeats across updates.
    if (update.detail) console.log(`[ad4m boot] ${update.detail}`)
    port.post({ op: 'progress', progress: update })
  }

  port.listen((message) => {
    if (message.op === 'boot') {
      if (booted || booting) return
      booting = true
      void bootWith(message)
      return
    }
    if (!booted) {
      // An early op answers while RPC frames and other calls still wait for the boot.
      const op = message.op === 'call' ? early?.[message.call] : undefined
      if (op) runCall(message, op)
      else waiting.push(message)
      return
    }
    handle(message)
  })

  async function bootWith(message: Extract<ToWorker, { op: 'boot' }>) {
    let store: FileStore | null = null
    try {
      progress({ phase: 'files' })
      store = files ? await files() : null
      if (store) await core.restore_files(store)
      // Phase A2: where the database lives (OPFS, IndexedDB, a snapshot in the file store,
      // else memory), chosen after the files are back (the snapshot is one) and before boot.
      // No file store means the page asked for memory: the database stays there too (the
      // core's default, so the boot stays synchronous).
      progress({ phase: 'storage' })
    } catch (error) {
      die(`web executor files did not load: ${String((error as Error)?.message ?? error)}`)
      return
    }
    try {
      // Rejects when the OPFS database stays held by another Worker: the boot ends with that
      // reason rather than serving an empty in-memory database beside the real one.
      if (store) await core.open_storage(true)
    } catch (error) {
      die(`web executor storage did not open: ${String((error as Error)?.message ?? error)}`)
      return
    }
    try {
      progress({ phase: 'boot' })
      core.boot(message.config, message.logLevel)
      // The language host channel: typed language/export/args calls, ordered
      // ones served one at a time and concurrent ones beside them. The
      // fixture language exists only when the boot asks for it
      // (`testFixture`, the Node entry's test option): a production boot
      // never registers it.
      const languageHost = createLanguageHost(core)
      core.register_language_host((language, exportName, argsJson) =>
        languageHost.call(language, exportName, argsJson),
      )
      // The install loader: the core calls it for a bundle that already
      // verified (hash, and for a user-named address the meta's proof and
      // author). local-language.ts imports it beside the host.
      core.register_language_loader((address, source, settingsJson) =>
        loadFetchedLanguage(core, languageHost, address, source, settingsJson),
      )
      // The install path's progress updates, relayed as {op:'progress'} — the
      // same payload the `boot-progress` RPC event carries.
      core.register_boot_progress((progressJson) =>
        progress(JSON.parse(progressJson) as BootProgress),
      )
      // The worker ops the page calls (`localLanguage.load`, `linkLanguage.attach`):
      // local-language.ts answers them through the language host and the core.
      calls = {
        ...localLanguageCalls(core, languageHost),
        // Phase A1: wait for the file writes to reach the store (before a planned stop), and
        // whether there is one.
        // `files.flush` also writes the database's pending snapshot (phase A2).
        'files.flush': () => core.flush_database(),
        'files.status': async () => ({ persistent: core.files_persistent() }),
        // Phase A2: the database's backend, `{ backend, persistent, skipped }`.
        'storage.status': async () => JSON.parse(core.storage_status()),
        // The binary transcription feed — on the native executor
        // `POST /api/v1/ai/transcription/feed`, which a WS frame cannot carry.
        // The page's `fetchImpl` routes that URL here (`AIClient.feedTranscriptionStream`).
        'ai.transcriptionFeed': async (args: { streamIds: string[]; audio: Uint8Array }) =>
          core.transcription_feed(JSON.stringify(args.streamIds), args.audio),
        // A planned stop (stop.ts): flush once more, end every connection, take no new one,
        // and ack; the entry's `closed` then ends the Worker (its OPFS handles with it).
        // Writers stop first (quiesce), then the flush: nothing commits after it.
        'worker.close': close,
      }
      if (message.testFixture) {
        languageHost.register(TEST_FIXTURE_LANGUAGE, testLanguageFixture(core))
      }
    } catch (error) {
      if (!fatal(error)) die(`web executor did not boot: ${String((error as Error)?.message ?? error)}`)
      return
    }
    booted = true
    port.post({ op: 'ready' })
    progress({ phase: 'ready' })
    for (const queued of waiting.splice(0)) handle(queued)
  }

  return { fatal, stop }
}
