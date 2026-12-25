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
}

/**
 * `files` opens the store the core's files are restored from and written through to (phase
 * A1), before the core boots; `null` (or no `files`) keeps them in memory only. A store that
 * fails to open or load ends the boot: a page that asked for persistence must not run on an
 * empty agent it would then write over its stored one.
 */
export function serveCore(
  core: WebExecutorCore,
  port: Port,
  files?: () => Promise<FileStore | null>,
  /** Runs after the `worker.close` ack was posted: the browser entry closes its Worker. */
  closed?: () => void,
  /** How long `worker.close` waits for the calls already running. */
  drainMs = 5_000,
): ServedCore {
  const connections = new Map<number, { connection: CoreConnection; end: () => void; ended: Promise<void> }>()
  const pendingCalls = new Set<Promise<unknown>>()
  let calls: Record<string, (args: never) => Promise<unknown>> | null = null
  let booted = false
  let booting = false
  let deadReason: string | null = null
  let closing = false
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
            (text) => port.post({ op: 'frame', cid, text }),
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
      case 'send': guarded(() => { connections.get(message.cid)?.connection.send(message.text) }); break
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
        const { id, call, args } = message
        // Once the stop started, no new work: a call that writes could finish
        // after `worker.close` flushed and its write would be lost. The close
        // op itself still runs (a second close is idempotent).
        if (closing && call !== 'worker.close') {
          port.post({ op: 'reply', id, ok: false, error: 'the web executor is stopping' })
          break
        }
        const op = calls?.[call]
        if (!op) {
          port.post({ op: 'reply', id, ok: false, error: `unknown call op: ${call}` })
          break
        }
        const pending = op(args as never).then(
          (result) => port.post({ op: 'reply', id, ok: true, result }),
          (error) => {
            const text = String((error as Error)?.message ?? error)
            if (!fatal(error)) port.post({ op: 'reply', id, ok: false, error: text })
          },
        )
        // `worker.close` waits for what is already running before it flushes.
        // The close op itself is not tracked: its own promise is in the set only
        // after its body is already awaiting the set — it would wait on itself.
        if (call !== 'worker.close') {
          pendingCalls.add(pending)
          void pending.finally(() => pendingCalls.delete(pending))
        }
        break
      }
    }
  }

  // Declared before port.listen: the browser entry's listen replays the queued
  // 'boot' message synchronously, so bootWith can run inside the listen call.
  const progress = (update: BootProgress) => port.post({ op: 'progress', progress: update })

  port.listen((message) => {
    if (message.op === 'boot') {
      if (booted || booting) return
      booting = true
      void bootWith(message)
      return
    }
    if (!booted) waiting.push(message)
    else handle(message)
  })

  async function bootWith(message: Extract<ToWorker, { op: 'boot' }>) {
    try {
      progress({ phase: 'files' })
      const store = files ? await files() : null
      if (store) await core.restore_files(store)
      // Phase A2: where the database lives (OPFS, IndexedDB, a snapshot in the file store,
      // else memory), chosen after the files are back (the snapshot is one) and before boot.
      // No file store means the page asked for memory: the database stays there too (the
      // core's default, so the boot stays synchronous).
      progress({ phase: 'storage' })
      if (store) await core.open_storage(true)
    } catch (error) {
      die(`web executor files did not load: ${String((error as Error)?.message ?? error)}`)
      return
    }
    try {
      progress({ phase: 'boot' })
      core.boot(message.config, message.logLevel)
      // The language host channel: typed language/export/args calls served
      // one at a time. The fixture language exists only when the boot asks
      // for it (`testFixture`, the Node entry's test option): a production
      // boot never registers it.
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
        // A planned stop (stop.ts): take no new work, end every connection and
        // every call already running, THEN flush, then ack; the entry's `closed`
        // then ends the Worker (its OPFS handles with it). Flushing first would
        // lose the writes the calls still running commit before the ack.
        'worker.close': async () => {
          closing = true
          // `close()` ends the socket's input; the core lets each call it already
          // took finish and its reply leave before the session ends (session.rs).
          // A connection's `ended` is that end; a call op's promise is its settle.
          for (const entry of connections.values()) entry.connection.close()
          // Bounded: one call that never settles (a stuck language or AI request) must not
          // keep the Worker, and with it the lead lock every other tab waits for.
          let timer: ReturnType<typeof setTimeout> | undefined
          const drained = await Promise.race([
            Promise.all([...connections.values()].map((entry) => entry.ended))
              .then(() => Promise.allSettled([...pendingCalls]))
              .then(() => true),
            new Promise<boolean>((resolve) => { timer = setTimeout(() => resolve(false), drainMs) }),
          ])
          clearTimeout(timer)
          if (!drained) console.warn(`web executor: stopped with calls still running after ${drainMs} ms`)
          await core.flush_database()
          if (closed) setTimeout(closed, 0)
          return { closed: true }
        },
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

  return { fatal }
}
