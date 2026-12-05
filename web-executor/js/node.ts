// The web executor in a Node `worker_threads` Worker, for Node hosts and tests:
//
//   const host = await startWebExecutor()
//   const ad4m = new Ad4mClient('http://web-executor', '', { webSocketImpl: host.WorkerSocket })
//
// Every WorkerSocket is one operator connection in the core (no token, decision 6).

import { Worker } from 'node:worker_threads'
import { WorkerHost } from './WorkerSocket.ts'

export interface WebExecutorOptions {
  /** The core's boot config: `{}` or `{ languageLanguageOnly }`. */
  config?: object
  /** How much of the core's log reaches the console: error, warn (default), info, debug, trace, off. */
  logLevel?: string
  /** The wasm-bindgen Node glue (default web-executor/pkg/node/web_executor.js). */
  glue?: string
  /** Drop the core's console output (its panic message included). */
  quiet?: boolean
  /**
   * A directory the core's files (agent file, profiles) are restored from at boot and written
   * through to (phase A1). Omitted: in memory only.
   */
  files?: string
  /** Register the fixture language at boot (tests only; the browser entry never sets it). */
  testFixture?: boolean
}

export interface WebExecutor {
  WorkerSocket: WorkerHost['WorkerSocket']
  /** Resolves with the reason once the Worker is dead. */
  dead: Promise<string>
  /**
   * A worker op outside the socket protocol: `localLanguage.load`,
   * `localLanguage.unload`, `linkLanguage.attach`, `linkLanguage.detach`.
   */
  call(name: string, args?: unknown): Promise<unknown>
  /** Panics in the core (worker-death test only). */
  panicForTest(message: string): void
  /**
   * Waits for the core's file writes to reach the store, then stops the Worker. Rejects, after
   * stopping it, when a write failed: that file is lost. A dead Worker has nothing to flush.
   */
  terminate(): Promise<void>
  worker: Worker
  /** The Worker's host: the backend a multi-tab leader serves followers from (`multitab.ts`). */
  host: WorkerHost
}

/** Starts a Worker, boots the core in it, and resolves once it answers. */
export async function startWebExecutor(options: WebExecutorOptions = {}): Promise<WebExecutor> {
  const worker = new Worker(new URL('./node-worker.ts', import.meta.url), {
    workerData: { glue: options.glue, quiet: options.quiet, files: options.files },
  })
  const host = new WorkerHost((message) => worker.postMessage(message))
  worker.on('message', (message) => host.receive(message))
  worker.on('error', (error) => host.died(`web executor Worker failed: ${error.message}`))
  worker.on('exit', (code) => host.died(`web executor Worker exited with code ${code}`))
  host.boot(options.config ?? {}, options.logLevel, options.testFixture)
  try {
    await host.ready
  } catch (error) {
    // The caller gets no handle to a Worker that did not boot: stop it here.
    await worker.terminate()
    throw error
  }
  return {
    WorkerSocket: host.WorkerSocket,
    host,
    dead: host.dead,
    call: (name, args) => host.call(name, args),
    panicForTest: (message) => host._post({ op: 'panic-for-test', message }),
    terminate: async () => {
      // A planned stop keeps what was written. The Worker stops either way; a failed write
      // is reported. A dead Worker (the call rejects with its death reason) has nothing to flush.
      let flushError: unknown = null
      await host.call('files.flush').catch((error) => { flushError = error })
      const dead = host.deadReason !== null
      host.shutDown()
      await worker.terminate()
      if (flushError !== null && !dead) throw flushError
    },
    worker,
  }
}
