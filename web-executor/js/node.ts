// The web executor in a Node `worker_threads` Worker, for Node hosts and tests:
//
//   const host = await startWebExecutor()
//   const ad4m = new Ad4mClient('http://web-executor', '', { webSocketImpl: host.WorkerSocket })
//
// Each WorkerSocket is one connection in the core, for the token in its URL (`?token=`); an
// empty token is the operator.

import { Worker } from 'node:worker_threads'

// This entry (and the Worker) are TypeScript that Node runs by default type stripping, from 22.18.
{
  const [major, minor] = process.versions.node.split('.').map(Number)
  if (major < 22 || (major === 22 && minor < 18)) {
    throw new Error(`the web executor on Node needs Node 22.18 or later (type stripping); this is ${process.versions.node}`)
  }
}
import { WorkerHost } from './WorkerSocket.ts'
import type { BootProgress } from './protocol.ts'
import { plannedStop } from './stop.ts'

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
  /** Every boot-progress update the Worker posts (`WorkerHost.progress` keeps the last). */
  onProgress?: (progress: BootProgress) => void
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
  host.onProgress = options.onProgress ?? null
  worker.on('message', (message) => host.receive(message))
  worker.on('error', (error) => host.died(`web executor Worker failed: ${error.message}`))
  worker.on('exit', (code) => host.died(`web executor Worker exited with code ${code}`))
  try {
    host.boot(options.config ?? {}, options.logLevel, options.testFixture)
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
    // A planned stop keeps what was written (stop.ts).
    terminate: () => plannedStop(host, () => worker.terminate()),
    worker,
  }
}
