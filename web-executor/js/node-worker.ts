// The web executor's Worker on Node `worker_threads` (started by node.ts). `workerData.glue` is
// the wasm-bindgen Node glue (default: web-executor/pkg/node, from
// `bash scripts/web-executor/build.sh`). `workerData.quiet` drops the core's console output.
// `workerData.files` is a directory the core's files persist in (node-file-store.ts).

import { createRequire } from 'node:module'
import { fileURLToPath } from 'node:url'
import { parentPort, workerData } from 'node:worker_threads'
import { serveCore, type WebExecutorCore } from './worker.ts'
import { directoryFileStore } from './node-file-store.ts'

const options = (workerData ?? {}) as { glue?: string; quiet?: boolean; files?: string }
if (options.quiet) {
  // The core's records go to console.error/warn/log/info/debug/trace by level: drop them all.
  for (const level of ['error', 'warn', 'log', 'info', 'debug', 'trace'] as const) console[level] = () => {}
}
const glue = options.glue ?? fileURLToPath(new URL('../pkg/node/web_executor.js', import.meta.url))
const core = createRequire(import.meta.url)(glue) as WebExecutorCore
const port = parentPort!
const served = serveCore(core, {
  post: (message) => port.postMessage(message),
  listen: (handler) => port.on('message', handler),
}, async () => (options.files ? directoryFileStore(options.files) : null))

// A trap in a task of the core surfaces here, not at a call: hand it over, and keep the
// Worker alive (dead, answering every socket with the reason) when it was the core's.
process.on('uncaughtException', (error) => {
  if (!served.fatal(error)) throw error
})
process.on('unhandledRejection', (error) => {
  if (!served.fatal(error)) throw error
})
