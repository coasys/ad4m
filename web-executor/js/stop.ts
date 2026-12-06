// A planned stop of the web executor's Worker, for either entry (browser.ts, node.ts).
//
// 1. `files.flush`: the database's pending changes (the file-store snapshot) and every file
//    write reach their store (`flush_database` = `db::flush` + `fs::flush`).
// 2. `worker.close`: the Worker stops taking connections and answers once it is closing (the
//    "closed" ack); the browser Worker then closes itself, which lets go of its OPFS handles
//    and of its storage lock (browser-worker.ts).
// 3. The host is shut down and the Worker terminated.
//
// The Worker stops either way. A failed flush rejects after the stop (that write is lost); a
// dead Worker has nothing to flush, so its errors are not reported.

import type { WorkerHost } from './WorkerSocket.ts'

export async function plannedStop(
  host: WorkerHost,
  terminate: () => void | Promise<unknown>,
): Promise<void> {
  let flushError: unknown = null
  await host.call('files.flush').catch((error) => { flushError = error })
  await host.call('worker.close').catch((error) => { flushError ??= error })
  const dead = host.deadReason !== null
  host.shutDown()
  await terminate()
  if (flushError !== null && !dead) throw flushError
}
