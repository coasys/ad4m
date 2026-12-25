// The messages between the page (or Node host) and the Worker that runs the web executor.
// Each `cid` is one WorkerSocket, so one RPC connection in the core.
//
// host -> Worker:
//   {op: 'boot', config, logLevel}   first message: start the core; `testFixture` (only the
//                                    Node entry's test option sends it) also registers the
//                                    fixture language of language-host.ts
//   {op: 'connect', cid, token}     open connection `cid` for `token` (the socket URL's
//                                    `?token=`; empty for the operator)
//   {op: 'send', cid, text}          one client frame on it
//   {op: 'close', cid}               the socket closed: end the connection
//   {op: 'panic-for-test', message}  test builds only (feature test-hooks, pkg/node-test):
//                                    a release core has no panic_for_test and ignores it
//   {op: 'call', id, call, args}     a worker op the Worker's local-language surface answers
//                                    (`localLanguage.load`, `linkLanguage.attach`,
//                                    `files.flush`, `files.status`, `worker.close`
//                                    (the planned stop's closed ack), ...);
//                                    `id` matches its `reply`
// Worker -> host:
//   {op: 'ready'}                    the core booted
//   {op: 'progress', progress}       where boot stands (BootProgress); the core's
//                                    `boot-progress` RPC event carries the same payload
//   {op: 'frame', cid, text}         one frame the core sent on `cid` (reply, pong, event)
//   {op: 'closed', cid, code, reason} the core ended `cid`
//   {op: 'dead', reason}             the core cannot go on (a panic, a failed boot): every
//                                    socket is closed, and none opens any more
//   {op: 'reply', id, ok, result|error} the answer of a `call` op

/**
 * Where boot stands: `phase` walks wasm -> files -> storage -> boot -> ready, then
 * `perspective <name>` — one update per stored perspective while its links restore —
 * then `languages` — one update per language install — until `done`. A neighbourhood's
 * link language also posts `sync <name>` when the first sync starts and `status`
 * 'synced' when it lands.
 *
 * `index`/`total` carry a step's count ("n of m"): a language's place in the seed's
 * plan, the perspective's place in the boot's (`status` unset), and, while one
 * perspective's links restore, the rows written (`status` 'restoring') and the proofs
 * the rebuild verified (`status` 'verifying'). `pending` lists the addresses still
 * installing; `error` carries a failed step's reason; `detail` a free-form line the
 * worker logs (`[ad4m boot] …`) — the split a restore measured. The same payload is the
 * `boot-progress` RPC event (core's generated `BootProgressEvent`).
 */
export interface BootProgress {
  phase:
    | 'wasm'
    | 'files'
    | 'storage'
    | 'boot'
    | 'ready'
    | 'languages'
    | 'done'
    | `perspective ${string}`
    | `sync ${string}`
  language?: string
  status?: 'installing' | 'loaded' | 'failed' | 'restoring' | 'verifying' | 'synced'
  index?: number
  total?: number
  pending?: string[]
  error?: string
  detail?: string
}

export type ToWorker =
  | { op: 'boot'; config: string; logLevel?: string; testFixture?: boolean }
  | { op: 'connect'; cid: number; token: string }
  | { op: 'send'; cid: number; text: string }
  | { op: 'close'; cid: number }
  | { op: 'panic-for-test'; message: string }
  | { op: 'call'; id: number; call: string; args: unknown }

export type FromWorker =
  | { op: 'ready' }
  | { op: 'progress'; progress: BootProgress }
  | { op: 'frame'; cid: number; text: string }
  | { op: 'closed'; cid: number; code: number; reason: string }
  | { op: 'dead'; reason: string }
  | { op: 'reply'; id: number; ok: boolean; result?: unknown; error?: string }

/** The close code of every socket of a dead Worker (RFC 6455 "internal error"). */
export const CLOSE_DEAD = 1011

/** `reason` cut to the 123 bytes of a WebSocket close reason, on a character boundary. */
/** Close code and reason of a session whose token expired or was revoked (native `token_ended_frame`). */
export const CLOSE_TOKEN_ENDED = 1008
export const TOKEN_ENDED_REASON = 'Unauthorized access: the token expired or was revoked'

export function closeReason(reason: string): string {
  const bytes = new TextEncoder().encode(reason)
  if (bytes.length <= 123) return reason
  let end = 123
  while (end > 0 && (bytes[end] & 0xc0) === 0x80) end--
  return new TextDecoder().decode(bytes.slice(0, end))
}
