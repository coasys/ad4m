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
//   {op: 'frame', cid, text}         one frame the core sent on `cid` (reply, pong, event)
//   {op: 'closed', cid, code, reason} the core ended `cid`
//   {op: 'dead', reason}             the core cannot go on (a panic, a failed boot): every
//                                    socket is closed, and none opens any more
//   {op: 'reply', id, ok, result|error} the answer of a `call` op

export type ToWorker =
  | { op: 'boot'; config: string; logLevel?: string; testFixture?: boolean }
  | { op: 'connect'; cid: number; token: string }
  | { op: 'send'; cid: number; text: string }
  | { op: 'close'; cid: number }
  | { op: 'panic-for-test'; message: string }
  | { op: 'call'; id: number; call: string; args: unknown }

export type FromWorker =
  | { op: 'ready' }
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
