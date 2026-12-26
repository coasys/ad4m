// The messages between the page (or Node host) and the Worker that runs the web executor.
// Each `cid` is one WorkerSocket, so one RPC connection in the core.
//
// host -> Worker:
//   {op: 'boot', config, logLevel}   first message: start the core
//   {op: 'connect', cid, token}      open connection `cid` for `token` (the socket URL's
//                                    `?token=`; empty for the operator)
//   {op: 'send', cid, text}          one client frame on it
//   {op: 'close', cid}               the socket closed: end the connection
//   {op: 'panic-for-test', message}  test builds only (feature test-hooks, pkg/node-test):
//                                    a release core has no panic_for_test and ignores it
// Worker -> host:
//   {op: 'ready'}                    the core booted
//   {op: 'frame', cid, text}         one frame the core sent on `cid` (reply, pong, event)
//   {op: 'closed', cid, code, reason} the core ended `cid`
//   {op: 'dead', reason}             the core cannot go on (a panic, a failed boot): every
//                                    socket is closed, and none opens any more

export type ToWorker =
  | { op: 'boot'; config: string; logLevel?: string }
  | { op: 'connect'; cid: number; token: string }
  | { op: 'send'; cid: number; text: string }
  | { op: 'close'; cid: number }
  | { op: 'panic-for-test'; message: string }

export type FromWorker =
  | { op: 'ready' }
  | { op: 'frame'; cid: number; text: string }
  | { op: 'closed'; cid: number; code: number; reason: string }
  | { op: 'dead'; reason: string }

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
