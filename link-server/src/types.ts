/**
 * Shared types for the link-server.
 *
 * The server never sees a link. A commit is one encrypted batch and, in the
 * clear, the hashes of the links it adds and removes: the server keeps the
 * room's set of live hashes (an OR-Set, remove by hash) and its revision
 * from those alone. Hashes travel as 64 lowercase hex characters, ciphertext
 * and nonce as base64; the database stores the hashes as bytes and the
 * ciphertext and nonce as the base64 the client sent.
 */

/**
 * One commit's links in one ciphertext: AES-256-GCM, under room key version
 * `key_version`, of the compressed JSON `{additions, removals}` of signed
 * LinkExpressions. Base64. The server never opens it.
 */
export interface EncryptedBatch {
  ciphertext: string;
  nonce: string;
  key_version: number;
}

/**
 * A commit: the batch, and the hash of every link it adds and removes, so the
 * server keeps the OR-Set and the revision without opening the batch.
 */
export interface BatchCommit {
  batch: EncryptedBatch;
  added: string[];
  removed: string[];
}

/**
 * A commit as the log holds it and sends it on: its sequence (dense per room,
 * from 1), the room's revision just after it, and in `added`/`removed` only
 * the hashes it changed. A member takes from the batch only the links these
 * name. A `/render` entry names in `added` only the hashes still live and has
 * no `removed`.
 */
export interface LogEntry extends BatchCommit {
  sequence: number;
  revision: string;
}

export interface OnlineAgent {
  did: string;
  status?: unknown;
}

/** Server -> client WebSocket push messages. */
export type ServerWsMessage =
  | { type: "diff"; entry: LogEntry }
  | { type: "telepresence-signal"; fromDid: string; payload: unknown }
  | { type: "telepresence-broadcast"; fromDid: string; payload: unknown }
  | { type: "online-agents"; agents: OnlineAgent[] }
  | { type: "peer-joined"; did: string }
  | { type: "peer-left"; did: string }
  | { type: "status-changed"; did: string; status: unknown }
  | { type: "keys-granted"; versions: number[] }
  /** A member signed in without every version of the room's key: a member online that holds them grants them. Not presence. */
  | { type: "key-needed"; did: string }
  | { type: "auth-error"; error: string };

/** Client -> server WebSocket messages. */
export type ClientWsMessage =
  | { type: "auth"; token: string }
  | { type: "telepresence-signal"; toDid: string; payload: unknown }
  | { type: "telepresence-broadcast"; payload: unknown }
  | { type: "set-online-status"; status: unknown };

/** Empty-room revision, as hex on the wire: 32 zero bytes. */
export const EMPTY_REVISION = "0".repeat(64);

/**
 * XOR a revision with a link hash, in place. XOR is commutative,
 * associative, and self-inverse, so this gives O(1) incremental revision
 * updates: adding a link XORs its hash in, removing it XORs it back out.
 * Two rooms with the same live links always have the same revision,
 * whatever the order of the adds and removes.
 */
export function xorInto(revision: Buffer, hash: Buffer): void {
  for (let i = 0; i < 32; i++) revision[i] ^= hash[i];
}

export interface RoomParams {
  roomId: string;
}

export interface AuthClaims {
  did: string;
  roomId: string;
  token: string;
}

// Augment FastifyRequest so preValidation/preHandler hooks can stash verified
// auth claims for downstream handlers without `any` casts at every call site.
declare module "fastify" {
  interface FastifyRequest {
    authClaims?: AuthClaims;
    /** The bytes of the body received so far (routes.ts, `countBody`). */
    receivedBytes?: number;
    /** The body of an auth request as received (routes.ts, `keepBody`), for the membrane's body hash. */
    rawBody?: Uint8Array;
  }
}

