/**
 * Shared types for the Server Link Language.
 *
 * Split into two families:
 *   - AD4M-facing types (Expression, LinkExpression, PerspectiveDiff, ...)
 *     mirror the subset of @coasys/ad4m-ldk types needed by a link
 *     language. Kept local so pure/core modules can be imported and
 *     tested without pulling in the ad4m:host runtime.
 *   - Server-facing "wire" types describe the JSON shapes exchanged
 *     with link-server over HTTP and WebSocket. Every commit is one
 *     encrypted batch (`BatchCommit`) — see src/encryption.ts.
 */

// ---------------------------------------------------------------------------
// AD4M core types
// ---------------------------------------------------------------------------

export type DID = string;
export type Address = string;

export interface ExpressionProof {
    signature: string;
    key: string;
    valid?: boolean;
    invalid?: boolean;
}

export interface Expression<T = unknown> {
    author: DID;
    timestamp: string;
    data: T;
    proof: ExpressionProof;
}

export interface Link {
    source: string;
    target: string;
    predicate?: string;
}

export interface LinkExpression extends Expression<Link> {
    status?: string;
}

export interface PerspectiveDiff {
    additions: LinkExpression[];
    removals: LinkExpression[];
}

/** Telepresence online-agent record, keyed by DID with an opaque status payload. */
export interface OnlineAgent {
    did: DID;
    status?: unknown;
}

// ---------------------------------------------------------------------------
// Server wire types (HTTP + WebSocket JSON shapes)
// ---------------------------------------------------------------------------

/**
 * A commit's diff on the wire: the JSON of `{additions, removals}`,
 * brotli-compressed, then AES-256-GCM under room key `key_version`; both
 * fields base64. See src/encryption.ts sealBatch / openBatch.
 */
export interface EncryptedBatch {
    ciphertext: string;
    nonce: string;
    key_version: number;
}

/**
 * A commit as the server stores and relays it: the batch, and in the clear
 * the hashes (`wireLinkHash`) of the links it adds and removes. On the way
 * back the server lists only the hashes that changed its state, so a
 * receiver applies only the batch's links these lists name.
 */
export interface BatchCommit {
    batch: EncryptedBatch;
    added: string[];
    removed: string[];
}

export interface AuthChallengeResponse {
    challenge: string;
}

export interface AuthTokenResponse {
    token: string;
}

/** Where the server put an accepted commit in the room's log. A commit that
 *  changed nothing (a resend) gets `{}`: it has no sequence. */
export interface CommitResponse {
    sequence?: number;
    revision?: string;
}

/**
 * A commit as the room's log holds it: its sequence (dense per room, from 1)
 * and the room's revision just after it. `/sync` and the WebSocket push name
 * in `added`/`removed` the hashes it changed; a `/render` entry names in
 * `added` only those still live and nothing in `removed`.
 */
export interface Entry extends BatchCommit {
    sequence: number;
    revision: string;
}

/** One page of the log after `since`. */
export interface SyncResponse {
    entries: Entry[];
    /** The room's last sequence. */
    sequence: number;
    /** The `since` of the next page; null on the last page. */
    next: number | null;
}

/** One page of the room's snapshot: the entries in `(after, upto]` that still add a live link. */
export interface RenderResponse {
    entries: Entry[];
    /** The sequence the snapshot is pinned at: send it back with each page, then tail `/sync` from it. */
    upto: number;
    /** The room's revision at `upto`. */
    revision: string;
    /** The `after` of the next page; null on the last page. */
    next: number | null;
}

/** `POST /missing`: the asked hashes the room does not hold, at its sequence `sequence`. */
export interface MissingResponse {
    missing: string[];
    sequence: number;
}

export interface PeersResponse {
    peers: DID[];
}

export interface AclMember {
    did: DID;
}

export interface AclResponse {
    admin: DID;
    members: AclMember[];
}

export interface KeysResponseEntry {
    encryptedKey: SealedBox;
    version: number;
    /** The rotation's commitment to the version's key; absent for a version from before commitments. */
    commitment?: string;
}

export interface KeysResponse {
    keys: KeysResponseEntry[];
}

export interface MemberMissingKeys {
    did: string;
    missingVersions: number[];
}

export interface MissingKeysResponse {
    membersNeedingHistoricalKeys: MemberMissingKeys[];
}

// ---------------------------------------------------------------------------
// WebSocket message types
// ---------------------------------------------------------------------------

export type ServerWsMessage =
    | { type: "diff"; entry: Entry }
    | { type: "telepresence-signal"; fromDid: DID; payload: unknown }
    | { type: "telepresence-broadcast"; fromDid: DID; payload: unknown }
    | { type: "online-agents"; agents: OnlineAgent[] }
    | { type: "peer-joined"; did: DID }
    | { type: "peer-left"; did: DID }
    | { type: "status-changed"; did: DID; status: unknown }
    | { type: "keys-granted"; versions: number[] }
    | { type: "key-needed"; did: DID }
    | { type: "auth-error"; error: string };

export type ClientWsMessage =
    | { type: "auth"; token: string }
    | { type: "telepresence-signal"; toDid: DID; payload: unknown }
    | { type: "telepresence-broadcast"; payload: unknown }
    | { type: "set-online-status"; status: unknown };

// ---------------------------------------------------------------------------
// E2E encryption envelope
// ---------------------------------------------------------------------------

/**
 * A room key version sealed to one member's DID by `sealToDid`
 * (src/encryption.ts: X25519 form of the DID's Ed25519 key, ECDH +
 * HKDF-SHA256 + AES-256-GCM; docs-src/host-contract.md "Sealed boxes").
 * Only that member's executor opens it (`agentOpenSealed`).
 */
export interface SealedBox {
    /** Hex-encoded ephemeral X25519 public key used for this seal. */
    ephemeralPublicKey: string;
    /** Hex-encoded 12-byte AES-GCM nonce. */
    nonce: string;
    /** Hex-encoded AES-256-GCM ciphertext (includes the auth tag). */
    ciphertext: string;
}
