/**
 * Standalone types for the AD4M Language Development Kit.
 *
 * These mirror the canonical types in `@coasys/ad4m` but are kept
 * separate so that the LDK has no runtime dependency on the executor
 * package — Languages built against the LDK can ship as standalone
 * bundles.
 */

export type DID = string;
export type Address = string;

export interface Expression<T = unknown> {
    author: DID;
    timestamp: string;
    data: T;
    proof: ExpressionProof;
}

export interface ExpressionProof {
    signature: string;
    key: string;
    valid?: boolean;
    invalid?: boolean;
    /**
     * The agent record a `did:scid` profile came in. The agent language's `expressionGet`
     * answers a `did:scid` agent's profile as the record stores it, plus this field and
     * nothing else, so a reader can check the record itself at its anchor: removing
     * `proof.record` gives back the record's `profile` exactly, and `sig` is the record
     * signature over `{profile, version, anchor}` (`coasys:agent-record`) by `proof.key`, the
     * record's `signedBy`. Absent on every other expression.
     */
    record?: AgentRecordProof;
}

/** `proof.record` on a `did:scid` profile expression: the binding of its agent record. */
export interface AgentRecordProof {
    /** The record's `version`. */
    version: number;
    /** The record's content anchor: the seq of the person's log the signer knew. */
    anchor: number;
    /** The record's `sig`, unchanged. */
    sig: string;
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

export interface Perspective {
    links: LinkExpression[];
}

/**
 * Coalesced query request — discriminated by `kind`. The set of kinds
 * a Language supports is reported via `perspective-query.supportedKinds`.
 */
export interface QueryRequest {
    kind: string;
    payload: unknown;
}

export interface QueryResponse {
    kind: string;
    payload: unknown;
}

export interface DnaSpec {
    nick: string;
    bundle?: Uint8Array;
    path?: string;
    network_seed?: string;
    source?: { type: "path" | "bundle" | "bytes"; value: string | Uint8Array };
}

export interface AppInfo {
    [key: string]: unknown;
}

export interface ZomeCall {
    dnaNick: string;
    zomeName: string;
    fnName: string;
    params: unknown;
}

// ----- JSON -----

export type JsonValue = null | boolean | number | string | JsonValue[] | JsonObject;
export interface JsonObject {
    [key: string]: JsonValue;
}

// ----- Identity wire types -----
//
// Shared by the store, the executor and the agent language. Events travel
// as opaque JSON objects: the store and the executor read them with the
// identity core, the agent language never does. Hashes, key ids and
// multikeys are strings; a bot scope is plain JSON. Optional fields are
// `null` when absent, as the Rust types serialise them.

/** The store's signature over a log's head (`coasys:head`). */
export interface SignedHead {
    scid: string;
    seq: number;
    hash: string;
    time: number;
    /** did:key of the store. */
    store: string;
    sig: string;
}

/** A bot key's pause record: the bot's owner stops the bot without revoking its key. */
export interface PauseRecord {
    scid: string;
    /** A bot key. */
    keyId: string;
    paused: boolean;
    version: number;
    /** A non-bot device key of the owner, at the head. */
    by: SignedBy;
    /** `coasys:pause`. */
    sig: string;
    /** Set by the store, outside the signature. */
    storedAt: number;
}

/** `GET /v1/logs/{scid}?from=`. */
export interface LogPage {
    events: JsonObject[];
    /** When the store appended each event (unix seconds), one per event. */
    appendedAt: number[];
    head: SignedHead;
    note: VouchNote | null;
    vouched: boolean;
    pauses: PauseRecord[];
}

/** A proof of work on a new log with no note (section 14, host admission policy, of `docs-src/identity/did-scid-coasys-1.md`). */
export interface Pow {
    /** base58btc, 16 bytes. */
    nonce: string;
    bits: number;
}

/** `POST /v1/logs/{scid}/events`. A request carries a vouching token or a proof, never both. */
export interface AppendRequest {
    events: JsonObject[];
    vouch?: string | null;
    pow?: Pow | null;
}

/** `GET /v1/pow`. */
export interface PowParams {
    bits: number;
    previousBits: number;
    changedAt: number;
}

/** `GET /v1/keys/{multikey}`: the identity a key belongs to. */
export interface KeyIndexEntry {
    /** The owner's did:scid. */
    did: string;
    /** "d3". */
    keyId: string;
    added: number;
    /**
     * Seq of the revoke that ended it, the rotate that replaced it (a master key), or the event
     * that ended the log. `null` for a key that was only unlinked.
     */
    revoked: number | null;
    /** Seq of the unlink that stopped it signing anything new. */
    unlinked?: number | null;
    /** The bot scope in force at the head. */
    bot: JsonObject | null;
    /** The bot scope's expiry; null for a standing key or a master (only a bot key expires). */
    expires: number | null;
    /** A bot key under a pause record in force; false for every other key. */
    paused: boolean;
    /** The position the answer describes. */
    head: SignedHead;
}

/** The signed part of a store request. */
export interface RequestBody {
    did: string;
    /**
     * did:key of the store the request is for, as a `SignedHead` names its store: a store
     * refuses a request for another (`403 store`), so a request cannot be replayed to a second
     * store that holds the same log. A client takes it from its configured store keys
     * (`identity.storeKeys`) or from the `store` of a signed head it checked against them.
     */
    store: string;
    keyId: string;
    kelSeq: number;
    kelHash: string;
    method: string;
    path: string;
    bodyHash: string;
    /** 16 bytes, base58btc. */
    nonce: string;
    expires: number;
}

/** Header `X-Coasys-Request` = base64url(JCS(SignedRequest)). */
export interface SignedRequest {
    req: RequestBody;
    /** `coasys:store-request`. */
    sig: string;
}

/** `PUT /v1/agents/{did}`. */
export interface AgentRecord {
    /** did:scid, or did:key for a bot or a device-only identity. */
    did: string;
    /**
     * Today's Agent: perspective, directMessageLanguage. The agent language writes a did:key
     * agent's Agent as that agent's signed AD4M expression ({author, timestamp, data, proof});
     * the store does not read it.
     */
    profile: JsonObject;
    version: number;
    /** The device did:key that signed. */
    signedBy: string;
    /**
     * The content anchor: the seq of the signer's identity log that the signer knew when it
     * signed. Required for a did:scid record, null for a did:key record. The signature holds only
     * when the log lists signedBy and that key is valid at this seq (a key revoked at seq N signs
     * nothing valid anchored at or after N), and the seq is at or below the log's head. The
     * person is the record's did and the key id is read from the log, so the anchor carries
     * neither; nor a hash, since the store keeps one branch of a fork.
     */
    anchor: number | null;
    /** `coasys:agent-record` scheme over {profile, version, anchor}. */
    sig: string;
}

/** The platform's note that it checked one email address for this identity. */
export interface VouchNote {
    did: string;
    /** "email". */
    method: string;
    time: number;
    /** did:key of the vouching key. */
    voucher: string;
    /** `coasys:vouch`. */
    sig: string;
}

/** The position of the master key that signed an offer or a pause record. */
export interface SignedBy {
    keyId: string;
    kelSeq: number;
    kelHash: string;
}

/** "node" = an executor. */
export type OfferKind = "device" | "node" | "bot";

export interface Offer {
    scid: string;
    /** 16 random bytes, base58btc. */
    offerId: string;
    kind: OfferKind;
    /** multihash_b58(sha256("coasys:offer" ‖ s)). */
    commit: string;
    /** Unix seconds, at most issue time + 300. */
    expires: number;
    /** A bound offer: only this signing key may claim. Absent on an unbound offer. */
    deviceKey?: string;
    /** A bot offer's scope. Absent on any other offer. */
    bot?: JsonObject;
}

/** `coasys:offer` over {offer, by}, by the current master key. */
export interface SignedOffer {
    offer: Offer;
    by: SignedBy;
    sig: string;
}

export interface Claim {
    offerId: string;
    /** 32 bytes, base58btc; the store checks it against `commit` and never stores it. */
    s: string;
    deviceKey: string;
    /** X25519 of the device key. */
    encKey: string;
    /** Present (true) only for an app that may keep the master key. */
    canKeepMaster?: boolean;
    /** "Pixel 8", at most 64 characters; never enters the log. */
    hint?: string;
    /** The device key over signing_bytes("coasys:claim", ClaimBody). */
    coSig: string;
}

/** What the holder sees for a claim; `s` is gone. */
export interface ClaimView {
    deviceKey: string;
    encKey: string;
    canKeepMaster: boolean;
    hint: string | null;
    coSig: string;
    claimedAt: number;
}

export type OfferState =
    | { state: "open" }
    | { state: "claimed"; claim: ClaimView }
    | { state: "spent"; seq: number }
    | { state: "expired" }
    | { state: "cancelled" }
    | { state: "contested" }
    | { state: "superseded" };

/** One item of `GET /v1/offers/{scid}`. */
export interface OfferListing {
    offer: SignedOffer;
    state: OfferState;
}

/** `POST /v1/offers/{scid}`. */
export interface OfferOpened {
    offerId: string;
}

/** `POST /v1/offers/{scid}/{offerId}/claim`: kind and expires come from the stored offer. */
export interface ClaimReceipt {
    state: "claimed";
    kind: OfferKind;
    expires: number;
}

/** `GET /v1/offers/{scid}/{offerId}/state`: `claimed`, `spent` with the add's seq, or a terminal state. */
export interface OfferProgress {
    state: string;
    seq?: number;
}

/** An inbox's address: before the device joins, the pre-join address of its device string; after, its key id. */
export type InboxAddress = { pre: string } | { scid: string; keyId: string };

/** The bound offer a pre-join write is for. */
export interface InboxBind {
    scid: string;
    offerId: string;
    /** The device string's signing key, the offer's bound key. No `r`: it enters the seal, never the store. */
    sign: string;
}

/** The body of an inbox write; only a pre-join write carries `bind`. */
export interface InboxWrite {
    /** base64url HPKE ciphertext, at most 8 KiB. */
    sealed: string;
    bind?: InboxBind;
    /** Seconds the message lives, at least 1; the store cuts a longer one to the message's normal life (pre-join: the offer's `expires`; joined: 30 days). */
    ttl?: number;
}

export interface InboxStored {
    id: string;
    expires: number;
}

/** Who wrote an inbox message, as the store checked it. */
export type InboxWriter =
    | { kind: "offer"; scid: string; offerId: string }
    | { kind: "master"; scid: string; keyId: string };

export interface InboxMessage {
    /** The store's order of arrival; pass the last one as `after` to read the next page. */
    seq: number;
    id: string;
    sealed: string;
    writer: InboxWriter;
    storedAt: number;
    expires: number;
}

/**
 * A pre-join read or acknowledgement (header `X-Coasys-Inbox`), signed by the device
 * string's key under `coasys:inbox-read` over every field but `sig`.
 */
/** A pre-join read; it carries no `r`, and the store serves only the messages bound to `sign`. */
export interface PreInboxAuth {
    address: string;
    sign: string;
    /** did:key of the store the read is for, as a `SignedRequest`'s `store`: a store refuses a read for another (`403 store`). */
    store: string;
    method: string;
    path: string;
    nonce: string;
    expires: number;
    sig: string;
}

/** The private details record, encrypted; the store never reads it. */
export interface SealedRecord {
    version: number;
    /** Key id or "recovery" → the record key sealed to that reader. */
    wrapped: Record<string, string>;
    /** sha2-256 multihash of the record key, base58btc: a reader refuses a wrap that holds another key. */
    keyHash: string;
    recoveryKey?: string;
    /** The current master's attestation of `recoveryKey`; present exactly when it is. */
    recoveryAttestation?: RecoveryAttestation;
    nonce: string;
    ciphertext: string;
    /** The writer's key id: a device key without the bot mark, or the current master. */
    signer: string;
    /** That key over the envelope (`coasys:private-record`). */
    sig: string;
}

/** A master key over `{scid, recoveryKey, keyId, n}` (`coasys:recovery-key`). */
export interface RecoveryAttestation {
    /** The master key's id ("m0"). */
    keyId: string;
    /** The master's counter for its attestations; a reader refuses a lower one than it has seen. */
    n: number;
    sig: string;
}

/**
 * The store's word that it accepted a record write: its head key (`store`, a did:key) over
 * `{scid, version, envelope, seq, kelHash, time, store}` (`coasys:record-receipt`). `envelope` is
 * the hash of the signed envelope, `seq` and `kelHash` the log's head the write was checked
 * against, `time` the store's clock then; a reader checks that its log holds `kelHash` at `seq`
 * and the record's writer there, so a record outlives its writer's revocation unless the revoke's
 * `since` is at or before `time`.
 */
export interface RecordReceipt {
    scid: string;
    version: number;
    /** sha2-256 multihash of the signed envelope, base58btc. */
    envelope: string;
    seq: number;
    /** sha2-256 multihash of the log's event at `seq`, base58btc. */
    kelHash: string;
    /** When the store accepted the write, in seconds since the Unix epoch. */
    time: number;
    /** did:key of the store. */
    store: string;
    sig: string;
}

/** `GET /v1/private/{scid}`: the stored record with the store's receipt for it. */
export interface StoredRecord {
    record: SealedRecord;
    receipt: RecordReceipt;
}

/** The answer of a record write: the version and the store's receipt for it. */
export interface RecordStored {
    version: number;
    receipt: RecordReceipt;
}

export type DeviceRequestBody =
    | { kind: "send-master" }
    | { kind: "confirm-revoke"; keyIds: string[]; rotate: boolean };

/** `POST /v1/requests/{scid}`. */
export interface PostedRequest {
    body: DeviceRequestBody;
    /** At most 7 days ahead. */
    expires: number;
}

export interface RequestPosted {
    id: string;
}

/** One request of the box, with the signed request the device posted it with. */
export interface DeviceRequest {
    id: string;
    body: DeviceRequestBody;
    /** The posting device key's id. */
    by: string;
    created: number;
    expires: number;
    signed: SignedRequest;
}

/**
 * The agent language's identity interface (section 5.8 of
 * `docs-src/language-interface-spec.md`).
 * Each call maps to one store route. The language signs nothing and holds
 * no key: signed events and requests pass through unchanged. A refusal
 * throws an `IdentityError` carrying an `IdentityErrorCode`.
 */
export interface IdentitySpec {
    /**
     * GET /v1/logs/{scid}?from=: one page of at most 256 events from `from`, read from the
     * language's own store only. A did:scid `src` hint names another host; the executor
     * fetches that host itself over the did:scid host profile, never through the language.
     */
    log(did: string, from: number): Promise<LogPage | null>;
    /** GET /v1/heads/{scid} */
    head(did: string): Promise<SignedHead | null>;
    /** POST /v1/logs/{scid}/events */
    append(did: string, req: AppendRequest): Promise<SignedHead>;
    /** GET /v1/keys/{multikey}?wait= (0–8 seconds) */
    keyOwner(multikey: string, waitSec?: number): Promise<KeyIndexEntry | null>;
    /** GET /v1/pow */
    powParams(): Promise<PowParams>;
    /** POST /v1/notes/{scid} */
    attachNote(did: string, token: string, req: SignedRequest): Promise<VouchNote>;
    /** PUT /v1/agents/{did}; no signed request for a did:key record. */
    putAgent(record: AgentRecord, req?: SignedRequest): Promise<void>;
    /** POST /v1/offers/{scid} */
    openOffer(offer: SignedOffer): Promise<OfferOpened>;
    /** GET /v1/offers/{scid}?wait=, signed by the current master key */
    listOffers(did: string, req: SignedRequest, waitSec?: number): Promise<OfferListing[]>;
    /** DELETE /v1/offers/{scid}/{offerId}, signed by the current master key */
    cancelOffer(did: string, offerId: string, req: SignedRequest): Promise<void>;
    /** POST /v1/offers/{scid}/{offerId}/claim */
    claimOffer(did: string, offerId: string, claim: Claim): Promise<ClaimReceipt>;
    /** GET /v1/offers/{scid}/{offerId}/state?key=&wait= */
    offerState(did: string, offerId: string, key: string, waitSec?: number): Promise<OfferProgress>;
    /** PUT /v1/inbox/pre/{pre} (with bind) or /v1/inbox/{scid}/{keyId}, signed by the current master key */
    inboxPut(address: InboxAddress, write: InboxWrite, req: SignedRequest): Promise<InboxStored>;
    /**
     * GET of an inbox ?wait= (0–8 seconds)&after=: a pre-join read for {pre}, the device key's
     * request for {scid, keyId}. One page of the messages with `seq` above `after` (default 0);
     * ask again with the last `seq` until a page is empty.
     */
    inboxList(address: InboxAddress, auth: SignedRequest | PreInboxAuth, waitSec?: number, after?: number): Promise<InboxMessage[]>;
    /** DELETE of message `id` of an inbox */
    inboxAck(address: InboxAddress, id: string, auth: SignedRequest | PreInboxAuth): Promise<void>;
    /** GET /v1/private/{scid}: the record with the store's receipt; null before the first write */
    getRecord(did: string, req: SignedRequest): Promise<StoredRecord | null>;
    /** PUT /v1/private/{scid} */
    putRecord(did: string, record: SealedRecord, req: SignedRequest): Promise<RecordStored>;
    /** POST /v1/requests/{scid} */
    postRequest(did: string, post: PostedRequest, req: SignedRequest): Promise<RequestPosted>;
    /** GET /v1/requests/{scid}?since= */
    listRequests(did: string, since: number, req: SignedRequest): Promise<DeviceRequest[]>;
    /** DELETE /v1/requests/{scid}/{id} */
    deleteRequest(did: string, id: string, req: SignedRequest): Promise<void>;
}

export type IdentityForbiddenReason =
    | "vouch"
    | "pow"
    | "claim"
    | "signer"
    | "secret"
    | "bound"
    | "cosig"
    | "writer"
    /** A signed request or a pre-join inbox read for another store. */
    | "store";

/** How the identity interface refuses a call; HTTP statuses map one to one. */
export type IdentityErrorCode =
    | { code: "conflict"; head: SignedHead }
    | { code: "key-taken"; key: string }
    | { code: "forbidden"; reason: IdentityForbiddenReason }
    | { code: "invalid"; reason: string }
    | { code: "rate-limited"; scope: "address" | "global" | "identity"; retryAfterSec: number }
    /** 410: an offer, inbox message or request that ended, with its state. */
    | { code: "gone"; state: string }
    /** 404: an unknown offer, inbox address or record. */
    | { code: "not-found" }
    | { code: "unavailable" };

// ----- Token interface (interfaces only) -----

/** A decimal string: no floats, no 2^53 limit. */
export interface Amount {
    value: string;
    decimals: number;
}

export interface TokenBalance {
    account: string;
    asset: string;
    amount: Amount;
    asOf: number;
}

export interface TokenTransfer {
    id: string;
    /** Accounts are DIDs: did:scid or did:key. */
    from: string;
    to: string;
    /** The implementation's asset id, for example "unyt:<id>" or "synergy:<id>". */
    asset: string;
    amount: Amount;
    memo?: string;
    time: number;
    state: "pending" | "settled" | "refused";
}

export interface TransferPage {
    items: TokenTransfer[];
    cursor: string | null;
}

export interface TokenSpec {
    assets(): Promise<string[]>;
    balance(account: string, asset: string): Promise<TokenBalance>;
    /** Sends from the agent that the language runs for. The language signs through its context, as for expressions. */
    send(to: string, asset: string, amount: Amount, memo?: string): Promise<TokenTransfer>;
    /** Transfers to the agent, newest last, after `cursor`. */
    received(cursor: string | null, limit: number): Promise<TransferPage>;
    /** Fires for every new transfer in or out, and for every change of state. */
    onTransfer(callback: (transfer: TokenTransfer) => void): void;
}

export type TokenErrorCode =
    | { code: "disabled" }
    | { code: "unknown-asset" }
    | { code: "unknown-account" }
    | { code: "insufficient" }
    | { code: "refused"; reason: string }
    | { code: "unavailable" };

/** The tag of the language signal that carries a token transfer. */
export const TOKEN_TRANSFER_SIGNAL = "token-transfer";

/** The language signal a transfer reaches the executor as. */
export interface TokenTransferSignal {
    tag: typeof TOKEN_TRANSFER_SIGNAL;
    transfer: TokenTransfer;
}

export function tokenTransferSignal(transfer: TokenTransfer): TokenTransferSignal {
    return { tag: TOKEN_TRANSFER_SIGNAL, transfer };
}
