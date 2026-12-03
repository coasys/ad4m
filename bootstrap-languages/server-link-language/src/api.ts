/**
 * Server HTTP client — thin, typed wrappers around every
 * link-server REST endpoint. Pure module: takes the Transport
 * singleton from adapters.ts (swappable for a mock in tests) and never
 * imports ad4m:host directly.
 */

import { getTransport } from "./adapters.js";
import type { RoomConfig } from "./adapters.js";
import type {
    AclResponse,
    AuthChallengeResponse,
    AuthTokenResponse,
    BatchCommit,
    CommitResponse,
    Entry,
    MissingKeysResponse,
    MissingResponse,
    KeysResponse,
    PeersResponse,
    RenderResponse,
    SealedBox,
    SyncResponse,
} from "./types.js";

export class ApiError extends Error {
    status: number;
    /** A 429's `retryAfterSec`: the seconds the server asks the caller to wait. */
    retryAfterSec?: number;
    constructor(status: number, message: string) {
        super(message);
        this.name = "ApiError";
        this.status = status;
    }
}

/** The `retryAfterSec` of a 429 body, or undefined when it has none. */
function retryAfterOf(body: string): number | undefined {
    try {
        const { retryAfterSec } = JSON.parse(body) as { retryAfterSec?: unknown };
        return typeof retryAfterSec === "number" && retryAfterSec >= 0 ? retryAfterSec : undefined;
    } catch {
        return undefined;
    }
}

function roomUrl(config: RoomConfig, path: string): string {
    const base = config.serverUrl.replace(/\/+$/, "");
    return `${base}/rooms/${encodeURIComponent(config.roomId)}${path}`;
}

function jsonHeaders(token?: string): Record<string, string> {
    const headers: Record<string, string> = { "Content-Type": "application/json" };
    if (token) headers["Authorization"] = `Bearer ${token}`;
    return headers;
}

async function request<T>(
    url: string,
    method: string,
    headers: Record<string, string>,
    body?: string,
): Promise<T> {
    const res = await getTransport().fetch(url, method, headers, body ?? "");
    if (res.status < 200 || res.status >= 300) {
        const error = new ApiError(res.status, res.body || `HTTP ${res.status} from ${method} ${url}`);
        if (res.status === 429) error.retryAfterSec = retryAfterOf(res.body);
        throw error;
    }
    if (!res.body || res.body.length === 0) {
        return undefined as unknown as T;
    }
    try {
        return JSON.parse(res.body) as T;
    } catch (err) {
        throw new ApiError(
            res.status,
            `Invalid JSON response from ${method} ${url}: ${(err as Error).message}`,
        );
    }
}

// ---------------------------------------------------------------------------
// Auth
// ---------------------------------------------------------------------------

/** Step 1: POST {did} -> {challenge} */
export async function requestChallenge(config: RoomConfig, did: string): Promise<string> {
    const res = await request<AuthChallengeResponse>(
        roomUrl(config, "/auth"),
        "POST",
        jsonHeaders(),
        JSON.stringify({ did }),
    );
    return res.challenge;
}

/**
 * Step 2: POST {did, challenge, signature} -> {token}. The call that creates
 * the room makes this agent its admin; every room refuses plaintext from
 * creation.
 */
export async function verifyChallenge(
    config: RoomConfig,
    did: string,
    challenge: string,
    signature: string,
): Promise<string> {
    const res = await request<AuthTokenResponse>(
        roomUrl(config, "/auth"),
        "POST",
        jsonHeaders(),
        JSON.stringify({ did, challenge, signature }),
    );
    return res.token;
}

// ---------------------------------------------------------------------------
// Perspective sync / commit
// ---------------------------------------------------------------------------

export async function commitDiff(config: RoomConfig, token: string, diff: BatchCommit): Promise<CommitResponse> {
    const res = await request<unknown>(roomUrl(config, "/commit"), "POST", jsonHeaders(token), JSON.stringify(diff));
    if (!res || typeof res !== "object") return {};
    const { sequence, revision } = res as { sequence?: unknown; revision?: unknown };
    return {
        sequence: typeof sequence === "number" ? sequence : undefined,
        revision: typeof revision === "string" ? revision : undefined,
    };
}

/** Throws unless `ok`: an answer without the expected fields cannot be read. */
function expectBody(ok: boolean, method: string, path: string): void {
    if (!ok) throw new Error(`link server answered ${method} ${path} without the expected body`);
}

/** Whether `entry` is a log entry after `after`: a sequence and a revision. Its batch is checked when applied. */
export function isEntry(entry: unknown, after = 0): entry is Entry {
    const e = entry as Partial<Entry> | null;
    return !!e && typeof e === "object" && Number.isSafeInteger(e.sequence) && e.sequence! > after &&
        typeof e.revision === "string";
}

/** Whether `entries` are log entries after `after`, in sequence order. */
function isEntryList(entries: unknown, after: number): entries is Entry[] {
    if (!Array.isArray(entries)) return false;
    let last = after;
    for (const entry of entries) {
        if (!isEntry(entry, last)) return false;
        last = entry.sequence;
    }
    return true;
}

/** The `next` of a page: null, or a sequence past `after`. */
function isNext(next: unknown, after: number): next is number | null {
    return next === null || (Number.isSafeInteger(next) && (next as number) > after);
}

/** One page of the log after `since`. The server sizes the page. */
export async function fetchSync(config: RoomConfig, token: string, since: number): Promise<SyncResponse> {
    const path = `/sync?since=${since}`;
    const res = await request<SyncResponse>(roomUrl(config, path), "GET", jsonHeaders(token));
    expectBody(
        isEntryList(res?.entries, since) && Number.isSafeInteger(res.sequence) && isNext(res.next, since),
        "GET",
        path,
    );
    return res;
}

/**
 * One page of the room's snapshot: the live entries in `(after, upto]`. The
 * first page (`upto` null) pins the snapshot at the room's head and names it
 * in its `upto`; every later page sends it back. The server sizes the page.
 */
export async function fetchRender(
    config: RoomConfig,
    token: string,
    after: number,
    upto: number | null,
): Promise<RenderResponse> {
    const path = `/render?after=${after}` + (upto !== null ? `&upto=${upto}` : "");
    const res = await request<RenderResponse>(roomUrl(config, path), "GET", jsonHeaders(token));
    expectBody(
        isEntryList(res?.entries, after) &&
            Number.isSafeInteger(res.upto) &&
            typeof res.revision === "string" &&
            isNext(res.next, after),
        "GET",
        path,
    );
    return res;
}

/** The hashes of `hashes` the room does not hold, and the room's sequence the answer is of. At most `MAX_MISSING_HASHES` per call. */
export async function fetchMissing(config: RoomConfig, token: string, hashes: string[]): Promise<MissingResponse> {
    const res = await request<MissingResponse>(
        roomUrl(config, "/missing"),
        "POST",
        jsonHeaders(token),
        JSON.stringify({ hashes }),
    );
    expectBody(
        Array.isArray(res?.missing) && res.missing.every((h) => typeof h === "string") &&
            Number.isSafeInteger(res.sequence),
        "POST",
        "/missing",
    );
    return res;
}

/** The most hashes the link server takes in one `/missing` call. */
export const MAX_MISSING_HASHES = 10_000;

// ---------------------------------------------------------------------------
// Peers / revision / ACL / keys
// ---------------------------------------------------------------------------

export async function fetchPeers(config: RoomConfig, token: string): Promise<string[]> {
    const res = await request<Partial<PeersResponse>>(roomUrl(config, "/peers"), "GET", jsonHeaders(token));
    return res.peers ?? [];
}

// ---------------------------------------------------------------------------
// E2E key rotation (client-side, server never sees plaintext)
// ---------------------------------------------------------------------------

export interface RotateKeyEntry {
    did: string;
    encryptedKey: SealedBox;
}

export interface RotateResponse {
    version: number;
    recipients: string[];
}

/**
 * Rotates the room's E2E key (room admin only). The caller generates the
 * room key locally, seals it to each ACL member's DID, and sends only the
 * sealed boxes and the key's commitment (`roomKeyCommitment`). The server
 * never touches the plaintext key.
 */
export async function rotateKeys(
    config: RoomConfig,
    token: string,
    keys: RotateKeyEntry[],
    commitment: string,
): Promise<RotateResponse> {
    return request<RotateResponse>(
        roomUrl(config, "/keys/rotate"),
        "POST",
        jsonHeaders(token),
        JSON.stringify({ keys, commitment }),
    );
}

/** Drops this agent's box for `version`, so a member holding the version grants it again. */
export async function deleteRoomKey(config: RoomConfig, token: string, version: number): Promise<void> {
    // No body, so no JSON content type: the server refuses an empty JSON body.
    await request<unknown>(roomUrl(config, `/keys/${version}`), "DELETE", { Authorization: `Bearer ${token}` });
}

/**
 * Fetches the room key versions sealed to this agent. The server answers 200
 * with an empty list when it holds none: the agent waits for one. Any error
 * status, 404 included, throws.
 */
export async function fetchRoomKeys(config: RoomConfig, token: string): Promise<KeysResponse> {
    const res = await request<Partial<KeysResponse> | undefined>(roomUrl(config, "/keys"), "GET", jsonHeaders(token));
    // A body without a list is a broken answer, not "no keys": throwing keeps a loaded ring (`afterFailedKeyRead`).
    if (!Array.isArray(res?.keys)) throw new Error("server-link-language: /keys answered without a keys list");
    return { keys: res.keys };
}

// ---------------------------------------------------------------------------
// E2E key grant (any member re-seals versions it holds for a member lacking them)
// ---------------------------------------------------------------------------

export interface GrantKeyEntry {
    version: number;
    encryptedKey: SealedBox;
}

export async function grantKeys(
    config: RoomConfig,
    token: string,
    targetDid: string,
    keys: GrantKeyEntry[],
): Promise<number[]> {
    const res = await request<{ granted: number[] }>(
        roomUrl(config, "/keys/grant"),
        "POST",
        jsonHeaders(token),
        JSON.stringify({ targetDid, keys }),
    );
    return res.granted ?? [];
}

// ---------------------------------------------------------------------------
// E2E missing keys + ACL query
// ---------------------------------------------------------------------------

/** Any member. Returns the ACL members lacking key versions, by DID. */
export async function fetchMissingKeys(config: RoomConfig, token: string): Promise<MissingKeysResponse> {
    const res = await request<Partial<MissingKeysResponse>>(
        roomUrl(config, "/keys/missing"), "GET", jsonHeaders(token),
    );
    return { membersNeedingHistoricalKeys: res.membersNeedingHistoricalKeys ?? [] };
}

/** Returns the room's admin DID and its ACL members' DIDs. */
export async function fetchAclInfo(config: RoomConfig, token: string): Promise<AclResponse> {
    const res = await request<Partial<AclResponse>>(roomUrl(config, "/acl"), "GET", jsonHeaders(token));
    return { admin: res.admin ?? "", members: res.members ?? [] };
}

// ---------------------------------------------------------------------------
// WebSocket URL
// ---------------------------------------------------------------------------

/**
 * Returns the WebSocket endpoint URL for a room. The token is NOT
 * included in the URL — auth happens via a first-message frame
 * (`{type:"auth",token:"..."}`) sent immediately after the upgrade
 * completes. This keeps JWTs out of access logs, CDN caches, and
 * browser history.
 */
export function wsUrl(config: RoomConfig): string {
    const httpUrl = roomUrl(config, "/ws");
    return httpUrl.replace(/^http/, "ws"); // http(s):// -> ws(s)://
}
