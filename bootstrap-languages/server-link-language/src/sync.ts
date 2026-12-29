/**
 * Sync logic: HTTP commit, the pull of the room's log, and the single path
 * every inbound entry takes, however it arrived.
 *
 * ## THE CRITICAL RULE
 *
 * The AD4M executor discards the return value of `perspectiveSyncSync()`.
 * The *only* way an inbound link reaches the perspective is
 * `emitPerspectiveDiff`. Every inbound entry (a WebSocket push, a `/sync`
 * page entry, a `/render` page entry) goes through `receive`, and every link
 * a held entry gives later goes through `retryHeld`; `emit` is the only
 * function in this module that calls `deps().emitDiff`. Do not add a second
 * inbound path.
 *
 * ## The language holds no link
 *
 * The executor keeps the perspective. The language keeps only its cursor in
 * the room's log and the entries it could not open yet (see store.ts). An
 * entry is applied once: when its sequence is the one after the cursor (a
 * `/render` entry: past the cursor), and in the same step the cursor moves
 * to it. While a render runs, a WebSocket push applies nothing: the render
 * or the tail after it brings that entry. An applied entry's links go to the executor as
 * the batch has them, removals included, so a removal needs no lookup of the
 * link it removes. The executor's store is idempotent, so a link that
 * arrives twice (our own commit, read back from the log) changes nothing.
 *
 * Opening a batch is async (decompression), so inbound work runs one entry
 * at a time, in arrival order (`inOrder`): each entry checks the cursor,
 * opens its batch and applies. Only work in that queue moves the cursor, so
 * nothing moves it while a batch opens.
 *
 * An entry no key this agent holds opens is held (its sequence and key
 * version) and the cursor moves past it. Once a key opens it, `retryHeld`
 * reads it again from the log and emits the links whose state it still
 * decides: an addition the room still holds, a removal the room still lacks
 * (`POST /missing`). The room's later entries were applied in the meantime,
 * so the room's present state is the one to match. When an entry past the
 * answer's sequence is applied while the answer comes, the entry stays held
 * for the next retry.
 */

import * as store from "./store.js";
import * as api from "./api.js";
import type { RoomConfig } from "./adapters.js";
import type { BatchCommit, EncryptedBatch, Entry, LinkExpression, PerspectiveDiff, RenderResponse } from "./types.js";
import {
    latestKeyVersion,
    openBatch,
    sealBatch,
    wireLinkHash,
    type KeyRing,
} from "./encryption.js";

export interface SyncDeps {
    config: RoomConfig;
    /** Resolves to a guaranteed-fresh bearer token, re-authenticating as needed. */
    getToken: () => Promise<string>;
    /** Drops the cached token so the next getToken() re-authenticates. Called
     *  when the server answers 401: it revoked or no longer knows the session. */
    invalidateToken?: () => void;
    /** MUST be called for every inbound link: see the module doc above. */
    emitDiff: (diff: PerspectiveDiff) => void;
    emitSyncState?: (state: string) => void;
    /** Returns the current key ring, or null while this agent holds no room key. */
    getKeyRing: () => KeyRing | null;
    /** Re-reads the key ring from the server. A pull calls it while entries
     *  wait for a key, then retries them (`retryHeld`) whatever it found. */
    refreshKeyRing?: () => Promise<void>;
    /** Called after every sync cycle, whether its pull succeeded or not.
     *  A member holding keys uses it to grant them to members lacking them:
     *  the periodic HTTP sync is the fallback discovery path when onPeerJoined
     *  never fires, and a pull that fails must not stop the grants a joiner
     *  waits for. */
    onPostSync?: () => Promise<void>;
}

let _deps: SyncDeps | null = null;

export function initSync(deps: SyncDeps): void {
    _deps = deps;
}

function deps(): SyncDeps {
    if (!_deps) {
        throw new Error("sync module not initialized. Call initSync() during language init().");
    }
    return _deps;
}

/**
 * Runs `fn` with a bearer token. A 401 means the server dropped the session
 * (revocation, expiry sweep, data reset), so the cached token is discarded
 * and `fn` runs once more with a fresh one. Without this the dead token is
 * reused until the executor restarts and nothing reaches the server.
 */
async function withToken<T>(fn: (token: string) => Promise<T>): Promise<T> {
    const d = deps();
    try {
        return await fn(await d.getToken());
    } catch (err) {
        if (!(err instanceof api.ApiError) || err.status !== 401 || !d.invalidateToken) throw err;
        d.invalidateToken();
        return fn(await d.getToken());
    }
}

const nothing = (): PerspectiveDiff => ({ additions: [], removals: [] });

/**
 * Single flight with a rerun: a call while a run is out joins it and makes it
 * run once more, so every caller waits for a run that started after its call.
 * A run that fails while a rerun is asked for runs again, and the callers
 * settle from that run.
 */
class Rerun {
    private flight: Promise<void> | null = null;
    private again = false;

    constructor(private readonly run: () => Promise<void>) {}

    start(): Promise<void> {
        if (this.flight) {
            this.again = true;
            return this.flight;
        }
        // The step that finds no rerun asked for also ends the flight, so a
        // call after that step starts a new run instead of joining one that
        // no longer checks `again`.
        const end = () => {
            if (this.flight === flight) this.flight = null;
        };
        const flight = (async () => {
            for (;;) {
                this.again = false;
                try {
                    await this.run();
                } catch (err) {
                    if (this.again) continue;
                    end();
                    throw err;
                }
                if (!this.again) return end();
            }
        })();
        this.flight = flight;
        return flight;
    }

    reset(): void {
        this.flight = null;
        this.again = false;
    }
}

// ---------------------------------------------------------------------------
// Inbound: the single path (see module doc)
// ---------------------------------------------------------------------------

/** The tail of the inbound work: each entry starts once the one before it settled. */
let _inbound: Promise<unknown> = Promise.resolve();

/** Whether `renderRoom` runs: a `/sync` or WebSocket entry applies nothing then (see `receive`). */
let _rendering = false;

/** Runs `work` after every inbound entry queued before it, so two entries never interleave. */
function inOrder<T>(work: () => Promise<T>): Promise<T> {
    const run = _inbound.then(work);
    _inbound = run.catch(() => undefined);
    return run;
}

/** A batch the key it names does not open. */
const UNOPENABLE = Symbol("unopenable");

function isEncryptedBatch(batch: unknown): batch is EncryptedBatch {
    const b = batch as Partial<EncryptedBatch> | null;
    return !!b && typeof b === "object" && typeof b.ciphertext === "string" && typeof b.nonce === "string" &&
        Number.isSafeInteger(b.key_version);
}

function isHashList(list: unknown): list is string[] {
    return Array.isArray(list) && list.every((h) => typeof h === "string");
}

/** Whether an entry carries a batch commit. The server takes nothing else in a room this language made. */
function isBatchCommit(entry: unknown): entry is BatchCommit {
    const e = entry as Partial<BatchCommit> | null;
    return !!e && typeof e === "object" && isEncryptedBatch(e.batch) && isHashList(e.added) && isHashList(e.removed);
}

/**
 * The diff in the batch of entry `sequence`, or null when it is encrypted
 * with a key version this agent does not hold (yet). A batch the key it
 * names does not open (wrong key, malformed content) is logged and
 * `UNOPENABLE`: a key version is fixed by its rotation's commitment, so no
 * later key opens it either, and it costs that entry only.
 */
async function openWireBatch(sequence: number, batch: EncryptedBatch): Promise<PerspectiveDiff | null | typeof UNOPENABLE> {
    const keyRing = deps().getKeyRing();
    if (!keyRing || !keyRing.has(batch.key_version)) return null;
    try {
        return await openBatch(batch, keyRing);
    } catch (err) {
        console.error(
            `[server-link-language] skipping entry ${sequence}: key version ${batch.key_version} does not open it:`,
            err instanceof Error ? err.message : err,
        );
        return UNOPENABLE;
    }
}

/** A link with its wire hash (`wireLinkHash`), so each link is hashed once. */
type Hashed = [LinkExpression, string];

async function withHashes(links: LinkExpression[]): Promise<Hashed[]> {
    const hashes = await Promise.all(links.map(wireLinkHash));
    return links.map((link, i) => [link, hashes[i]]);
}

/** The links of `diff` whose hash `added` (additions) or `removed` (removals) names, each with its hash. */
async function named(
    diff: PerspectiveDiff,
    added: string[],
    removed: string[],
): Promise<{ additions: Hashed[]; removals: Hashed[] }> {
    const add = new Set(added);
    const remove = new Set(removed);
    return {
        additions: (await withHashes(diff.additions)).filter(([, hash]) => add.has(hash)),
        removals: (await withHashes(diff.removals)).filter(([, hash]) => remove.has(hash)),
    };
}

/** Hands `diff` to the executor. The ONLY caller of `emitDiff` (see the module doc). */
function emit(diff: PerspectiveDiff): void {
    if (diff.additions.length > 0 || diff.removals.length > 0) {
        deps().emitDiff(diff); // <-- CRITICAL. Do not remove. Do not bypass.
    }
}

/**
 * Applies one log entry and emits its links: the ONE inbound function.
 *
 * A `/sync` or WebSocket entry is applied only when it is the next after the
 * cursor: one at or below it is applied already, and applying it again could
 * undo a later entry; one further ahead waits for the pull, which brings
 * the entries in between first. A `/render` entry (`fromRender`) is applied
 * when it is past the cursor: the snapshot leaves out entries whose links
 * the room no longer holds, and nothing in them is needed. While a render
 * runs, a WebSocket entry applies nothing: the render reads the links it
 * leaves live when it is at or below `upto`, and the tail after the render
 * brings it when it is above. Applied during the render, it could emit a link
 * that a later entry at or below `upto` removes, and the cursor would pass
 * that removal when the render ends at `upto`.
 *
 * The cursor moves to the entry in the same step, whether its links were
 * emitted, held (no key yet, see `retryHeld`) or skipped (no key ever opens
 * them, or the entry is not a batch commit, logged). It moves after the
 * emit, so an emit that throws leaves the entry to apply again.
 */
function receive(entry: Entry, fromRender: boolean): Promise<void> {
    return inOrder(async () => {
        const at = store.cursorSequence();
        if (fromRender ? entry.sequence <= at : _rendering || entry.sequence !== at + 1) return;
        const commit = isBatchCommit(entry) ? entry : null;
        if (!commit) console.error(`[server-link-language] skipping entry ${entry.sequence}: it is not a batch commit`);
        // The entry names a room key version, opened or not. Status reads it later.
        if (commit) seeRoomKeyVersion(commit.batch.key_version);
        const opened = commit ? await openWireBatch(entry.sequence, commit.batch) : UNOPENABLE;
        const links = opened && opened !== UNOPENABLE ? await named(opened, commit!.added, commit!.removed) : null;
        if (links) {
            emit({ additions: links.additions.map(([link]) => link), removals: links.removals.map(([link]) => link) });
        }
        if (opened === null) store.hold(entry.sequence, commit!.batch.key_version);
        store.setCursor({ sequence: entry.sequence, revision: entry.revision });
    });
}

/**
 * A WebSocket push. An entry further ahead than the next one means pushes
 * were missed (a reconnect window): it starts a pull, which brings them.
 */
export async function receivePush(entry: unknown): Promise<void> {
    if (!api.isEntry(entry)) {
        console.error("[server-link-language] ignoring a pushed diff without a sequence and a revision");
        return;
    }
    seeHead(entry.sequence);
    await receive(entry, false);
    if (entry.sequence > store.cursorSequence()) {
        void catchUp().catch((err) => console.error("[server-link-language] pull after a gap in the pushes failed:", err));
    }
}

// ---------------------------------------------------------------------------
// Held entries: opened once a key arrives
// ---------------------------------------------------------------------------

/** The hashes of `hashes` the room does not hold, asked in calls of at most `MAX_MISSING_HASHES`, and the room's sequence of each answer. */
async function absentHashes(hashes: string[]): Promise<{ absent: Set<string>; sequences: number[] }> {
    const { config } = deps();
    const absent = new Set<string>();
    const sequences: number[] = [];
    for (let i = 0; i < hashes.length; i += api.MAX_MISSING_HASHES) {
        const chunk = hashes.slice(i, i + api.MAX_MISSING_HASHES);
        const res = await withToken((token) => api.fetchMissing(config, token, chunk));
        for (const hash of res.missing) absent.add(hash);
        sequences.push(res.sequence);
    }
    return { absent, sequences };
}

/**
 * Reads again every held entry the key ring now opens, a `/sync` page at a
 * time from the lowest, and emits what it still decides: its additions the
 * room still holds and its removals the room still lacks. The entries after
 * it were applied meanwhile, so the room's present state is what the
 * executor must end up with; an addition a later entry removed is not
 * emitted, nor a removal a later entry undid. An entry no key will open, or
 * one the log no longer has, is released without links.
 *
 * Only the pull calls it, after its tail, so one run at a time reads the
 * held entries, and no data reset (`resetCursor`, also the pull's) runs
 * while it does: a held entry it read is the one it releases.
 */
async function retryHeld(): Promise<void> {
    const { config } = deps();
    const ring = deps().getKeyRing();
    if (!ring) return;
    let pending = store.heldEntries().filter((h) => ring.has(h.keyVersion)).map((h) => h.sequence);
    while (pending.length > 0) {
        const since = pending[0] - 1;
        const page = await withToken((token) => api.fetchSync(config, token, since));
        const last = page.entries.length > 0 ? page.entries[page.entries.length - 1].sequence : Infinity;
        const wanted = new Set(pending.filter((s) => s <= last));
        pending = pending.filter((s) => s > last);

        const opened: Array<[number, { additions: Hashed[]; removals: Hashed[] }]> = [];
        const gone = new Set(wanted);
        for (const entry of page.entries) {
            if (!wanted.has(entry.sequence)) continue;
            const diff = isBatchCommit(entry) ? await openWireBatch(entry.sequence, entry.batch) : UNOPENABLE;
            if (diff === null) {
                gone.delete(entry.sequence); // Still no key: it stays held.
            } else if (diff !== UNOPENABLE) {
                gone.delete(entry.sequence);
                opened.push([entry.sequence, await named(diff, entry.added, entry.removed)]);
            }
        }
        const hashes = new Set<string>();
        for (const [, links] of opened) {
            for (const [, hash] of links.additions) hashes.add(hash);
            for (const [, hash] of links.removals) hashes.add(hash);
        }
        const { absent, sequences } = await absentHashes([...hashes]);

        // No await from here on: an entry is released in the same step as its
        // links are emitted. An entry applied after an answer's sequence may
        // have changed a link the answer decides: the entries stay held for
        // the next retry.
        if (sequences.some((sequence) => sequence < store.cursorSequence())) return;
        const diff = nothing();
        const released = [...gone];
        for (const [sequence, links] of opened) {
            for (const [link, hash] of links.additions) if (!absent.has(hash)) diff.additions.push(link);
            for (const [link, hash] of links.removals) if (absent.has(hash)) diff.removals.push(link);
            released.push(sequence);
        }
        if (diff.additions.length + diff.removals.length > 0) {
            console.info(
                `[server-link-language] opened ${opened.length} held entr(ies): ` +
                `${diff.additions.length} addition(s), ${diff.removals.length} removal(s) still in effect`,
            );
        }
        emit(diff);
        for (const sequence of released) store.release(sequence);
    }
}

/** Whether inbound entries wait for a key this agent does not hold yet. */
function hasHeldEntries(): boolean {
    return store.heldEntries().length > 0;
}

// ---------------------------------------------------------------------------
// Outbound: commit
// ---------------------------------------------------------------------------

/** The longest `commit` waits for the server's rate limit: well under the host's 60 s call deadline. */
const MAX_RATE_LIMIT_WAIT_MS = 30_000;

/**
 * The language's perspective-commit: one POST of one sealed batch
 * (`sealBatch`) per diff the executor commits.
 * A POST the server rate-limits (429) is sent once more after the wait the
 * server asks for (at most `MAX_RATE_LIMIT_WAIT_MS`).
 * A POST the server does not accept rejects, and the executor keeps the diff
 * in its pending-diffs queue (its database: retried with backoff, oldest
 * first, across restarts), so the language keeps no outbox of its own. The
 * executor batches bursts before they get here, up to about 3 MB of links
 * per commit.
 *
 * Nothing is written locally, nothing is emitted back and the cursor does not
 * move: the room's log is the order. The pull (or a push) applies our entry
 * like any other, after the entries the server put before it, which the pull
 * may apply while the POST is out; the executor already holds our links, so
 * reading them back changes nothing.
 */
export async function commit(diff: PerspectiveDiff): Promise<void> {
    const { config } = deps();
    console.debug(
        `[server-link-language] POST /commit: ${diff.additions.length} adds, ` +
        `${diff.removals.length} removes → room=${config.roomId}`,
    );
    const keyRing = deps().getKeyRing();
    const version = keyRing ? latestKeyVersion(keyRing) : 0;
    const key = keyRing?.get(version);
    // There is no plaintext mode: a diff without a key does not leave. The
    // executor keeps it, so status can say the commit is waiting for a key.
    if (!key) {
        noteKeylessCommit();
        throw new Error("commit: no room key to encrypt with yet");
    }
    clearKeylessCommit();
    seeRoomKeyVersion(version);
    const sealed = await sealBatch(diff, key, version);
    const post = () => withToken((token) => api.commitDiff(config, token, sealed));
    await post().catch(async (err) => {
        // A rate limit is the server's, not this diff's: wait as it asks and
        // send once more. A rejection here would make the executor's queue
        // send the next diff and park this one as one the server refuses.
        if (!(err instanceof api.ApiError) || err.retryAfterSec === undefined) throw err;
        const waitMs = Math.min(err.retryAfterSec * 1000, MAX_RATE_LIMIT_WAIT_MS);
        await new Promise((resolve) => setTimeout(resolve, waitMs));
        return post();
    });
    emitSyncStateSafe("Synced");
}

/**
 * `deps()` can throw once the language has been torn down (resetAdapters
 * clears the module state), and a throwing `emitSyncState` (e.g. because
 * getRuntime() no longer exists) would turn a finished commit or sync into a
 * failure. Route every sync-state emission through this so an emit failure
 * during teardown stays local.
 */
function emitSyncStateSafe(state: string): void {
    try {
        _deps?.emitSyncState?.(state);
    } catch (err) {
        console.error("[server-link-language] emitSyncState failed (likely post-teardown):", err);
    }
}

// ---------------------------------------------------------------------------
// The pull: a fresh member's render, then the log from the cursor
// ---------------------------------------------------------------------------

/**
 * A fresh member's snapshot: the `/render` pages pinned at the room's head
 * (`upto`), each entry applied through `receive`. Each entry moves the cursor,
 * so a pull cut off after the first entry resumes as a member with a cursor
 * does, from `/sync`: the log after the cursor brings every later add and
 * remove. After the last page the cursor is `upto` and the room's revision
 * there.
 */
async function renderRoom(): Promise<void> {
    const { config } = deps();
    let after = 0;
    let upto: number | null = null;
    let pages = 0;
    _rendering = true;
    try {
        for (;;) {
            const from = after;
            const pinned: number | null = upto;
            const page: RenderResponse = await withToken((token) => api.fetchRender(config, token, from, pinned));
            pages++;
            upto = page.upto;
            seeHead(page.upto);
            for (const entry of page.entries) await receive(entry, true);
            if (page.next === null) {
                const end = { sequence: page.upto, revision: page.revision };
                await inOrder(async () => {
                    if (store.cursorSequence() <= end.sequence) store.setCursor(end);
                });
                break;
            }
            after = page.next;
        }
    } finally {
        _rendering = false;
    }
    console.info(`[server-link-language] render: snapshot at sequence ${upto} loaded in ${pages} page(s)`);
}

/**
 * The log after the cursor, a page at a time. False when the room's head is
 * below the `since` of the request: the server lost entries this member
 * applied (a data reset), and no `/sync` from the cursor brings the room. A
 * push may move the cursor past that head while the request is out; that is
 * no loss.
 */
async function tail(): Promise<boolean> {
    const { config } = deps();
    let since = store.cursorSequence();
    for (;;) {
        const from = since;
        const res = await withToken((token) => api.fetchSync(config, token, from));
        if (res.sequence < from) {
            // The server lost entries: its head is lower now.
            _roomHead = res.sequence;
            return false;
        }
        seeHead(res.sequence);
        console.debug(
            `[server-link-language] pull: since=${from}, ${res.entries.length} entr(ies), head=${res.sequence}` +
            (res.next !== null ? `, next=${res.next}` : ""),
        );
        for (const entry of res.entries) await receive(entry, false);
        if (res.next === null) return true;
        since = res.next;
    }
}

/**
 * One pull: a render when there is no cursor, then the log from the cursor.
 * A room whose head is below the cursor gets the cursor, the held entries
 * and the room key versions those entries named dropped, and one render
 * again. The render names the versions the rebuilt room still has. While
 * entries are held it re-reads the key ring, then
 * retries them against whatever ring it has. It keeps none of the links it
 * emits: a first pull of a large room passes each page's links on and lets
 * them go.
 */
async function pull(): Promise<void> {
    for (let attempt = 0; ; attempt++) {
        if (!store.getCursor()) await renderRoom();
        if (await tail()) break;
        if (attempt > 0) throw new Error("the room's head stays below the cursor after a new render");
        console.warn(
            `[server-link-language] the room's head is below this member's cursor ${store.cursorSequence()}: ` +
            "the server lost entries; rendering the room again",
        );
        await inOrder(async () => {
            store.resetCursor();
            // The entries that named the version are gone. The render names the versions the rebuilt room still has.
            _roomKeyVersion = null;
        });
    }

    const { refreshKeyRing } = deps();
    if (refreshKeyRing && hasHeldEntries()) {
        try {
            await refreshKeyRing();
        } catch (err) {
            console.error("[server-link-language] key ring refresh failed:", err);
        }
    }
    await retryHeld();
    _lastPullAt = Date.now();
    emitSyncStateSafe("Synced");
}

/**
 * The highest room head the server named (a `/sync` or `/render` answer, or a push); null
 * before the first. Lowered only when a `/sync` answer shows the server lost entries.
 */
let _roomHead: number | null = null;

/** A head the server named. An answer sent before a push names an older head: it never lowers the head. */
function seeHead(sequence: number): void {
    _roomHead = Math.max(_roomHead ?? 0, sequence);
}
/** When the last pull ended without an error, Unix ms; null before the first. */
let _lastPullAt: number | null = null;

/**
 * Highest room key version an applied entry or a sealed commit named.
 * Null until then, and after a reset drops the entries that named it: a
 * version this module has not seen is not a lack.
 */
let _roomKeyVersion: number | null = null;

/** A commit was refused because the ring had no key, until the ring holds one a commit can seal with. */
let _commitNeedsKey = false;

/** The public commit path refused a diff before `commit`, because the ring is not ready. */
export function noteKeylessCommit(): void {
    _commitNeedsKey = true;
}

/** The ring now holds a key a commit can seal with. */
export function clearKeylessCommit(): void {
    _commitNeedsKey = false;
}

function seeRoomKeyVersion(version: number): void {
    if (Number.isSafeInteger(version) && version > (_roomKeyVersion ?? 0)) _roomKeyVersion = version;
}

function currentRing(): KeyRing | null {
    return _deps ? _deps.getKeyRing() : null;
}

/** Whether `ring` holds a key `commit` can seal with (`latestKeyVersion`). */
function ringHasUsableKey(ring: KeyRing | null): boolean {
    if (!ring) return false;
    const version = latestKeyVersion(ring);
    return version > 0 && ring.has(version);
}

/**
 * 1 when this module knows a key is missing: an entry is held for one, the ring
 * has no version of the newest room key it has seen, or a commit is waiting
 * because the ring has no key. 0 when none of those is true. A null ring alone
 * is not a wait, and a room key version not yet seen is not a lack.
 */
function waitingForKey(): number {
    if (store.heldEntries().length > 0) return 1;
    const ring = currentRing();
    if (_roomKeyVersion !== null && !ring?.has(_roomKeyVersion)) return 1;
    if (_commitNeedsKey && !ringHasUsableKey(ring)) return 1;
    return 0;
}

/**
 * The figures of `perspectiveSyncStatus()` this module knows, from memory and the
 * language's storage: the cursor, the room's head, the held entries, whether it
 * waits for a room key, and the last pull. A value it does not know yet is left out.
 */
export function syncStatus(): Record<string, number> {
    const status: Record<string, number> = {
        cursor: store.cursorSequence(),
        heldEntries: store.heldEntries().length,
        waitingForKey: waitingForKey(),
    };
    if (_roomHead !== null) status.roomHead = _roomHead;
    if (_lastPullAt !== null) status.lastPullAt = _lastPullAt;
    return status;
}

const _pull = new Rerun(pull);

/**
 * Brings the executor up to the room: the pull, one at a time. Called by
 * init, every sync(), the WebSocket's open and reconnect, a key grant and a
 * gap in the pushes. Idempotent: an entry is applied only after the cursor,
 * so a pull after the WebSocket delivered everything gets an empty page.
 */
export function catchUp(): Promise<void> {
    return _pull.start();
}

/** perspective-sync.sync() (see index.ts). On a failed pull, reports the
 * perspective not synced and rejects with the pull's error: the executor's
 * sync loop records it (`perspective.status` `sync.lastError`) and backs off. Resolves to an empty diff:
 * the executor discards what sync() returns, and every link went out through
 * `emit`. */
export async function performSync(): Promise<PerspectiveDiff> {
    try {
        await catchUp();
    } catch (err) {
        console.error("[server-link-language] sync failed:", err);
        // Must be a valid PerspectiveState variant on the executor side.
        emitSyncStateSafe("LinkLanguageInstalledButNotSynced");
        throw err;
    } finally {
        // Grant historical keys to members who joined while the WebSocket
        // was down. Without this, key grants depend entirely on the WS
        // `peer-joined` and `key-needed` events, which never fire if the WebSocket can't
        // connect (CI, firewalls, transient outages). It runs whether the
        // pull succeeded or not: a pull that fails here does not stop a
        // joiner from getting its keys.
        if (_deps?.onPostSync) {
            void _deps.onPostSync().catch((err) => {
                console.error("[server-link-language] post-sync callback failed:", err);
            });
        }
    }
    return nothing();
}

/** Test-only: clear the inbound queue and the pull's single flight, so one test's state does not leak into the next. */
export function _resetSyncStateForTests(): void {
    _inbound = Promise.resolve();
    _rendering = false;
    _pull.reset();
    _roomHead = null;
    _lastPullAt = null;
    _roomKeyVersion = null;
    _commitNeedsKey = false;
}

// ---------------------------------------------------------------------------
// What the room holds: revision, render, missing
// ---------------------------------------------------------------------------

/** perspective-sync.currentRevision(): the room's revision at the cursor; "" before the first render. */
export function currentRevision(): string {
    return store.getCursor()?.revision ?? "";
}

/**
 * perspective-sync.render(): always null (unknown). The language holds no
 * link; the executor asks `missing()` instead.
 */
export function render(): null {
    return null;
}

/** The hashes a link may have on the wire: an empty predicate is sent either missing or `""`. */
function hashForms(link: LinkExpression): Promise<string[]> {
    if (link.data.predicate) return Promise.all([wireLinkHash(link)]);
    return Promise.all([
        wireLinkHash({ ...link, data: { ...link.data, predicate: undefined } }),
        wireLinkHash({ ...link, data: { ...link.data, predicate: "" } }),
    ]);
}

/**
 * perspective-sync.missing(): the links of `links` the room does not hold,
 * from `POST /missing`. Null (unknown) when the answer is not of the state
 * the executor holds: before the first render, while entries are held (one
 * may remove a link the executor still has), or when the room's head is not
 * the cursor (an entry not applied yet may remove one). The executor's
 * fallback sync pushes every link this returns, so it must never name a
 * link the room removed.
 *
 * A link matches with its predicate either missing or `""`: the executor
 * stores an empty predicate as none, and a member may have sent either.
 */
export async function missing(links: LinkExpression[]): Promise<LinkExpression[] | null> {
    if (!store.getCursor() || hasHeldEntries()) return null;
    const forms = await Promise.all(links.map(hashForms));
    const { absent, sequences } = await absentHashes([...new Set(forms.flat())]);
    const at = store.cursorSequence();
    if (sequences.some((sequence) => sequence !== at) || hasHeldEntries()) return null;
    return links.filter((_, i) => forms[i].every((hash) => absent.has(hash)));
}
