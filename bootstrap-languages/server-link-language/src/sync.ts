/**
 * Sync logic — HTTP commit/catch-up + the single shared application path
 * for every inbound diff, however it arrived.
 *
 * ## THE CRITICAL RULE
 *
 * The AD4M executor discards the return value of `perspectiveSyncSync()`.
 * The *only* way an inbound link becomes queryable is `emitPerspectiveDiff`.
 * Every inbound batch — HTTP catch-up entries, WebSocket `"diff"` pushes and
 * the startup `/render` snapshot alike — is opened and then settled by
 * `openedOrHeld`, and every change to the store from them goes through
 * `applyAndEmit`, the only function in this module that calls
 * `deps().emitDiff`. It emits exactly what changed in the store, so a link is
 * emitted once however often it arrives.
 *
 * Opening a batch is async (decompression), so inbound work runs one item at
 * a time, in arrival order (`inOrder`): each item opens its batch, then checks
 * the cursor and applies in one synchronous step.
 *
 * A batch this agent holds no key for is never dropped: its links are kept
 * under `held/` (the batch under `held-batch/`) and opened by `retryHeld` once
 * a key opens it. So the sequence cursor may move past it. Do not add a second
 * inbound-diff path.
 */

import * as store from "./store.js";
import * as api from "./api.js";
import type { RoomConfig } from "./adapters.js";
import type { BatchCommit, EncryptedBatch, LinkExpression, PerspectiveDiff, RenderResponse } from "./types.js";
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
    /** MUST be called for every inbound diff — see module doc above. */
    emitDiff: (diff: PerspectiveDiff) => void;
    emitSyncState?: (state: string) => void;
    /** Returns the current key ring, or null while this agent holds no room key. */
    getKeyRing: () => KeyRing | null;
    /** Re-reads the key ring from the server. Catch-up calls it while links
     *  wait for a key, then retries them (`retryHeld`) whatever it found. */
    refreshKeyRing?: () => Promise<void>;
    /** Called after every sync cycle, whether its catch-up succeeded or not.
     *  A member holding keys uses it to grant them to members lacking them —
     *  the periodic HTTP sync is the fallback discovery path when onPeerJoined
     *  never fires, and a catch-up that fails (a page that does not load)
     *  must not stop the grants a joiner waits for. */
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

// ---------------------------------------------------------------------------
// Inbound — the single path (see module doc)
// ---------------------------------------------------------------------------

/** The tail of the inbound work: each item starts once the one before it settled. */
let _inbound: Promise<unknown> = Promise.resolve();

/** Runs `work` after every inbound item queued before it, so two items never interleave. */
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

/** Whether an inbound entry is a batch commit. The server takes nothing else in a room this language made. */
function isBatchCommit(entry: unknown): entry is BatchCommit {
    const e = entry as Partial<BatchCommit> | null;
    return !!e && typeof e === "object" && isEncryptedBatch(e.batch) && isHashList(e.added) && isHashList(e.removed);
}

/**
 * The diff batch `sequence` carries, or null when it is encrypted with a key
 * version this agent does not hold (yet). A batch the key it names does not
 * open (wrong key, malformed content) is logged and `UNOPENABLE`: a key
 * version is fixed by its rotation's commitment, so no later key opens it
 * either, and it costs that batch, not the catch-up page or the held links
 * around it.
 */
async function openWireBatch(sequence: number, batch: EncryptedBatch): Promise<PerspectiveDiff | null | typeof UNOPENABLE> {
    const keyRing = deps().getKeyRing();
    if (!keyRing || !keyRing.has(batch.key_version)) return null;
    try {
        return await openBatch(batch, keyRing);
    } catch (err) {
        console.error(
            `[server-link-language] skipping batch ${sequence}: key version ${batch.key_version} does not open it:`,
            err instanceof Error ? err.message : err,
        );
        return UNOPENABLE;
    }
}

/** The links of `diff` whose hash `added` (additions) or `removed` (removals) names. */
function named(diff: PerspectiveDiff, added: string[], removed: string[]): PerspectiveDiff {
    const add = new Set(added);
    const remove = new Set(removed);
    return {
        additions: diff.additions.filter((link) => add.has(wireLinkHash(link))),
        removals: diff.removals.filter((link) => remove.has(wireLinkHash(link))),
    };
}

/**
 * Settles batch `sequence` once `openWireBatch` came back with `opened`: the
 * links its hash lists name, or nothing when they are held (no key yet) or no
 * key opens them. Either way the newest op on a link wins: holding replaces
 * an older held op on it, and opening drops it.
 */
function openedOrHeld(
    sequence: number,
    batch: EncryptedBatch,
    added: string[],
    removed: string[],
    opened: PerspectiveDiff | null | typeof UNOPENABLE,
): PerspectiveDiff {
    if (opened === UNOPENABLE) return nothing();
    if (!opened) {
        store.holdBatch(sequence, batch);
        for (const hash of added) store.holdLink(hash, "add", sequence);
        for (const hash of removed) store.holdLink(hash, "remove", sequence);
        return nothing();
    }
    const diff = named(opened, added, removed);
    for (const link of [...diff.additions, ...diff.removals]) store.releaseHeld(wireLinkHash(link));
    return diff;
}

/**
 * Applies `diff` to the store and emits what it changed: additions not yet
 * stored, removals of stored links. The ONLY caller of `emitDiff` (see the
 * module doc). Returns the emitted diff.
 */
function applyAndEmit(diff: PerspectiveDiff): PerspectiveDiff {
    const added = new Map<string, LinkExpression>();
    const removals: LinkExpression[] = [];
    for (const link of diff.additions) {
        if (!store.hasLink(link)) {
            store.putLink(link);
            added.set(store.hashLink(link), link);
        }
    }
    for (const link of diff.removals) {
        if (!store.hasLink(link)) continue;
        store.removeLink(link);
        // Added and removed in one diff: the executor never needs to see it.
        if (!added.delete(store.hashLink(link))) removals.push(link);
    }
    const emitted = { additions: [...added.values()], removals };
    if (emitted.additions.length > 0 || emitted.removals.length > 0) {
        deps().emitDiff(emitted); // <-- CRITICAL. Do not remove. Do not bypass.
    }
    return emitted;
}

/** One inbound diff (a catch-up entry or a WebSocket push) at `sequence`.
 *  Returns what it changed, which is what was emitted.
 *
 *  While a render is stored it applies nothing and leaves the cursor: catch-up
 *  does not tail then, so only a WebSocket push gets here, and the render
 *  brings its links anyway. A push before the first page is inside the
 *  snapshot; one after it is after `upto`, in the tail that follows the last
 *  page. Applying it early would let a lost later push leave a link the
 *  snapshot no longer has.
 *
 *  An entry that is not a batch commit is skipped with a log line; it still
 *  moves the cursor, as a batch no key opens does. */
export function applyInboundCommit(entry: unknown, sequence: number, revision: string): Promise<PerspectiveDiff> {
    return inOrder(async () => {
        // A push at or below the cursor is already applied, and applying it again
        // could undo a later diff (re-add a link a later diff removed).
        const done = () => !!store.getRenderProgress() || sequence <= store.getSequence();
        if (done()) return nothing();
        const commit = isBatchCommit(entry) ? entry : null;
        if (!commit) console.error(`[server-link-language] skipping diff ${sequence}: it is not a batch commit`);
        const opened = commit ? await openWireBatch(sequence, commit.batch) : UNOPENABLE;
        // Our own commit can move the cursor while the batch opens.
        if (done()) return nothing();
        const emitted = commit
            ? applyAndEmit(openedOrHeld(sequence, commit.batch, commit.added, commit.removed, opened))
            : nothing();
        // Only the next diff moves the cursor: a push further ahead leaves the
        // diffs in between to the tail, which re-applies this one too.
        if (sequence === store.getSequence() + 1) {
            if (revision) store.setRevision(revision);
            store.setSequence(sequence);
        }
        return emitted;
    });
}

/** Whether inbound links wait for a key this agent does not hold yet. */
export function hasHeldLinks(): boolean {
    return store.heldLinks().length > 0;
}

/**
 * Opens every held batch the current key ring opens, applies and emits the
 * held ops on its links. Drops a kept batch no held link names any more (a
 * newer op replaced them). Call it whenever the key ring is loaded; catch-up
 * calls it every cycle.
 */
export function retryHeld(): Promise<PerspectiveDiff> {
    return inOrder(async () => {
        const bySequence = new Map<number, store.HeldLink[]>();
        for (const held of store.heldLinks()) {
            const links = bySequence.get(held.batch);
            if (links) links.push(held);
            else bySequence.set(held.batch, [held]);
        }
        for (const sequence of store.heldBatchSequences()) {
            if (!bySequence.has(sequence)) store.releaseHeldBatch(sequence);
        }
        if (!deps().getKeyRing()) return nothing();
        const opens: Array<[number, store.HeldLink[], PerspectiveDiff | typeof UNOPENABLE]> = [];
        for (const [sequence, held] of bySequence) {
            const batch = store.heldBatch(sequence);
            const opened = batch ? await openWireBatch(sequence, batch) : UNOPENABLE;
            if (opened) opens.push([sequence, held, opened]);
        }
        // No await from here on: a held record is released in the same step as
        // its op is applied, so the host never persists one without the other.
        // A commit while the batches opened can have released a held op (see
        // `commit`): only the ops still held are applied.
        const stillHeld = new Map(store.heldLinks().map((h) => [h.id, h]));
        const additions: LinkExpression[] = [];
        const removals: LinkExpression[] = [];
        for (const [sequence, captured, opened] of opens) {
            const held = captured.filter((h) => stillHeld.get(h.id)?.batch === sequence);
            // Opened, or never will be: either way its links no longer wait for a key.
            const diff = opened === UNOPENABLE
                ? nothing()
                : named(
                    opened,
                    held.filter((h) => h.op === "add").map((h) => h.id),
                    held.filter((h) => h.op === "remove").map((h) => h.id),
                );
            for (const h of held) store.releaseHeld(h.id);
            store.releaseHeldBatch(sequence);
            additions.push(...diff.additions);
            removals.push(...diff.removals);
        }
        if (additions.length + removals.length > 0) {
            console.info(
                `[server-link-language] opened ${additions.length + removals.length} held link(s) with the key ring`,
            );
        }
        return applyAndEmit({ additions, removals });
    });
}

// ---------------------------------------------------------------------------
// Outbound — commit
// ---------------------------------------------------------------------------

/**
 * The language's perspective-commit: one POST of one sealed batch
 * (`sealBatch`) per diff the executor commits.
 * A failed POST rejects, and the executor keeps the diff in its pending-diffs
 * queue (its database: retried with backoff, oldest first, across restarts),
 * so the language keeps no outbox of its own. The executor batches bursts
 * before they get here, up to about 3 MB of links per commit.
 *
 * The store changes only after the server accepted the diff, so a failed
 * POST leaves no local-only links. Nothing is emitted back: the executor
 * committed these links and already holds them. When the server put the
 * commit right after our cursor, the cursor moves past it so catch-up does
 * not fetch our own links back (otherwise another agent's diff is between).
 * An accepted commit also drops the held ops of older batches on its links,
 * so `retryHeld` cannot undo it later. A resend the server already holds
 * changes nothing, and its answer names no sequence: the cursor and the held
 * ops stay.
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
    // There is no plaintext mode: a diff without a key does not leave.
    if (!key) throw new Error("commit: no room key to encrypt with yet");
    const sealed = await sealBatch(diff, key, version);
    const res = await withToken((token) => api.commitDiff(config, token, sealed));
    store.applyDiff(diff);
    if (typeof res.sequence === "number") {
        const ours = new Set([...sealed.added, ...sealed.removed]);
        for (const h of store.heldLinks()) {
            if (ours.has(h.id) && h.batch < res.sequence) store.releaseHeld(h.id);
        }
        if (res.sequence === store.getSequence() + 1) {
            store.setSequence(res.sequence);
            if (res.revision) store.setRevision(res.revision);
        }
    }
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
// Cold-start bootstrap — full snapshot instead of replaying every diff
// ---------------------------------------------------------------------------

/** The wait before the first retry of a failed render; it doubles per failure. */
export const RENDER_RETRY_BASE_MS = 10_000;
/** The longest wait between render attempts. */
const RENDER_RETRY_MAX_MS = 5 * 60 * 1000;

/** `Date.now()` before which catch-up does not retry the render. */
let _renderDueAt = 0;
let _renderRetryDelay = RENDER_RETRY_BASE_MS;
/** The render in flight (its pages, then the tail from `upto`), from `init`
 *  or a retry: there is never a second one. */
let _rendering: Promise<void> | null = null;
/** Whether this instance already compared its store with the room (`healIfShort`). */
let _mirrorChecked = false;

/** Test-only: clear the render state and the inbound queue, so one test's failed render does not leak into the next. */
export function _resetRenderStateForTests(): void {
    _inbound = Promise.resolve();
    _renderDueAt = 0;
    _renderRetryDelay = RENDER_RETRY_BASE_MS;
    _rendering = null;
    _mirrorChecked = false;
}

/**
 * Stores a render for a fresh member: one whose cursor is 0 and that has no
 * render stored. A stored render (a first render cut off by a failure or a
 * restart) is kept and resumed. A member whose cursor is above 0 does not
 * render here: the server keeps the whole diff log, so `/sync` from its cursor
 * brings every change (only a store that does not hash to the room's
 * revision renders again, `healIfShort`). The stored progress is the "render needed" state:
 * until the last page clears it, catch-up does not tail `/sync` and retries
 * the render with backoff (`retryRenderIfDue`). `init` calls it before its
 * startup sequence, so a render that never ran (authentication failed
 * first) is run by catch-up too.
 */
export function needRender(): void {
    if (_rendering || store.getRenderProgress() || store.getSequence() > 0) return;
    store.clearHeld();
    store.setRenderProgress({ upto: null, next: null, page: 0 });
}

/** The render, one at a time: `bootstrap` and `retryRenderIfDue` share it. */
function startRender(): Promise<void> {
    if (!_rendering) {
        const p = runRender().finally(() => {
            if (_rendering === p) _rendering = null;
        });
        _rendering = p;
    }
    return _rendering;
}

/**
 * The stored render's remaining pages, then the tail from `upto`. A failed
 * page keeps its progress and sets the backoff, which doubles per failure up
 * to `RENDER_RETRY_MAX_MS`; the last page resets it.
 */
async function runRender(): Promise<void> {
    try {
        await renderPages();
    } catch (err) {
        _renderDueAt = Date.now() + _renderRetryDelay;
        _renderRetryDelay = Math.min(_renderRetryDelay * 2, RENDER_RETRY_MAX_MS);
        throw err;
    }
    _renderDueAt = 0;
    _renderRetryDelay = RENDER_RETRY_BASE_MS;
    await catchUp();
}

/**
 * While a render is stored and its backoff has elapsed, resumes it in the
 * background and returns: catch-up does not wait for it. Its own tail
 * brings the diffs after its `upto`.
 */
function retryRenderIfDue(): void {
    if (_rendering || !store.getRenderProgress() || Date.now() < _renderDueAt) return;
    console.debug("[server-link-language] resuming the room render at its stored cursor");
    startRender().then(
        () => console.debug("[server-link-language] room render finished on retry"),
        (err) => console.error(
            "[server-link-language] room render retry, or the catch-up after it, failed; " +
            "catch-up resumes the render after a backoff:",
            err,
        ),
    );
}

/** Test-only: await the render in flight, if any, ignoring its failure. */
export async function _awaitRenderRetryForTests(): Promise<void> {
    await _rendering?.catch(() => undefined);
}

/**
 * Brings the store up to the room's state on startup. A member with a cursor
 * above 0 catches up from it. A fresh member loads a paged `/render`
 * snapshot pinned at `upto`, then the diff log after `upto` (`catchUp`).
 * Each page is applied and emitted as its own diff, and the cursor is stored
 * after it, so a restart (or a retry) resumes at the next page. The snapshot
 * is the room's state at `upto` and the log after it carries every later add
 * and remove, so a fresh store needs nothing removed: what it holds besides
 * the pages are its own commits, which are on the server and in the snapshot
 * or the tail. Snapshot links no key opens yet are held.
 *
 * Single-flight: a call while a render is out joins it. A failed page keeps
 * its progress, and catch-up resumes it with backoff (`retryRenderIfDue`)
 * until the last page.
 */
export async function bootstrap(): Promise<void> {
    needRender();
    if (!store.getRenderProgress()) {
        await catchUp();
        return;
    }
    await startRender();
}

/**
 * The stored render's pages, from its cursor. The server sizes each page
 * (about 1 MB); a page carries batches, each with the hashes of its links
 * the room still holds at `upto`.
 */
async function renderPages(): Promise<void> {
    const { config } = deps();
    const stored = store.getRenderProgress();
    if (!stored) return;
    let progress: store.RenderProgress = stored;
    let upto = progress.upto;
    for (;;) {
        const next = progress.next;
        const page: RenderResponse = await withToken((token) => api.fetchRender(config, token, next));
        upto ??= page.upto;

        await inOrder(async () => {
            const additions: LinkExpression[] = [];
            for (const entry of page.batches) {
                const { sequence, batch, hashes } = entry;
                if (!isEncryptedBatch(batch) || !isHashList(hashes)) {
                    console.error(`[server-link-language] render: skipping batch ${sequence}: it is malformed`);
                    continue;
                }
                const opened = await openWireBatch(sequence, batch);
                additions.push(...openedOrHeld(sequence, batch, hashes, [], opened).additions);
            }
            applyAndEmit({ additions, removals: [] });
        });
        progress = { upto, next: page.next, page: progress.page + 1 };
        store.setRenderProgress(progress);
        if (page.next === null) break;
    }

    const held = store.heldLinks().length;
    if (held > 0) {
        console.warn(
            `[server-link-language] bootstrap: ${held} link(s) wait for a room key this agent ` +
            "does not hold yet; they are applied once it does",
        );
    }
    console.info(
        `[server-link-language] bootstrap: snapshot at sequence ${upto} loaded in ${progress.page} page(s)`,
    );
    store.setSequence(upto ?? 0);
    store.clearRender();
}

// ---------------------------------------------------------------------------
// HTTP catch-up (used both by sync() and by ws-client's onOpen/reconnect hook)
// ---------------------------------------------------------------------------

/**
 * Fetches everything since our last known sequence and applies it, a page
 * at a time. Idempotent by construction: `since` only advances after a diff
 * is applied (or held), so a WebSocket that already delivered everything
 * live simply gets back an empty `diffs[]` here — there's no separate
 * "skip because WS is connected" branch to get wrong. While links are held
 * for a key, it re-reads the key ring; it then retries the held links
 * against whatever ring it has. Returns what it emitted.
 *
 * While a paged render is stored (`bootstrap`, or `healIfShort`), it does
 * not tail: the render's snapshot replaces the log up to its `upto`. It
 * resumes the render instead, once its
 * backoff has elapsed, without waiting for it (`retryRenderIfDue`); the
 * render's last page is followed by the tail from its `upto`.
 */
export async function catchUp(): Promise<PerspectiveDiff> {
    const { config } = deps();

    const emitted: PerspectiveDiff = { additions: [], removals: [] };
    const collect = (diff: PerspectiveDiff) => {
        emitted.additions.push(...diff.additions);
        emitted.removals.push(...diff.removals);
    };
    let since = store.getSequence();
    /** The room's head from the last `/sync` page; -1 when catch-up did not tail. */
    let head = -1;
    while (!store.getRenderProgress()) {
        const from = since;
        const res = await withToken((token) => api.fetchSync(config, token, from));
        console.debug(
            `[server-link-language] catchUp: since=${since}, received ${res.diffs.length} diff(s), ` +
            `revision=${res.revision}, sequence=${res.sequence}` + (res.next !== null ? `, next=${res.next}` : ""),
        );
        // The room's revision belongs to its latest sequence: only the last page sets it.
        const last = res.next === null;
        for (const entry of res.diffs) {
            collect(await applyInboundCommit(entry, entry.sequence, last ? res.revision : ""));
        }
        if (res.diffs.length === 0 && res.revision) {
            store.setRevision(res.revision);
            store.setSequence(res.sequence);
        }
        if (res.next === null) {
            head = res.sequence;
            break;
        }
        since = res.next;
    }

    const { refreshKeyRing } = deps();
    if (refreshKeyRing && hasHeldLinks()) {
        try {
            await refreshKeyRing();
        } catch (err) {
            console.error("[server-link-language] key ring refresh failed:", err);
        }
    }
    collect(await retryHeld());
    // At the room's head the stored revision is the room's at the cursor.
    if (head === store.getSequence()) healIfShort(head);
    if (store.getRenderProgress()) {
        // Like the key ring above: until the render's last page, every
        // catch-up resumes it, gated by its backoff.
        retryRenderIfDue();
        emitSyncStateSafe("LinkLanguageInstalledButNotSynced");
        return emitted;
    }

    emitSyncStateSafe("Synced");
    return emitted;
}

/** perspective-sync.sync() (see index.ts). Never throws — sync failures
 * are logged and reported via emitSyncState so a flaky server can't crash
 * the runtime's polling loop. */
export async function performSync(): Promise<PerspectiveDiff> {
    try {
        return await catchUp();
    } catch (err) {
        console.error("[server-link-language] sync failed:", err);
        // See index.ts comment on the same value — must be a valid
        // PerspectiveState variant on the executor side.
        // Route through emitSyncStateSafe to honour performSync's
        // "never throws" contract even if the runtime torn down between
        // catchUp() rejecting and this emit landing.
        emitSyncStateSafe("LinkLanguageInstalledButNotSynced");
        return nothing();
    } finally {
        // Grant historical keys to members who joined while the WebSocket
        // was down. Without this, key grants depend entirely on the WS
        // `peer-joined` and `key-needed` events, which never fire if the WebSocket can't
        // connect (CI, firewalls, transient outages). It runs whether the
        // catch-up succeeded or not: a catch-up that fails here (a page that
        // does not load) does not stop a joiner from getting its keys.
        if (_deps?.onPostSync) {
            void _deps.onPostSync().catch((err) => {
                console.error("[server-link-language] post-sync callback failed:", err);
            });
        }
    }
}

// ---------------------------------------------------------------------------
// Is the store the room? (render, missing, and the heal of a short store)
// ---------------------------------------------------------------------------

/** The link server's revision format: 32 bytes, hex. */
const SERVER_REVISION = /^[0-9a-f]{64}$/;

/** Whether the store is the room at the cursor: no render is stored and it
 *  hashes (`store.linksRevision`) to the server's revision stored with the
 *  cursor. */
function storeIsRoom(): boolean {
    const revision = store.getRevision();
    return !store.getRenderProgress() && !!revision && SERVER_REVISION.test(revision) &&
        store.linksRevision() === revision;
}

/**
 * Once per start, after a catch-up that reached the room's head: a store
 * that does not hash to the room's revision is short, and gets a paged render
 * (the same render a fresh member runs, resumed the same way). A member whose
 * cursor is above 0 never renders otherwise, so without this a store that
 * lost links stays short for good. Builds before #1641 moved the cursor to
 * every WebSocket push's sequence, so a member whose `/render` had failed
 * held only the pushes and its own commits at a cursor near the room's head.
 *
 * The render only adds: a stored link the room no longer has stays, and so
 * does the mismatch. Once per start, so a mismatch no render fixes (a link no
 * key opens) costs one render per start, not one per catch-up; `render()`
 * stays unknown meanwhile.
 */
function healIfShort(head: number): void {
    if (_mirrorChecked || _rendering || store.getRenderProgress() || head === 0) return;
    const revision = store.getRevision();
    if (!revision || !SERVER_REVISION.test(revision)) return;
    _mirrorChecked = true;
    if (store.linksRevision() === revision) return;
    const links = store.allLinks().links;
    console.warn(
        `[server-link-language] the store (${links.length} link(s) at sequence ${head}) does not ` +
        "hash to the room's revision; rendering the room again",
    );
    store.setRenderProgress({ upto: null, next: null, page: 0 });
}

/** perspective-sync.currentRevision(): the room's revision at the cursor.
 *  Not null when the store is short: the executor reads null as "nothing is
 *  committed yet" and pushes every shared link. `render()` says unknown. */
export function currentRevision(): string {
    return store.getRevision() || "";
}

/**
 * perspective-sync.render(): the room's links, as far as this store knows
 * them. Null (unknown) unless the store is the room at its cursor
 * (`storeIsRoom`): while a render is stored, or when the store does not hash
 * to the room's revision. The executor's fallback sync pushes every shared
 * link `render()` lacks, so a short store must never answer.
 */
export function render(): { links: LinkExpression[] } | null {
    return storeIsRoom() ? store.allLinks() : null;
}

/**
 * perspective-sync.missing(): the links of `links` this store lacks, when the
 * store is the room at its cursor (`storeIsRoom`), so a link it lacks is one
 * the room lacks. Null (unknown) otherwise, as `render()`. The executor's
 * fallback sync asks this in batches instead of reading `render()`.
 *
 * A link matches with its predicate either missing or `""`: the executor
 * stores an empty predicate as none, and a member may have sent either.
 * Reads no key list, so a batch costs a lookup per link.
 */
export function missing(links: LinkExpression[]): LinkExpression[] | null {
    if (!storeIsRoom()) return null;
    return links.filter((link) => {
        if (store.hasLink(link)) return false;
        const predicate = link.data.predicate;
        if (predicate) return true;
        const other = predicate === "" ? undefined : "";
        return !store.hasLink({ ...link, data: { ...link.data, predicate: other } });
    });
}
