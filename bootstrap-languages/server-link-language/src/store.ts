/**
 * Local link store — wraps the storage adapter KV API to maintain
 * a link store with indexes, plus sync-cursor bookkeeping (revision +
 * sequence number) so incremental HTTP sync can resume after restart.
 *
 * Key scheme:
 *   links/{link-hash}                → serialized LinkExpression
 *   links-by-source/{source}/{hash}  → link-hash
 *   links-by-target/{target}/{hash}  → link-hash
 *   links-by-pred/{predicate}/{hash} → link-hash
 *   revision                         → last known server revision hash
 *   sequence                         → last applied server sequence number
 *   held/{link_hash}                 → {op, batch}: an inbound link this agent
 *                                      holds no key for yet, and the sequence of
 *                                      the batch that carries it (see sync.ts)
 *   held-batch/{sequence}            → that batch, kept while a held link names it
 *   render/progress                  → {upto, next, page}: a fresh member's
 *                                      paged /render in progress, so a restart
 *                                      resumes it
 */

import { getStorage } from "./adapters.js";
import type { EncryptedBatch, LinkExpression, PerspectiveDiff, Perspective } from "./types.js";

let _hashFn: ((data: string) => string) | null = null;

export function initStore(hashFn?: (data: string) => string): void {
    _hashFn = hashFn ?? null;
}

function getHashFn(): (data: string) => string {
    if (!_hashFn) {
        throw new Error(
            "Store not initialized with a hash function. Call initStore(hashFn) during language init().",
        );
    }
    return _hashFn;
}

// ---------------------------------------------------------------------------
// Key helpers
// ---------------------------------------------------------------------------

function linkKey(linkHash: string): string {
    return `links/${linkHash}`;
}

function sourceIndexKey(source: string, linkHash: string): string {
    return `links-by-source/${source}/${linkHash}`;
}

function targetIndexKey(target: string, linkHash: string): string {
    return `links-by-target/${target}/${linkHash}`;
}

function predIndexKey(predicate: string, linkHash: string): string {
    return `links-by-pred/${predicate}/${linkHash}`;
}

// ---------------------------------------------------------------------------
// Public API
// ---------------------------------------------------------------------------

export function hashLink(link: LinkExpression): string {
    // Normalize predicate to null when missing/undefined — must match the
    // server's canonicalLinkPayload (link-server/src/types.ts) exactly so
    // client-side hashes equal server-side hashes for the same link.
    const content = JSON.stringify({
        source: link.data.source,
        predicate: link.data.predicate ?? null,
        target: link.data.target,
        author: link.author,
        timestamp: link.timestamp,
    });
    return getHashFn()(content);
}

export function putLink(link: LinkExpression): string {
    const h = hashLink(link);
    const storage = getStorage();
    storage.put(linkKey(h), JSON.stringify(link));

    const source = link.data.source || "";
    const target = link.data.target || "";
    const predicate = link.data.predicate || "";

    if (source) storage.put(sourceIndexKey(source, h), h);
    if (target) storage.put(targetIndexKey(target, h), h);
    if (predicate) storage.put(predIndexKey(predicate, h), h);

    return h;
}

export function removeLink(link: LinkExpression): void {
    const h = hashLink(link);
    const storage = getStorage();
    storage.delete(linkKey(h));

    const source = link.data.source || "";
    const target = link.data.target || "";
    const predicate = link.data.predicate || "";

    if (source) storage.delete(sourceIndexKey(source, h));
    if (target) storage.delete(targetIndexKey(target, h));
    if (predicate) storage.delete(predIndexKey(predicate, h));
}

function getLink(linkHash: string): LinkExpression | null {
    const raw = getStorage().get(linkKey(linkHash));
    if (!raw) return null;
    return JSON.parse(raw) as LinkExpression;
}

export function hasLink(link: LinkExpression): boolean {
    return getStorage().get(linkKey(hashLink(link))) !== null;
}

export function applyDiff(diff: PerspectiveDiff): void {
    for (const addition of diff.additions) {
        putLink(addition);
    }
    for (const removal of diff.removals) {
        removeLink(removal);
    }
}

// ---------------------------------------------------------------------------
// Query
// ---------------------------------------------------------------------------

export interface LinkQuery {
    source?: string;
    target?: string;
    predicate?: string;
}

export function queryLinks(query: LinkQuery): LinkExpression[] {
    const { source, target, predicate } = query;
    const storage = getStorage();

    let candidateHashes: string[];

    if (source) {
        const keys = storage.listKeys(`links-by-source/${source}/`);
        candidateHashes = keys.map((k: string) => storage.get(k) || "").filter(Boolean);
    } else if (target) {
        const keys = storage.listKeys(`links-by-target/${target}/`);
        candidateHashes = keys.map((k: string) => storage.get(k) || "").filter(Boolean);
    } else if (predicate) {
        const keys = storage.listKeys(`links-by-pred/${predicate}/`);
        candidateHashes = keys.map((k: string) => storage.get(k) || "").filter(Boolean);
    } else {
        const keys = storage.listKeys("links/");
        candidateHashes = keys.map((k: string) => k.replace("links/", ""));
    }

    const results: LinkExpression[] = [];
    const seen = new Set<string>();

    for (const h of candidateHashes) {
        if (seen.has(h)) continue;
        seen.add(h);

        const link = getLink(h);
        if (!link) continue;

        if (source && link.data.source !== source) continue;
        if (target && link.data.target !== target) continue;
        if (predicate && link.data.predicate !== predicate) continue;

        results.push(link);
    }

    return results;
}

export function allLinks(): Perspective {
    const keys = getStorage().listKeys("links/");
    const links: LinkExpression[] = [];

    for (const key of keys) {
        const raw = getStorage().get(key);
        if (raw) {
            links.push(JSON.parse(raw) as LinkExpression);
        }
    }

    return { links };
}

// ---------------------------------------------------------------------------
// Revision / sequence tracking (sync cursor)
// ---------------------------------------------------------------------------

const REVISION_KEY = "revision";
const SEQUENCE_KEY = "sequence";

export function getRevision(): string | null {
    return getStorage().get(REVISION_KEY);
}

export function setRevision(rev: string): void {
    if (!rev) return;
    getStorage().put(REVISION_KEY, rev);
}

/** Last server sequence number this instance has applied. 0 if never synced. */
export function getSequence(): number {
    const raw = getStorage().get(SEQUENCE_KEY);
    if (!raw) return 0;
    const n = parseInt(raw, 10);
    return Number.isFinite(n) ? n : 0;
}

export function setSequence(seq: number): void {
    if (!Number.isFinite(seq)) return;
    getStorage().put(SEQUENCE_KEY, String(seq));
}

// ---------------------------------------------------------------------------
// Held links: inbound, in a batch no key this agent holds opens yet
// ---------------------------------------------------------------------------

export type HeldOp = "add" | "remove";

export interface HeldLink {
    /** The link's hash (`wireLinkHash`). */
    id: string;
    op: HeldOp;
    /** The sequence of the batch that carries the link, under `held-batch/`. */
    batch: number;
}

const HELD_PREFIX = "held/";
const HELD_BATCH_PREFIX = "held-batch/";

/** Keeps the op on link `id` until a key opens batch `sequence`. A later op on the same link replaces it. */
export function holdLink(id: string, op: HeldOp, sequence: number): void {
    getStorage().put(HELD_PREFIX + id, JSON.stringify({ op, batch: sequence }));
}

export function releaseHeld(id: string): void {
    getStorage().delete(HELD_PREFIX + id);
}

export function heldLinks(): HeldLink[] {
    const storage = getStorage();
    const held: HeldLink[] = [];
    for (const key of storage.listKeys(HELD_PREFIX)) {
        const raw = storage.get(key);
        if (!raw) continue;
        const { op, batch } = JSON.parse(raw) as { op: HeldOp; batch: number };
        held.push({ id: key.slice(HELD_PREFIX.length), op, batch });
    }
    return held;
}

/** Keeps batch `sequence` for the links held on it. */
export function holdBatch(sequence: number, batch: EncryptedBatch): void {
    getStorage().put(HELD_BATCH_PREFIX + sequence, JSON.stringify(batch));
}

export function heldBatch(sequence: number): EncryptedBatch | null {
    const raw = getStorage().get(HELD_BATCH_PREFIX + sequence);
    return raw ? (JSON.parse(raw) as EncryptedBatch) : null;
}

/** The sequences of every kept batch. */
export function heldBatchSequences(): number[] {
    return getStorage().listKeys(HELD_BATCH_PREFIX).map((key) => Number(key.slice(HELD_BATCH_PREFIX.length)));
}

export function releaseHeldBatch(sequence: number): void {
    getStorage().delete(HELD_BATCH_PREFIX + sequence);
}

export function clearHeld(): void {
    const storage = getStorage();
    for (const key of [...storage.listKeys(HELD_PREFIX), ...storage.listKeys(HELD_BATCH_PREFIX)]) storage.delete(key);
}

// ---------------------------------------------------------------------------
// Paged /render in progress (see sync.ts, bootstrap)
// ---------------------------------------------------------------------------

export interface RenderProgress {
    /** The snapshot's pinned sequence; null until the first page came back. */
    upto: number | null;
    /** Cursor of the next page; null for the first. */
    next: string | null;
    /** Pages applied so far. */
    page: number;
}

const RENDER_PROGRESS_KEY = "render/progress";

export function getRenderProgress(): RenderProgress | null {
    const raw = getStorage().get(RENDER_PROGRESS_KEY);
    return raw ? (JSON.parse(raw) as RenderProgress) : null;
}

export function setRenderProgress(progress: RenderProgress): void {
    getStorage().put(RENDER_PROGRESS_KEY, JSON.stringify(progress));
}

/** Ends a render: drops its progress. */
export function clearRender(): void {
    getStorage().delete(RENDER_PROGRESS_KEY);
}
