/**
 * Test doubles for src/sync.ts: a key-value storage, a transport with
 * routes, and an in-memory link server with the real one's log rules (see
 * link-server/src/db.ts): a dense log, a live set of link hashes (OR-Set,
 * remove by hash), the revision as the XOR of the live hashes stored with
 * each entry, `/render` over the entries that still add a live link,
 * `/sync`, `/missing` and `/commit`.
 */

import type { StorageAdapter, Transport, TransportResponse } from "../src/adapters.js";
import { bytesToHex, hexToBytes, sealBatch } from "../src/encryption.js";
import type { BatchCommit, Entry, PerspectiveDiff } from "../src/types.js";

export class MockStorage implements StorageAdapter {
    private data = new Map<string, string>();
    get(key: string): string | null { return this.data.get(key) ?? null; }
    put(key: string, value: string): void { this.data.set(key, value); }
    delete(key: string): void { this.data.delete(key); }
    listKeys(prefix?: string): string[] {
        return [...this.data.keys()].filter((k) => !prefix || k.startsWith(prefix));
    }
}

type Handler = (url: string, method: string, body: string) => TransportResponse | Promise<TransportResponse>;
type RouteTest = (url: string, method: string, headers: Record<string, string>) => boolean;

export class MockTransport implements Transport {
    calls: Array<{ url: string; method: string; headers: Record<string, string>; body: string }> = [];
    private routes: Array<{ test: RouteTest; handle: Handler }> = [];

    /** Adds a route. A route added later wins over an earlier one for the same request. */
    route(test: RouteTest, handle: Handler): void {
        this.routes.unshift({ test, handle });
    }

    async fetch(url: string, method: string, headers: Record<string, string>, body: string): Promise<TransportResponse> {
        this.calls.push({ url, method, headers, body });
        const route = this.routes.find((r) => r.test(url, method, headers));
        if (!route) throw new Error(`MockTransport: no route for ${method} ${url}`);
        return route.handle(url, method, body);
    }

    /** The calls to `path` (e.g. "/render"), in order. */
    callsTo(path: string): MockTransport["calls"] {
        return this.calls.filter((c) => new URL(c.url).pathname.endsWith(path));
    }
}

export function jsonResponse(body: unknown, status = 200): TransportResponse {
    return { status, headers: {}, body: JSON.stringify(body) };
}

export const EMPTY_REVISION = "0".repeat(64);

function xor(revision: string, hash: string): string {
    const acc = hexToBytes(revision);
    const bytes = hexToBytes(hash);
    for (let i = 0; i < 32; i++) acc[i] ^= bytes[i];
    return bytesToHex(acc);
}

/** The link server's rules, in memory. */
export class FakeLinkServer {
    log: Entry[] = [];
    /** Live link hash → the sequence of the entry that added it. */
    live = new Map<string, number>();
    /** The most entries one `/render` or `/sync` page carries. */
    pageEntries = 1000;

    constructor(transport: MockTransport) {
        const at = (path: string, method: string) => (url: string, m: string) =>
            m === method && new URL(url).pathname.endsWith(path);
        transport.route(at("/commit", "POST"), (_url, _m, body) => {
            const entry = this.append(JSON.parse(body) as BatchCommit);
            return jsonResponse(entry ? { sequence: entry.sequence, revision: entry.revision } : {});
        });
        transport.route(at("/sync", "GET"), (url) => {
            const since = Number(new URL(url).searchParams.get("since") ?? 0);
            return jsonResponse({ ...this.page(this.log.filter((e) => e.sequence > since)), sequence: this.head().sequence });
        });
        transport.route(at("/render", "GET"), (url) => {
            const params = new URL(url).searchParams;
            const head = this.head().sequence;
            const after = Number(params.get("after") ?? 0);
            const upto = Math.min(Number(params.get("upto") ?? head), head);
            return jsonResponse({ ...this.page(this.liveEntries(after, upto)), upto, revision: this.revisionAt(upto) });
        });
        transport.route(at("/missing", "POST"), (_url, _m, body) => {
            const { hashes } = JSON.parse(body) as { hashes: string[] };
            if (hashes.length > 10_000) return jsonResponse({ error: "too many hashes" }, 400);
            return jsonResponse({ missing: hashes.filter((h) => !this.live.has(h)), sequence: this.head().sequence });
        });
    }

    head(): { sequence: number; revision: string } {
        const last = this.log[this.log.length - 1];
        return last ? { sequence: last.sequence, revision: last.revision } : { sequence: 0, revision: EMPTY_REVISION };
    }

    revisionAt(sequence: number): string {
        return this.log.find((e) => e.sequence === sequence)?.revision ?? EMPTY_REVISION;
    }

    /** As the server's commit: only the hashes that change the live set, nothing logged when none does. */
    append(commit: BatchCommit): Entry | null {
        const sequence = this.head().sequence + 1;
        let revision = this.head().revision;
        const removing = new Set(commit.removed);
        const added = commit.added.filter((h) => {
            if (removing.has(h) || this.live.has(h)) return false;
            this.live.set(h, sequence);
            revision = xor(revision, h);
            return true;
        });
        const removed = commit.removed.filter((h) => {
            if (!this.live.delete(h)) return false;
            revision = xor(revision, h);
            return true;
        });
        if (added.length === 0 && removed.length === 0) return null;
        const entry = { batch: commit.batch, added, removed, sequence, revision };
        this.log.push(entry);
        return entry;
    }

    /** Another member's commit of `diff`, sealed with `key` at `version`. */
    async commit(diff: Partial<PerspectiveDiff>, key: Uint8Array, version = 1): Promise<Entry> {
        const sealed = await sealBatch({ additions: diff.additions ?? [], removals: diff.removals ?? [] }, key, version);
        const entry = this.append(sealed);
        if (!entry) throw new Error("FakeLinkServer: the commit changed nothing");
        return entry;
    }

    /** Loses every entry and link, as a server whose data was reset. */
    wipe(): void {
        this.log = [];
        this.live.clear();
    }

    private *liveEntries(after: number, upto: number): Iterable<Entry> {
        for (const e of this.log) {
            if (e.sequence <= after || e.sequence > upto) continue;
            const added = e.added.filter((h) => this.live.get(h) === e.sequence);
            if (added.length > 0) yield { ...e, added, removed: [] };
        }
    }

    private page(entries: Iterable<Entry>): { entries: Entry[]; next: number | null } {
        const out: Entry[] = [];
        for (const e of entries) {
            if (out.length === this.pageEntries) return { entries: out, next: out[out.length - 1].sequence };
            out.push(e);
        }
        return { entries: out, next: null };
    }
}
