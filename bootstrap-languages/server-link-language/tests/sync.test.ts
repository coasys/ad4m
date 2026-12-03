/**
 * Tests for src/sync.ts — most importantly the single inbound path, which
 * MUST call emitDiff for every link that enters the store, once (see the
 * "CRITICAL RULE" note in src/sync.ts: 7 of 13 existing link languages got
 * this wrong), and must not lose a link it cannot decrypt yet.
 */

import { afterEach, describe, it, mock } from "node:test";
import assert from "node:assert/strict";

import type { RoomConfig, StorageAdapter, Transport, TransportResponse } from "../src/adapters.js";
import { initAdapters, resetAdapters } from "../src/adapters.js";
import * as store from "../src/store.js";
import * as syncModule from "../src/sync.js";
import { base64ToBytes, bytesToBase64, generateRoomKey, openBatch, sealBatch, wireLinkHash, type KeyRing } from "../src/encryption.js";
import type { BatchCommit, LinkExpression, PerspectiveDiff, RenderBatch } from "../src/types.js";

// ---------------------------------------------------------------------------
// Mock adapters
// ---------------------------------------------------------------------------

class MockStorage implements StorageAdapter {
    private data = new Map<string, string>();
    get(key: string): string | null { return this.data.get(key) ?? null; }
    put(key: string, value: string): void { this.data.set(key, value); }
    delete(key: string): void { this.data.delete(key); }
    listKeys(prefix?: string): string[] {
        return [...this.data.keys()].filter((k) => !prefix || k.startsWith(prefix));
    }
}

function simpleHash(data: string): string {
    let h = 0;
    for (let i = 0; i < data.length; i++) h = ((h << 5) - h + data.charCodeAt(i)) | 0;
    return `Qm${Math.abs(h).toString(16)}`;
}

class MockTransport implements Transport {
    calls: Array<{ url: string; method: string; body: string }> = [];
    private routes: Array<{
        test: (url: string, method: string) => boolean;
        handle: (url: string, method: string, body: string) => TransportResponse;
    }> = [];

    route(
        test: (url: string, method: string) => boolean,
        handle: (url: string, method: string, body: string) => TransportResponse,
    ): void {
        this.routes.push({ test, handle });
    }

    async fetch(url: string, method: string, _headers: Record<string, string>, body: string): Promise<TransportResponse> {
        this.calls.push({ url, method, body });
        const route = this.routes.find((r) => r.test(url, method));
        if (!route) throw new Error(`MockTransport: no route for ${method} ${url}`);
        return route.handle(url, method, body);
    }
}

// ---------------------------------------------------------------------------
// Fixtures / harness
// ---------------------------------------------------------------------------

const config: RoomConfig = { serverUrl: "https://server.example", roomId: "room-1" };

function makeLink(overrides?: Partial<LinkExpression["data"]>): LinkExpression {
    return {
        author: "did:key:zAuthor",
        timestamp: "2026-01-01T00:00:00.000Z",
        data: { source: "a", target: "b", predicate: "p", ...overrides },
        proof: { signature: "sig", key: "key" },
    };
}

let emittedDiffs: PerspectiveDiff[];
let syncStates: string[];
let keyRing: KeyRing | null;

/** The room key `setup()` gives the agent: every room is E2E, so a member holding its key is the normal state. */
const TEST_KEY = generateRoomKey();

/** `diff` as a member commits it: one batch sealed with the room key. */
function seal(diff: Partial<PerspectiveDiff>, key = TEST_KEY, version = 1): Promise<BatchCommit> {
    return sealBatch({ additions: diff.additions ?? [], removals: diff.removals ?? [] }, key, version);
}

/** A `/sync` entry or WebSocket push: the sealed batch of `diff` at `sequence`. */
async function entry(sequence: number, diff: Partial<PerspectiveDiff>, key = TEST_KEY, version = 1) {
    return { ...(await seal(diff, key, version)), sequence };
}

/** A `/render` batch: `links` sealed at `sequence`, all still active. */
async function renderBatch(sequence: number, links: LinkExpression[], key = TEST_KEY, version = 1): Promise<RenderBatch> {
    const sealed = await seal({ additions: links }, key, version);
    return { sequence, batch: sealed.batch, hashes: sealed.added };
}

/** `commit` with its ciphertext altered, so the key it names does not open it (an AES-GCM tag failure). */
function spoiled<T extends { batch: BatchCommit["batch"] }>(commit: T): T {
    const bytes = base64ToBytes(commit.batch.ciphertext);
    bytes[0] ^= 0xff;
    return { ...commit, batch: { ...commit.batch, ciphertext: bytesToBase64(bytes) } };
}

function setup(transport: MockTransport): void {
    resetAdapters();
    syncModule._resetRenderStateForTests();
    initAdapters({ storage: new MockStorage(), transport, config });
    store.initStore(simpleHash);

    emittedDiffs = [];
    syncStates = [];
    keyRing = new Map([[1, TEST_KEY]]);

    syncModule.initSync({
        config,
        getToken: async () => "test-token",
        emitDiff: (diff) => emittedDiffs.push(diff),
        emitSyncState: (state) => syncStates.push(state),
        getKeyRing: () => keyRing,
    });
}

/** Applies an inbound commit of `diff` at `sequence`, as a WebSocket push does. */
async function push(sequence: number, diff: Partial<PerspectiveDiff>, revision = `rev-${sequence}`, key = TEST_KEY, version = 1) {
    const { sequence: _, ...commit } = await entry(sequence, diff, key, version);
    return syncModule.applyInboundCommit(commit, sequence, revision);
}

// ---------------------------------------------------------------------------
// applyInboundCommit — the critical emitPerspectiveDiff trap
// ---------------------------------------------------------------------------

describe("sync: applyInboundCommit (the emitPerspectiveDiff trap)", () => {
    it("applies the batch to the local store AND calls emitDiff", async () => {
        setup(new MockTransport());
        const link = makeLink();
        store.setSequence(4);

        const result = await push(5, { additions: [link] });

        assert.deepEqual(store.allLinks().links, [link]);
        assert.equal(store.getSequence(), 5);
        assert.equal(store.getRevision(), "rev-5");
        assert.equal(emittedDiffs.length, 1);
        assert.deepEqual(emittedDiffs[0], { additions: [link], removals: [] });
        assert.deepEqual(result, { additions: [link], removals: [] });
    });

    it("a push ahead of the next sequence is applied but leaves the cursor, so the tail fetches the diffs in between", async () => {
        setup(new MockTransport());
        store.setSequence(4);
        store.setRevision("rev-4");
        const link = makeLink();

        await push(7, { additions: [link] });

        assert.deepEqual(store.allLinks().links, [link]);
        assert.equal(store.getSequence(), 4, "diffs 5 and 6 are still to come");
        assert.equal(store.getRevision(), "rev-4");
    });

    it("a push at or below the cursor is ignored, so it cannot re-add a link a later diff removed", async () => {
        setup(new MockTransport());
        const link = makeLink();
        // The tail applied 5 (add) and 6 (remove); the push of 5 arrives late.
        store.setSequence(6);
        store.setRevision("rev-6");

        // Below the cursor (a late push), and equal to it (the echo of our own commit).
        for (const sequence of [5, 6]) {
            assert.deepEqual(await push(sequence, { additions: [link] }), { additions: [], removals: [] });
        }

        assert.deepEqual(store.allLinks().links, []);
        assert.equal(store.getSequence(), 6);
        assert.equal(store.getRevision(), "rev-6");
    });

    it("applies removals and still emits", async () => {
        setup(new MockTransport());
        const link = makeLink();
        store.putLink(link);

        await push(1, { removals: [link] });

        assert.equal(store.allLinks().links.length, 0);
        assert.equal(emittedDiffs.length, 1);
        assert.deepEqual(emittedDiffs[0].removals, [link]);
    });

    it("applies only the links the commit's hash lists name: the server keeps only the part that changed", async () => {
        setup(new MockTransport());
        const kept = makeLink({ source: "already-in-room" });
        const fresh = makeLink({ source: "fresh" });
        const sealed = await seal({ additions: [kept, fresh] });

        await syncModule.applyInboundCommit({ ...sealed, added: [wireLinkHash(fresh)] }, 1, "rev-1");

        assert.deepEqual(store.allLinks().links, [fresh]);
        assert.deepEqual(emittedDiffs, [{ additions: [fresh], removals: [] }]);
    });

    it("pushes that arrive together are applied in arrival order, though the first takes longer to open", async () => {
        setup(new MockTransport());
        const link = makeLink({ source: "added-then-removed" });
        // A big first batch takes longer to decompress than the small second one.
        const first = await seal({ additions: [link, ...Array.from({ length: 2000 }, (_, i) => makeLink({ source: `bulk-${i}` }))] });
        const second = await seal({ removals: [link] });

        const [a, b] = [
            syncModule.applyInboundCommit(first, 1, "rev-1"),
            syncModule.applyInboundCommit(second, 2, "rev-2"),
        ];
        await Promise.all([a, b]);

        assert.equal(store.hasLink(link), false, "the removal at 2 came after the add at 1");
        assert.equal(store.getSequence(), 2);
        assert.equal(store.allLinks().links.length, 2000);
    });

    it("holds a batch without a key ring, advances the cursor, and emits nothing", async () => {
        setup(new MockTransport());
        keyRing = null; // a freshly joined member awaiting key grant
        const link = makeLink({ source: "encrypted-no-ring" });

        store.setSequence(4);
        await push(5, { additions: [link] }, "rev-5", generateRoomKey());

        assert.equal(store.allLinks().links.length, 0, "an unopened link must not appear in store");
        assert.equal(store.getSequence(), 5, "sequence must advance — the link is held, not lost");
        assert.equal(emittedDiffs.length, 0, "nothing changed in the store, nothing is emitted");
        assert.ok(syncModule.hasHeldLinks());
        assert.deepEqual(store.heldBatchSequences(), [5], "the batch is kept to open later");
    });

    it("holds a batch encrypted with a key version it lacks until that version arrives", async () => {
        setup(new MockTransport());
        const rk1 = generateRoomKey();
        const rk2 = generateRoomKey();
        keyRing = new Map([[1, rk1]]);
        const link = makeLink({ source: "wrong-version" });

        store.setSequence(4);
        await push(5, { additions: [link] }, "rev-5", rk2, 2); // version 2, the ring only has 1
        assert.equal(store.allLinks().links.length, 0, "an unopened link must not appear in store");
        assert.equal(store.getSequence(), 5, "sequence must advance — the link is held, not lost");
        assert.deepEqual(await syncModule.retryHeld(), { additions: [], removals: [] }, "version 1 does not open it");

        keyRing = new Map([[1, rk1], [2, rk2]]);
        assert.deepEqual(await syncModule.retryHeld(), { additions: [link], removals: [] });
        assert.deepEqual(emittedDiffs, [{ additions: [link], removals: [] }]);
        assert.equal(syncModule.hasHeldLinks(), false);
        assert.deepEqual(store.heldBatchSequences(), [], "an opened batch is not kept");
    });

    it("skips an entry that is not a batch commit, a per-link diff included, and still moves the cursor", async () => {
        setup(new MockTransport());
        const plain = makeLink({ source: "injected" }); // plaintext: what a server, not a member, could add
        store.setSequence(4);

        assert.deepEqual(
            await syncModule.applyInboundCommit({ additions: [plain], removals: [] }, 5, "rev-5"),
            { additions: [], removals: [] },
        );

        assert.deepEqual(store.allLinks().links, []);
        assert.deepEqual(emittedDiffs, []);
        assert.equal(syncModule.hasHeldLinks(), false, "nothing is held for a key either");
        assert.equal(store.getSequence(), 5, "sequence advances past the entry");
    });

    it("a removal in a batch under a later key version removes the link a batch under an earlier one added", async () => {
        setup(new MockTransport());
        const rk1 = generateRoomKey();
        const rk2 = generateRoomKey();
        keyRing = new Map([[1, rk1], [2, rk2]]);
        const link = makeLink({ source: "will-be-removed" });

        await push(1, { additions: [link] }, "rev-1", rk1, 1);
        assert.equal(store.allLinks().links.length, 1);

        await push(2, { removals: [link] }, "rev-2", rk2, 2);
        assert.equal(store.allLinks().links.length, 0, "removal must match by plaintext identity, not by key version");
    });
});

// ---------------------------------------------------------------------------
// commit — outbound sealing contracts
// ---------------------------------------------------------------------------

describe("sync: commit", () => {
    it("refuses to commit without a key ring, and posts nothing: there is no plaintext mode", async () => {
        const transport = new MockTransport();
        setup(transport);
        keyRing = null; // a member no one has granted the room key yet
        transport.route(
            (url, method) => method === "POST" && url.includes("/commit"),
            () => jsonResponse({ sequence: 1, revision: "rev-1" }),
        );

        await assert.rejects(
            () => syncModule.commit({ additions: [makeLink()], removals: [makeLink({ source: "gone" })] }),
            /no room key/,
        );
        assert.deepEqual(transport.calls, [], "nothing reaches the server");
        assert.equal(store.allLinks().links.length, 0, "the store does not take a refused commit");
    });

    it("refuses to commit with an empty key ring", async () => {
        const transport = new MockTransport();
        setup(transport);
        keyRing = new Map();

        await assert.rejects(() => syncModule.commit({ additions: [makeLink()], removals: [] }), /no room key/);
        assert.deepEqual(transport.calls, []);
    });

    it("posts one batch sealed with the newest key: the hashes in the clear, the links only inside", async () => {
        const transport = new MockTransport();
        setup(transport);
        const rk1 = generateRoomKey();
        const rk2 = generateRoomKey();
        keyRing = new Map([[1, rk1], [2, rk2]]);
        let posted: any = null;
        transport.route(
            (url, method) => method === "POST" && url.endsWith("/commit"),
            (_url, _method, body) => {
                posted = JSON.parse(body);
                return jsonResponse({ sequence: 1, revision: "rev-1" });
            },
        );
        const added = [makeLink({ source: "secret-a" }), makeLink({ source: "secret-b" })];
        const removed = makeLink({ source: "secret-gone" });

        await syncModule.commit({ additions: added, removals: [removed] });

        assert.deepEqual(Object.keys(posted).sort(), ["added", "batch", "removed"]);
        assert.deepEqual(Object.keys(posted.batch).sort(), ["ciphertext", "key_version", "nonce"]);
        assert.equal(posted.batch.key_version, 2);
        assert.deepEqual(posted.added, added.map(wireLinkHash));
        assert.deepEqual(posted.removed, [wireLinkHash(removed)]);
        assert.ok(!JSON.stringify(posted).includes("secret"), "no link field travels in the clear");
        assert.deepEqual(await openBatch(posted.batch, keyRing), { additions: added, removals: [removed] });
    });

    it("propagates a network failure to the caller", async () => {
        const transport = new MockTransport();
        setup(transport);
        transport.route(() => true, () => ({ status: 500, headers: {}, body: "boom" }));

        await assert.rejects(() => syncModule.commit({ additions: [makeLink()], removals: [] }));
    });
});

// ---------------------------------------------------------------------------
// catchUp / performSync
// ---------------------------------------------------------------------------

describe("sync: catchUp / performSync", () => {
    it("fetches since=<lastSequence>, applies + emits every diff, and advances the cursor", async () => {
        const transport = new MockTransport();
        setup(transport);
        const linkA = makeLink({ source: "a" });
        const linkB = makeLink({ source: "b" });
        const diffs = [await entry(1, { additions: [linkA] }), await entry(2, { additions: [linkB] })];

        transport.route(
            (url, method) => method === "GET" && url.includes("/sync?since=0"),
            () => jsonResponse({ diffs, revision: "rev-2", sequence: 2, next: null }),
        );

        const emitted = await syncModule.catchUp();

        assert.deepEqual(transport.calls.map((c) => new URL(c.url).search), ["?since=0"], "no limit: the server sizes pages");
        assert.equal(emittedDiffs.length, 2);
        assert.equal(store.allLinks().links.length, 2);
        assert.equal(store.getSequence(), 2);
        assert.equal(store.getRevision(), "rev-2");
        assert.deepEqual(emitted, { additions: [linkA, linkB], removals: [] });
        assert.ok(syncStates.includes("Synced"));
    });

    it("follows next across pages and takes the revision from the last", async () => {
        const transport = new MockTransport();
        setup(transport);
        const [a, b] = [makeLink({ source: "a" }), makeLink({ source: "b" })];
        const pages: Record<string, unknown> = {
            "0": { diffs: [await entry(1, { additions: [a] })], revision: "rev-3", sequence: 3, next: 1 },
            "1": { diffs: [await entry(2, { additions: [b] }), await entry(3, { removals: [a] })], revision: "rev-3", sequence: 3, next: null },
        };
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync"),
            (url) => jsonResponse(pages[new URL(url).searchParams.get("since")!]),
        );

        await syncModule.catchUp();

        assert.deepEqual(store.allLinks().links, [b]);
        assert.equal(store.getSequence(), 3);
        assert.equal(store.getRevision(), "rev-3");
    });

    it("is idempotent: replaying against an unchanged server does not re-emit", async () => {
        const transport = new MockTransport();
        setup(transport);
        const first = await entry(1, { additions: [makeLink({ source: "a" })] });
        const sinceSeen: string[] = [];

        transport.route(
            (url, method) => method === "GET" && url.includes("/sync"),
            (url) => {
                const since = new URL(url).searchParams.get("since")!;
                sinceSeen.push(since);
                return jsonResponse({ diffs: since === "0" ? [first] : [], revision: "rev-1", sequence: 1, next: null });
            },
        );

        await syncModule.catchUp();
        await syncModule.catchUp();

        assert.deepEqual(sinceSeen, ["0", "1"]);
        assert.equal(emittedDiffs.length, 1);
    });

    it("refuses an answer without the paged fields instead of reading it as a page", async () => {
        const transport = new MockTransport();
        setup(transport);
        const { sequence: _, ...commit } = await entry(1, { additions: [makeLink()] });
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync"),
            () => jsonResponse({ diffs: [commit], revision: "rev-1", sequence: 1 }),
        );

        await assert.rejects(() => syncModule.catchUp(), /without a paged body/);
        assert.equal(emittedDiffs.length, 0);
        assert.equal(store.getSequence(), 0);
    });

    it("re-reads the key ring on every catch-up while links are held, and emits them once a key opens them", async () => {
        // A member's first catch-up meets a batch before any member has
        // granted it the key. The cursor advances past it; its links are
        // held. A later catch-up's key ring read finds the grant.
        const transport = new MockTransport();
        setup(transport);
        keyRing = null;
        const rk = generateRoomKey();
        const link = makeLink({ source: "encrypted-retry" });
        const first = await entry(1, { additions: [link] }, rk);

        let refreshCallCount = 0;
        syncModule.initSync({
            config,
            getToken: async () => "test-token",
            emitDiff: (diff) => emittedDiffs.push(diff),
            emitSyncState: (state) => syncStates.push(state),
            getKeyRing: () => keyRing,
            refreshKeyRing: async () => {
                refreshCallCount++;
                if (refreshCallCount === 1) throw new Error("timed out after 10000 ms");
                if (refreshCallCount === 3) keyRing = new Map([[1, rk]]);
            },
        });
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync"),
            (url) => {
                const since = new URL(url).searchParams.get("since");
                return jsonResponse({ diffs: since === "0" ? [first] : [], revision: "rev-1", sequence: 1, next: null });
            },
        );

        await syncModule.catchUp(); // refresh throws
        await syncModule.catchUp(); // refresh finds no key
        assert.equal(emittedDiffs.length, 0);
        await syncModule.catchUp(); // refresh finds the key
        await syncModule.catchUp(); // nothing held: no refresh

        assert.equal(refreshCallCount, 3);
        assert.deepEqual(emittedDiffs, [{ additions: [link], removals: [] }]);
        assert.equal(store.getSequence(), 1);
    });

    it("does not re-read the key ring when no link is held", async () => {
        const transport = new MockTransport();
        setup(transport);
        let refreshCalled = false;
        syncModule.initSync({
            config,
            getToken: async () => "test-token",
            emitDiff: (diff) => emittedDiffs.push(diff),
            emitSyncState: (state) => syncStates.push(state),
            getKeyRing: () => keyRing,
            refreshKeyRing: async () => { refreshCalled = true; },
        });
        const first = await entry(1, { additions: [makeLink()] });
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync"),
            () => jsonResponse({ diffs: [first], revision: "rev-1", sequence: 1, next: null }),
        );

        await syncModule.catchUp();
        assert.equal(refreshCalled, false);
    });

    it("performSync never throws — logs and reports LinkLanguageInstalledButNotSynced on failure", async () => {
        const transport = new MockTransport();
        setup(transport);
        transport.route(() => true, () => ({ status: 500, headers: {}, body: "server error" }));

        const result = await syncModule.performSync();
        assert.deepEqual(result, { additions: [], removals: [] });
        // Must be a valid `PerspectiveState` variant on the executor side —
        // see the comment in src/sync.ts::performSync.
        assert.ok(syncStates.includes("LinkLanguageInstalledButNotSynced"));
    });

    for (const [what, sync] of [
        ["fails", () => ({ status: 500, headers: {}, body: "server error" })],
        ["succeeds", () => jsonResponse({ diffs: [], revision: "rev-0", sequence: 0, next: null })],
    ] as const) {
        it(`performSync runs the key grants (onPostSync) when its catch-up ${what}`, { timeout: 5_000 }, async () => {
            const transport = new MockTransport();
            setup(transport);
            transport.route((url) => url.includes("/sync"), sync);
            let granted!: () => void;
            const grants = new Promise<void>((resolve) => { granted = resolve; });
            syncModule.initSync({
                config,
                getToken: async () => "test-token",
                emitDiff: (diff) => emittedDiffs.push(diff),
                emitSyncState: (state) => syncStates.push(state),
                getKeyRing: () => keyRing,
                onPostSync: async () => granted(),
            });

            await syncModule.performSync();
            await grants; // the test fails on its timeout when onPostSync never runs
        });
    }
});

// ---------------------------------------------------------------------------
// commit: the store follows the server
// ---------------------------------------------------------------------------

/** A link-server stand-in: an OR-Set keyed by link hash, as the real server
 *  keys it, one sequence number per accepted POST. */
class MockLinkServer {
    hashes = new Set<string>();
    sequence = 0;
    /** Answers the next N POSTs with a 500 instead of accepting them. */
    failNext = 0;
    /** Every POST /commit, accepted or not. */
    posts = 0;

    constructor(transport: MockTransport) {
        transport.route(
            (url, method) => method === "POST" && url.endsWith("/commit"),
            (_url, _method, body) => {
                this.posts++;
                if (this.failNext > 0) {
                    this.failNext--;
                    return { status: 500, headers: {}, body: "{\"error\":\"down\"}" };
                }
                const commit = JSON.parse(body) as BatchCommit;
                for (const h of commit.added) this.hashes.add(h);
                for (const h of commit.removed) this.hashes.delete(h);
                this.sequence++;
                return jsonResponse({ sequence: this.sequence, revision: `rev-${this.sequence}` });
            },
        );
    }
}

function manyLinks(n: number, prefix = "s"): LinkExpression[] {
    return Array.from({ length: n }, (_, i) => makeLink({ source: `${prefix}-${i}` }));
}

describe("sync: commit keeps the store in step with the server", () => {
    it("a commit the server rejects leaves the store unchanged", async () => {
        const transport = new MockTransport();
        setup(transport);
        const server = new MockLinkServer(transport);
        server.failNext = 1;

        await assert.rejects(() => syncModule.commit({ additions: manyLinks(3), removals: [] }));

        assert.equal(store.allLinks().links.length, 0, "links the server never got must not be stored");
        assert.equal(server.hashes.size, 0);
    });

    it("a retry after recovery stores each link once, and the server has them all", async () => {
        const transport = new MockTransport();
        setup(transport);
        const server = new MockLinkServer(transport);
        const diff = { additions: manyLinks(3), removals: [] };
        server.failNext = 2;

        await assert.rejects(() => syncModule.commit(diff));
        await assert.rejects(() => syncModule.commit(diff));
        await syncModule.commit(diff);

        assert.equal(store.allLinks().links.length, 3);
        assert.equal(server.hashes.size, 3);
    });

    it("a refused commit leaves nothing behind for a restart: the executor's retry is its only send", async () => {
        // The executor keeps a diff the language refused in its own
        // pending-diffs table and retries it after a restart; the language
        // keeps no outbox, so a restarted instance sends nothing by itself.
        const transport = new MockTransport();
        const storage = new MockStorage();
        const server = new MockLinkServer(transport);
        const start = () => {
            resetAdapters();
            initAdapters({ storage, transport, config });
            store.initStore(simpleHash);
            syncModule.initSync({
                config,
                getToken: async () => "test-token",
                emitDiff: (diff) => emittedDiffs.push(diff),
                getKeyRing: () => new Map([[1, TEST_KEY]]),
            });
        };
        const diff = { additions: manyLinks(3), removals: [] };
        start();
        server.failNext = 1;
        await assert.rejects(() => syncModule.commit(diff));
        assert.deepEqual(storage.listKeys(""), [], "a refused commit writes nothing to the language's storage");

        start(); // the restart: a new instance over the same storage
        assert.equal(server.posts, 1, "a restarted instance sends nothing by itself");
        await syncModule.commit(diff); // the executor's retry
        assert.equal(server.posts, 2);
        assert.equal(server.sequence, 1, "the server accepted the diff once");
        assert.equal(store.allLinks().links.length, 3);
    });

    it("an accepted commit is in the store and is not echoed back to the executor", async () => {
        const transport = new MockTransport();
        setup(transport);
        new MockLinkServer(transport);

        await syncModule.commit({ additions: manyLinks(2), removals: [] });

        assert.equal(store.allLinks().links.length, 2);
        assert.equal(emittedDiffs.length, 0, "the executor already holds its own links");
    });

    it("an accepted removal leaves the store", async () => {
        const transport = new MockTransport();
        setup(transport);
        new MockLinkServer(transport);
        const [a, b] = manyLinks(2);
        await syncModule.commit({ additions: [a, b], removals: [] });

        await syncModule.commit({ additions: [], removals: [a] });

        assert.deepEqual(store.allLinks().links, [b]);
    });

    it("advances the sync cursor past its own commit when nothing came in between", async () => {
        const transport = new MockTransport();
        setup(transport);
        const server = new MockLinkServer(transport);

        await syncModule.commit({ additions: manyLinks(1), removals: [] });
        assert.equal(store.getSequence(), 1);
        assert.equal(store.getRevision(), "rev-1");

        // Another agent's diff (sequence 2) has not reached us yet: our
        // commit lands at 3, so the cursor must stay at 1 or catch-up
        // would skip sequence 2.
        server.sequence++;
        await syncModule.commit({ additions: manyLinks(1, "t"), removals: [] });
        assert.equal(store.getSequence(), 1);
    });

    it("a resend the server already holds names no sequence: the store takes it and the cursor stays", async () => {
        const transport = new MockTransport();
        setup(transport);
        transport.route(
            (url, method) => method === "POST" && url.endsWith("/commit"),
            () => jsonResponse({ revision: "rev-held" }),
        );
        store.setSequence(4);
        store.setRevision("rev-4");
        const link = makeLink();

        await syncModule.commit({ additions: [link], removals: [] });

        assert.deepEqual(store.allLinks().links, [link]);
        assert.equal(store.getSequence(), 4);
        assert.equal(store.getRevision(), "rev-4");
    });
});

// ---------------------------------------------------------------------------
// bootstrap
// ---------------------------------------------------------------------------

describe("sync: bootstrap", () => {
    it("pulls a full render snapshot into the local store, emits it, and sets the cursor", async () => {
        const transport = new MockTransport();
        setup(transport);
        const linkA = makeLink({ source: "a" });
        const linkB = makeLink({ source: "b" });
        const batches = [await renderBatch(3, [linkA]), await renderBatch(5, [linkB])];

        transport.route(
            (url, method) => method === "GET" && url.includes("/render"),
            () => jsonResponse({ links: [], batches, revision: "rev-snap", sequence: 7, upto: 7, next: null }),
        );
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync?since=7"),
            () => jsonResponse({ diffs: [], revision: "rev-snap", sequence: 7, next: null }),
        );

        await syncModule.bootstrap();

        assert.equal(store.allLinks().links.length, 2);
        assert.equal(store.getRevision(), "rev-snap");
        assert.equal(store.getSequence(), 7);
        assert.deepEqual(emittedDiffs, [{ additions: [linkA, linkB], removals: [] }]);
    });

    it("applies only the links of a render batch the room still holds", async () => {
        const transport = new MockTransport();
        setup(transport);
        const removed = makeLink({ source: "removed-later" });
        const active = makeLink({ source: "active" });
        const batch = await renderBatch(1, [removed, active]);

        transport.route(
            (url, method) => method === "GET" && url.includes("/render"),
            () => jsonResponse(renderPage([{ ...batch, hashes: [wireLinkHash(active)] }], 2)),
        );
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync"),
            () => jsonResponse(syncPage([], 2)),
        );

        await syncModule.bootstrap();

        assert.deepEqual(store.allLinks().links, [active]);
        assert.deepEqual(emittedDiffs, [{ additions: [active], removals: [] }]);
    });

    it("follows next across render pages: the server sizes them, the language sends no limit", async () => {
        const transport = new MockTransport();
        setup(transport);
        const [a, b] = [makeLink({ source: "a" }), makeLink({ source: "b" })];
        const pages: Record<string, unknown> = {
            "": { batches: [await renderBatch(1, [a])], revision: "rev-2", sequence: 2, upto: 2, next: "1:x" },
            "1:x": { batches: [await renderBatch(2, [b])], revision: "rev-2", sequence: 2, upto: 2, next: null },
        };
        transport.route(
            (url, method) => method === "GET" && url.includes("/render"),
            (url) => jsonResponse(pages[new URL(url).searchParams.get("next") ?? ""]),
        );
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync"),
            () => jsonResponse(syncPage([], 2)),
        );

        await syncModule.bootstrap();

        assert.deepEqual(
            transport.calls.map((c) => new URL(c.url).pathname.split("/").pop() + new URL(c.url).search),
            ["render", "render?next=1%3Ax", "sync?since=2"],
        );
        assert.deepEqual(emittedDiffs, [{ additions: [a], removals: [] }, { additions: [b], removals: [] }]);
        assert.equal(store.getSequence(), 2);
    });

    it("holds the snapshot's unopened batches, so catchUp re-reads the key ring", async () => {
        const transport = new MockTransport();
        setup(transport);
        let refreshCalled = false;
        syncModule.initSync({
            config,
            getToken: async () => "test-token",
            emitDiff: (diff) => emittedDiffs.push(diff),
            emitSyncState: (state) => syncStates.push(state),
            getKeyRing: () => keyRing,
            refreshKeyRing: async () => { refreshCalled = true; },
        });

        const batches = [
            await renderBatch(1, [makeLink({ source: "opens" })]),
            await renderBatch(2, [makeLink({ source: "secret" })], generateRoomKey(), 3),
        ];
        transport.route(
            (url, method) => method === "GET" && url.includes("/render"),
            () => jsonResponse(renderPage(batches, 2)),
        );
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync"),
            () => jsonResponse(syncPage([], 2)),
        );

        await syncModule.bootstrap();

        assert.equal(store.allLinks().links.length, 1, "only the link the key ring opens is stored");
        assert.equal(store.allLinks().links[0].data.source, "opens");
        assert.deepEqual(store.heldBatchSequences(), [2]);

        // catchUp with empty diffs — should still attempt refresh because
        // bootstrap held the version 3 batch.
        refreshCalled = false;
        await syncModule.catchUp();
        assert.equal(refreshCalled, true, "catchUp should retry key ring refresh for batches held by bootstrap");
    });

    it("a member with a cursor above 0 sends no /render: it tails /sync from its cursor", async () => {
        const transport = new MockTransport();
        setup(transport);
        const kept = makeLink({ source: "kept" });
        const added = makeLink({ source: "added" });
        store.putLink(kept);
        store.setSequence(4);
        const fifth = await entry(5, { additions: [added], removals: [kept] });

        transport.route(
            (url, method) => method === "GET" && url.includes("/sync?since=4"),
            () => jsonResponse(syncPage([fifth], 5)),
        );

        await syncModule.bootstrap();

        assert.deepEqual(transport.calls.map((c) => new URL(c.url).pathname + new URL(c.url).search), [
            "/rooms/room-1/sync?since=4",
        ]);
        assert.equal(store.getRenderProgress(), null, "no render is stored");
        assert.deepEqual(store.allLinks().links, [added]);
        assert.equal(store.getSequence(), 5);
        assert.deepEqual(emittedDiffs, [{ additions: [added], removals: [kept] }]);
        assert.ok(syncStates.includes("Synced"));
    });
});

// ---------------------------------------------------------------------------
// render / currentRevision
// ---------------------------------------------------------------------------

describe("sync: render / currentRevision", () => {
    it("render() returns the local store contents once they are the room's, else null (unknown)", () => {
        setup(new MockTransport());
        const link = makeLink();
        store.putLink(link);
        assert.equal(syncModule.render(), null, "no revision from the server yet");
        store.setSequence(1);
        store.setRevision(roomRevision([link]));
        assert.equal(syncModule.render()?.links.length, 1);
    });

    it("currentRevision() returns the stored revision, or empty string when unset", () => {
        setup(new MockTransport());
        assert.equal(syncModule.currentRevision(), "");
        store.setRevision("rev-x");
        assert.equal(syncModule.currentRevision(), "rev-x");
    });
});

// ---------------------------------------------------------------------------
// No history is lost (BUG-103) and every stored link is emitted once
// ---------------------------------------------------------------------------

/** How often each link (by source) was emitted as an addition / a removal. */
function emitCounts(kind: "additions" | "removals"): Map<string, number> {
    const counts = new Map<string, number>();
    for (const diff of emittedDiffs) {
        for (const link of diff[kind]) counts.set(link.data.source, (counts.get(link.data.source) ?? 0) + 1);
    }
    return counts;
}

function jsonResponse(body: unknown): TransportResponse {
    return { status: 200, headers: {}, body: JSON.stringify(body) };
}

/** The last (here: only) `/render` page of a snapshot at `sequence`. */
function renderPage(batches: RenderBatch[], sequence: number) {
    return { links: [], batches, revision: `rev-${sequence}`, sequence, upto: sequence, next: null };
}

/** The last `/sync` page: `diffs` (each with its sequence) and the room's head at `sequence`. */
function syncPage(diffs: unknown[], sequence: number) {
    return { diffs, revision: `rev-${sequence}`, sequence, next: null };
}

describe("sync: no history is lost", () => {
    it("links that arrive before their key are emitted once the key is held, though /render fails", async () => {
        const transport = new MockTransport();
        setup(transport);
        const roomKey = generateRoomKey();
        const granted: KeyRing = new Map([[1, roomKey]]);
        // The member holds no key yet; the next key ring read finds the grant.
        keyRing = null;
        syncModule.initSync({
            config,
            getToken: async () => "test-token",
            emitDiff: (diff) => emittedDiffs.push(diff),
            emitSyncState: (state) => syncStates.push(state),
            getKeyRing: () => keyRing,
            refreshKeyRing: async () => { keyRing = granted; },
        });
        const second = await entry(2, { additions: [makeLink({ source: "caught-up" })] }, roomKey);
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync?since=1"),
            () => jsonResponse(syncPage([second], 2)),
        );
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync?since=2"),
            () => jsonResponse(syncPage([], 2)),
        );
        transport.route(
            (url, method) => method === "GET" && url.includes("/render"),
            () => { throw new Error("timed out after 10000 ms"); },
        );

        // A WebSocket push the member cannot open, then a catch-up batch it
        // cannot open either; the key arrives during that catch-up.
        await push(1, { additions: [makeLink({ source: "pushed" })] }, "rev-1", roomKey);
        await syncModule.catchUp();
        await syncModule.catchUp();
        await syncModule.catchUp();

        const added = emitCounts("additions");
        assert.equal(added.get("pushed"), 1, "the WebSocket link is emitted exactly once");
        assert.equal(added.get("caught-up"), 1, "the catch-up link is emitted exactly once");
        assert.deepEqual(
            store.allLinks().links.map((l) => l.data.source).sort(),
            ["caught-up", "pushed"],
        );
        assert.deepEqual(store.heldBatchSequences(), [], "no batch is kept once its links are open");
    });

    it("a member holding its key at start gets the room's history from the startup snapshot", async () => {
        const transport = new MockTransport();
        setup(transport);
        const roomKey = generateRoomKey();
        keyRing = new Map([[1, roomKey]]);
        const batch = await renderBatch(3, [makeLink({ source: "a" }), makeLink({ source: "b" })], roomKey);
        transport.route(
            (url, method) => method === "GET" && url.includes("/render"),
            () => jsonResponse(renderPage([batch], 7)),
        );
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync?since=7"),
            () => jsonResponse(syncPage([], 7)),
        );

        await syncModule.bootstrap();
        await syncModule.catchUp();

        const added = emitCounts("additions");
        assert.equal(added.get("a"), 1);
        assert.equal(added.get("b"), 1);
        assert.equal(store.getSequence(), 7);
    });

    it("the startup snapshot before the key arrives holds the history, and emits it once the key is held", async () => {
        const transport = new MockTransport();
        setup(transport);
        keyRing = null;
        const roomKey = generateRoomKey();
        const batch = await renderBatch(1, [makeLink({ source: "a" })], roomKey);
        transport.route(
            (url, method) => method === "GET" && url.includes("/render"),
            () => jsonResponse(renderPage([batch], 1)),
        );
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync?since=1"),
            () => jsonResponse(syncPage([], 1)),
        );

        await syncModule.bootstrap();
        assert.equal(emitCounts("additions").get("a"), undefined, "nothing to emit without the key");

        keyRing = new Map([[1, roomKey]]);
        await syncModule.catchUp();
        await syncModule.catchUp();

        assert.equal(emitCounts("additions").get("a"), 1);
    });

    it("a later removal of a held link cancels it: it is never emitted, and its batch is dropped", async () => {
        setup(new MockTransport());
        const v1 = generateRoomKey();
        const v2 = generateRoomKey();
        keyRing = new Map([[1, v1]]);
        const link = makeLink({ source: "short-lived" });

        await push(1, { additions: [link] }, "rev-1", v2, 2);
        assert.deepEqual(store.heldBatchSequences(), [1]);
        await push(2, { removals: [link] }, "rev-2", v1, 1);
        keyRing = new Map([[1, v1], [2, v2]]);
        await syncModule.retryHeld();

        assert.equal(emitCounts("additions").get("short-lived"), undefined);
        assert.equal(emitCounts("removals").get("short-lived"), undefined);
        assert.equal(store.allLinks().links.length, 0);
        assert.deepEqual(store.heldBatchSequences(), [], "a batch no held link names is not kept");
    });

    /** A held removal of `link` at sequence 1 under key version 2, and a server that puts our next commit at 2. */
    async function heldRemovalThenCommit(link: LinkExpression): Promise<void> {
        const transport = new MockTransport();
        setup(transport);
        const v2 = generateRoomKey();
        await push(1, { removals: [link] }, "rev-1", v2, 2);
        assert.ok(syncModule.hasHeldLinks());
        transport.route(
            (url, method) => method === "POST" && url.endsWith("/commit"),
            () => jsonResponse({ sequence: 2, revision: "rev-2" }),
        );
        keyRing = new Map([[1, TEST_KEY], [2, v2]]);
    }

    it("a held removal does not remove a link a later local commit added", async () => {
        const link = makeLink({ source: "re-added" });
        await heldRemovalThenCommit(link);

        await syncModule.commit({ additions: [link], removals: [] });
        await syncModule.retryHeld();

        assert.deepEqual(store.allLinks().links, [link]);
        assert.equal(emitCounts("removals").get("re-added"), undefined);
        assert.equal(syncModule.hasHeldLinks(), false);
    });

    it("a held removal being opened does not remove a link a local commit adds meanwhile", async () => {
        const link = makeLink({ source: "re-added" });
        await heldRemovalThenCommit(link);
        // Holds the held batch's decompression until the commit is stored.
        const Real = globalThis.DecompressionStream;
        let opening!: () => void;
        const opened = new Promise<void>((resolve) => (opening = resolve));
        let release!: () => void;
        const gate = new Promise<void>((resolve) => (release = resolve));
        globalThis.DecompressionStream = class {
            readonly writable: WritableStream<Uint8Array>;
            readonly readable: ReadableStream<Uint8Array>;
            constructor(format: CompressionFormat) {
                const held = new TransformStream<Uint8Array, Uint8Array>({
                    async transform(chunk, controller) {
                        await gate;
                        controller.enqueue(chunk);
                    },
                });
                this.writable = held.writable;
                this.readable = held.readable.pipeThrough(new Real(format));
                opening();
            }
        } as unknown as typeof DecompressionStream;
        try {
            const retrying = syncModule.retryHeld();
            await opened;
            await syncModule.commit({ additions: [link], removals: [] });
            release();
            await retrying;
        } finally {
            globalThis.DecompressionStream = Real;
        }

        assert.deepEqual(store.allLinks().links, [link]);
        assert.equal(emitCounts("removals").get("re-added"), undefined);
        assert.equal(syncModule.hasHeldLinks(), false);
    });

    it("a link that arrives twice (own commit fetched back, a WS push and a catch-up) is emitted once", async () => {
        setup(new MockTransport());
        const link = makeLink({ source: "twice" });

        await push(1, { additions: [link] });
        await push(1, { additions: [link] });
        await push(2, { additions: [link] });

        assert.equal(emitCounts("additions").get("twice"), 1);
    });
});

describe("sync: a batch no key opens costs that batch only", () => {
    it("held batches around one the key does not open are all emitted once the key is held", async () => {
        setup(new MockTransport());
        keyRing = null;
        const roomKey = generateRoomKey();
        // Held in this order under a missing key: valid, unopenable, valid.
        await push(1, { additions: [makeLink({ source: "a" })] }, "rev-1", roomKey);
        const { sequence: _, ...bad } = spoiled(await entry(2, { additions: [makeLink({ source: "b" })] }, roomKey));
        await syncModule.applyInboundCommit(bad, 2, "rev-2");
        await push(3, { additions: [makeLink({ source: "c" })] }, "rev-3", roomKey);
        assert.equal(emittedDiffs.length, 0);
        assert.deepEqual(store.heldBatchSequences().sort(), [1, 2, 3]);

        keyRing = new Map([[1, roomKey]]);
        for (let i = 0; i < 2; i++) {
            try { await syncModule.retryHeld(); } catch { /* the defect: a throw here must not lose a link */ }
        }

        const added = emitCounts("additions");
        assert.equal(added.get("a"), 1, "a valid held batch before the unopenable one reaches the executor");
        assert.equal(added.get("c"), 1, "a valid held batch after the unopenable one reaches the executor");
        assert.equal(added.get("b"), undefined);
        assert.equal(syncModule.hasHeldLinks(), false, "nothing stays held for a key the member already has");
        assert.deepEqual(store.heldBatchSequences(), []);
    });

    it("a held removal is released only together with its application: no await sits between them", async () => {
        setup(new MockTransport());
        const stale = makeLink({ source: "stale" });
        await push(1, { additions: [stale] });
        keyRing = null;
        await push(2, { removals: [stale] });
        await push(3, { additions: [makeLink({ source: "later" })] });
        assert.deepEqual(store.heldBatchSequences().sort(), [2, 3]);

        // The host persists the store at any await. Each open of a held batch
        // reads the key ring first: there, a stop must not find the removal
        // released while the link is still stored.
        const lost: number[] = [];
        let reads = 0;
        syncModule.initSync({
            config,
            getToken: async () => "test-token",
            emitDiff: (diff) => emittedDiffs.push(diff),
            emitSyncState: (state) => syncStates.push(state),
            getKeyRing: () => {
                reads += 1;
                const held = store.heldLinks().some((h) => h.id === wireLinkHash(stale));
                if (!held && store.hasLink(stale)) lost.push(reads);
                return new Map([[1, TEST_KEY]]);
            },
        });
        await syncModule.retryHeld();

        assert.deepEqual(lost, [], "a stop here would lose the removal: its held record is gone, the link is not");
        assert.equal(store.hasLink(stale), false);
        assert.ok(emittedDiffs.some((d) => d.removals.some((l) => l.data.source === "stale")));
        assert.equal(syncModule.hasHeldLinks(), false);
    });

    it("a catch-up page with a batch the key does not open still applies the rest of the page", async () => {
        const transport = new MockTransport();
        setup(transport);
        const roomKey = generateRoomKey();
        keyRing = new Map([[1, roomKey]]);
        const diffs = [
            await entry(1, { additions: [makeLink({ source: "a" })] }, roomKey),
            spoiled(await entry(2, { additions: [makeLink({ source: "b" })] }, roomKey)),
            await entry(3, { additions: [makeLink({ source: "c" })] }, roomKey),
        ];
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync?since=0"),
            () => jsonResponse(syncPage(diffs, 3)),
        );
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync?since=3"),
            () => jsonResponse(syncPage([], 3)),
        );

        for (let i = 0; i < 2; i++) {
            try { await syncModule.catchUp(); } catch { /* the defect: a throw here must not lose a link */ }
        }

        const added = emitCounts("additions");
        assert.equal(added.get("a"), 1);
        assert.equal(added.get("c"), 1, "the entry after the unopenable one is applied");
        assert.equal(store.getSequence(), 3);
    });
});

// ---------------------------------------------------------------------------
// The startup render is retried until it succeeds (BUG-115)
// ---------------------------------------------------------------------------

describe("sync: a failed startup render is retried", () => {
    afterEach(() => mock.timers.reset());

    /** A transport whose `/render` answers come from `renders`, one per call
     *  (an Error is thrown, as the host's httpFetch does on its deadline), and
     *  whose `/sync` reports the head at `head` with no new diffs. A member
     *  set up here is fresh (cursor 0), the only one that renders. */
    function renderServer(renders: Array<Error | object | Promise<TransportResponse>>, head: number) {
        const transport = new MockTransport();
        setup(transport);
        let renderCalls = 0;
        transport.route(
            (url, method) => method === "GET" && url.includes("/render"),
            () => {
                const next = renders[Math.min(renderCalls, renders.length - 1)];
                renderCalls++;
                if (next instanceof Error) throw next;
                if (next instanceof Promise) return next as unknown as TransportResponse;
                return jsonResponse(next);
            },
        );
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync"),
            () => jsonResponse(syncPage([], head)),
        );
        return { transport, renderCalls: () => renderCalls };
    }

    const timeout = () => new Error("httpFetch GET https://server.example/rooms/room-1/render timed out after 10000 ms");

    it("a render that fails then succeeds is retried by catch-up, and its links are emitted", async () => {
        const early = makeLink({ source: "early" });
        const late = makeLink({ source: "late" });
        const snapshot = renderPage([await renderBatch(4, [early]), await renderBatch(9, [late])], 9);
        mock.timers.enable({ apis: ["Date"], now: 1_000_000 });
        const server = renderServer([timeout(), snapshot], 9);

        await assert.rejects(syncModule.bootstrap(), /timed out/);
        // A push while the render is stored is left to the render: the cursor
        // stays at 0 and nothing is emitted yet.
        await push(9, { additions: [late] });
        assert.equal(emitCounts("additions").get("late"), undefined);
        assert.equal(store.getSequence(), 0);
        await syncModule.catchUp();
        await syncModule._awaitRenderRetryForTests();
        assert.equal(server.renderCalls(), 1, "no retry before the backoff elapses");

        mock.timers.tick(syncModule.RENDER_RETRY_BASE_MS);
        await syncModule.catchUp();
        await syncModule._awaitRenderRetryForTests();

        assert.equal(server.renderCalls(), 2);
        assert.equal(emitCounts("additions").get("early"), 1);
        assert.equal(emitCounts("additions").get("late"), 1, "the pushed link arrives once, with the snapshot");
        assert.deepEqual(store.allLinks().links.map((l) => l.data.source).sort(), ["early", "late"]);
        assert.equal(store.getSequence(), 9);

        // Once a render succeeded it is never asked for again.
        mock.timers.tick(60 * 60 * 1000);
        await syncModule.catchUp();
        await syncModule._awaitRenderRetryForTests();
        assert.equal(server.renderCalls(), 2);
    });

    it("a successful first render is not retried", async () => {
        const snapshot = renderPage([await renderBatch(1, [makeLink({ source: "a" })])], 1);
        mock.timers.enable({ apis: ["Date"], now: 1_000_000 });
        const server = renderServer([snapshot], 1);
        syncModule.needRender();

        await syncModule.bootstrap();
        for (let i = 0; i < 3; i++) {
            mock.timers.tick(60 * 60 * 1000);
            await syncModule.catchUp();
            await syncModule._awaitRenderRetryForTests();
        }

        assert.equal(server.renderCalls(), 1);
        assert.equal(emitCounts("additions").get("a"), 1);
    });

    it("backs off: each failure doubles the wait before the next attempt", async () => {
        mock.timers.enable({ apis: ["Date"], now: 1_000_000 });
        const base = syncModule.RENDER_RETRY_BASE_MS;
        const server = renderServer([timeout(), timeout(), renderPage([], 0)], 0);
        const attempt = async (ms: number) => {
            mock.timers.tick(ms);
            await syncModule.catchUp();
            await syncModule._awaitRenderRetryForTests();
            return server.renderCalls();
        };

        await assert.rejects(syncModule.bootstrap());
        assert.equal(await attempt(base), 2, "first retry after the base delay");
        assert.equal(await attempt(base), 2, "the second wait is twice as long");
        assert.equal(await attempt(base), 3);
        assert.equal(await attempt(10 * base), 3, "no attempt after a success");
    });

    it("a render that never ran at startup (authentication failed first) is run by catch-up", async () => {
        const server = renderServer([renderPage([await renderBatch(1, [makeLink({ source: "a" })])], 1)], 1);

        syncModule.needRender();
        await syncModule.catchUp();
        await syncModule._awaitRenderRetryForTests();

        assert.equal(server.renderCalls(), 1);
        assert.equal(emitCounts("additions").get("a"), 1);
    });

    it("a catch-up while the startup render is still out does not start a second one", async () => {
        const snapshot = renderPage([await renderBatch(1, [makeLink({ source: "a" })])], 1);
        let answerRender!: (res: TransportResponse) => void;
        const slowRender = new Promise<TransportResponse>((resolve) => { answerRender = resolve; });
        const server = renderServer([slowRender], 1);
        syncModule.needRender();

        const startup = syncModule.bootstrap();
        await new Promise((resolve) => setImmediate(resolve));
        await syncModule.catchUp();
        await new Promise((resolve) => setImmediate(resolve));
        assert.equal(server.renderCalls(), 1);

        answerRender(jsonResponse(snapshot));
        await startup;
        await syncModule.catchUp();
        await syncModule._awaitRenderRetryForTests();
        assert.equal(server.renderCalls(), 1);
        assert.equal(emitCounts("additions").get("a"), 1);
    });

    it("catch-up does not wait for a retried render: it returns while the render is in flight, and a diff pushed meanwhile arrives with the render's tail", async () => {
        const fresh = makeLink({ source: "fresh" });
        const old = makeLink({ source: "old" });
        const second = await entry(2, { additions: [fresh] });
        const snapshot = renderPage([await renderBatch(1, [old])], 1);
        mock.timers.enable({ apis: ["Date"], now: 1_000_000 });
        let answerRender!: (res: TransportResponse) => void;
        const slowRender = new Promise<TransportResponse>((resolve) => { answerRender = resolve; });
        const transport = new MockTransport();
        setup(transport);
        let renderCalls = 0;
        transport.route(
            (url, method) => method === "GET" && url.includes("/render"),
            () => {
                renderCalls++;
                if (renderCalls === 1) throw timeout();
                return slowRender as unknown as TransportResponse;
            },
        );
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync?since=1"),
            () => jsonResponse(syncPage([second], 2)),
        );
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync"),
            () => jsonResponse(syncPage([], 2)),
        );
        const syncGets = () => transport.calls.filter((c) => c.url.includes("/sync?")).map((c) => new URL(c.url).search);

        await assert.rejects(syncModule.bootstrap());
        mock.timers.tick(syncModule.RENDER_RETRY_BASE_MS);
        const emitted = await syncModule.catchUp();
        await new Promise((resolve) => setImmediate(resolve));

        assert.equal(renderCalls, 2, "the retry is in flight");
        assert.deepEqual(emitted, { additions: [], removals: [] }, "catch-up returned without waiting for the render");

        // A diff the WebSocket pushes while the render is out waits for the
        // render: it is after the snapshot, so the tail from upto brings it.
        const { sequence: _, ...pushed } = second;
        await syncModule.applyInboundCommit(pushed, 2, "rev-2");
        assert.equal(emitCounts("additions").get("fresh"), undefined);

        // A second catch-up while the render is still out does not start another.
        mock.timers.tick(60 * 60 * 1000);
        await syncModule.catchUp();
        assert.equal(renderCalls, 2);
        assert.deepEqual(syncGets(), [], "no /sync from cursor 0 while the render is pending");

        // The snapshot is pinned at 1, before the pushed diff; the tail from 1 brings `fresh`.
        answerRender(jsonResponse(snapshot));
        await syncModule._awaitRenderRetryForTests();
        assert.equal(emitCounts("additions").get("old"), 1);
        assert.equal(emitCounts("additions").get("fresh"), 1);
        assert.deepEqual(store.allLinks().links.map((l) => l.data.source).sort(), ["fresh", "old"]);
        assert.deepEqual(syncGets(), ["?since=1"], "the render's own completion tails from its upto");
        assert.equal(store.getSequence(), 2);
    });

    it("a failed render page is not re-requested by every catch-up before its backoff elapses", async () => {
        mock.timers.enable({ apis: ["Date"], now: 1_000_000 });
        const server = renderServer([timeout(), renderPage([], 0)], 0);

        await assert.rejects(syncModule.bootstrap());
        for (let i = 0; i < 3; i++) {
            mock.timers.tick(3_000);
            await syncModule.catchUp();
            await syncModule._awaitRenderRetryForTests();
        }
        assert.equal(server.renderCalls(), 1, "three 3 s syncs inside the 10 s backoff send no render");
        assert.notEqual(store.getRenderProgress(), null, "the failed render stays stored, to be resumed");

        mock.timers.tick(syncModule.RENDER_RETRY_BASE_MS);
        await syncModule.catchUp();
        await syncModule._awaitRenderRetryForTests();
        assert.equal(server.renderCalls(), 2);
        assert.equal(store.getRenderProgress(), null);
    });
});

// ---------------------------------------------------------------------------
// An incomplete mirror is not the server's state, and heals
// ---------------------------------------------------------------------------

/** The link server's room revision over `links`: the XOR of their link hashes. */
function roomRevision(links: LinkExpression[]): string {
    const acc = new Uint8Array(32);
    for (const link of links) {
        const h = wireLinkHash(link);
        for (let i = 0; i < 32; i++) acc[i] ^= parseInt(h.slice(i * 2, i * 2 + 2), 16);
    }
    return [...acc].map((b) => b.toString(16).padStart(2, "0")).join("");
}

describe("sync: an incomplete mirror is not presented as the server's state", () => {
    const room = [1, 2, 3, 4, 5].map((i) => makeLink({ source: `room-${i}` }));
    /** One batch per room link, at sequences 1..5. */
    const roomBatches = () => Promise.all(room.map((link, i) => renderBatch(i + 1, [link])));

    /** A link server holding `batches` at `head`: `/render` in pages of two
     *  batches, `/sync` with nothing after `head`. */
    function roomServer(batches: RenderBatch[], head: number, revision: string) {
        const transport = new MockTransport();
        setup(transport);
        transport.route(
            (url, method) => method === "GET" && url.includes("/render"),
            (url) => {
                const from = Number(new URL(url).searchParams.get("next") ?? "0");
                const to = from + 2;
                return jsonResponse({
                    links: [],
                    batches: batches.slice(from, to),
                    revision,
                    sequence: head,
                    upto: head,
                    next: to < batches.length ? String(to) : null,
                });
            },
        );
        transport.route(
            (url, method) => method === "GET" && url.includes("/sync"),
            () => jsonResponse({ diffs: [], revision, sequence: head, next: null }),
        );
        return transport;
    }

    const renders = (transport: MockTransport) =>
        transport.calls.filter((c) => new URL(c.url).pathname.endsWith("/render")).length;

    it("render() answers the mirror when it hashes to the room's revision at the cursor", () => {
        setup(new MockTransport());
        for (const link of room) store.putLink(link);
        store.setSequence(3745);
        store.setRevision(roomRevision(room));

        assert.equal(syncModule.render()?.links.length, 5);
    });

    it("render() is unknown (null) while a render is stored, first page or half done", () => {
        setup(new MockTransport());
        store.putLink(room[0]);
        store.setRevision(roomRevision([room[0]]));
        store.setRenderProgress({ upto: null, next: null, page: 0 });
        assert.equal(syncModule.render(), null, "a render stored, no page yet");

        store.putLink(room[1]);
        store.setRenderProgress({ upto: 9, next: "2", page: 1 });
        assert.equal(syncModule.render(), null, "a render half done");
    });

    it("render() is unknown (null) when the mirror holds fewer links than the room's revision covers", () => {
        // The staging case: cursor 3745, the server holds the whole room,
        // the mirror only a part of it.
        setup(new MockTransport());
        store.putLink(room[0]);
        store.putLink(room[1]);
        store.setSequence(3745);
        store.setRevision(roomRevision(room));

        assert.equal(syncModule.render(), null);
    });

    it("render() counts a held link as the room's: a member waiting for a key is not short", async () => {
        setup(new MockTransport());
        const waiting = makeLink({ source: "waiting" });
        store.putLink(room[0]);
        await push(1, { additions: [waiting] }, "", generateRoomKey(), 2);
        store.setSequence(1);
        store.setRevision(roomRevision([room[0], waiting]));

        assert.equal(syncModule.hasHeldLinks(), true);
        assert.deepEqual(syncModule.render()?.links, [room[0]]);
    });

    it("render() takes a held removal as the room's: the link it removes no longer counts", async () => {
        setup(new MockTransport());
        store.putLink(room[0]);
        store.putLink(room[1]);
        await push(1, { removals: [room[1]] }, "", generateRoomKey(), 2);
        store.setSequence(1);
        store.setRevision(roomRevision([room[0]]));

        assert.equal(syncModule.hasHeldLinks(), true);
        assert.notEqual(syncModule.render(), null);
    });

    it("a member with a cursor whose mirror is short re-renders, paged, and then answers the whole room", async () => {
        const revision = roomRevision(room);
        const transport = roomServer(await roomBatches(), 3745, revision);
        store.putLink(room[0]);
        store.putLink(room[3]);
        store.setSequence(3745);
        store.setRevision(revision);

        await syncModule.catchUp();
        await syncModule._awaitRenderRetryForTests();

        assert.equal(renders(transport), 3, "five batches in pages of two");
        assert.equal(store.getRenderProgress(), null, "the heal render finished");
        assert.equal(store.getSequence(), 3745);
        assert.deepEqual(
            store.allLinks().links.map((l) => l.data.source).sort(),
            room.map((l) => l.data.source).sort(),
        );
        assert.deepEqual(
            emitCounts("additions"),
            new Map([["room-2", 1], ["room-3", 1], ["room-5", 1]]),
            "only the links the mirror lacked reach the executor",
        );
        assert.equal(syncModule.render()?.links.length, 5);

        // Healed: later catch-ups only tail.
        await syncModule.catchUp();
        await syncModule._awaitRenderRetryForTests();
        assert.equal(renders(transport), 3);
    });

    it("a complete mirror does not re-render", async () => {
        const revision = roomRevision(room);
        const transport = roomServer(await roomBatches(), 3745, revision);
        for (const link of room) store.putLink(link);
        store.setSequence(3745);
        store.setRevision(revision);

        await syncModule.catchUp();
        await syncModule._awaitRenderRetryForTests();

        assert.equal(renders(transport), 0);
        assert.equal(syncModule.render()?.links.length, 5);
    });

    it("heals at most once per start: a mismatch the render does not fix stays unknown, without a render loop", async () => {
        // The server counts a link no member can open: no render fixes the mirror.
        const lost = makeLink({ source: "spoiled" });
        const revision = roomRevision([...room, lost]);
        const transport = roomServer([...(await roomBatches()), spoiled(await renderBatch(6, [lost]))], 3745, revision);
        store.putLink(room[0]);
        store.setSequence(3745);
        store.setRevision(revision);

        for (let i = 0; i < 3; i++) {
            await syncModule.catchUp();
            await syncModule._awaitRenderRetryForTests();
        }

        assert.equal(renders(transport), 3, "one heal render (three pages), not one per catch-up");
        assert.equal(store.getRenderProgress(), null);
        assert.equal(store.allLinks().links.length, 5);
        assert.equal(syncModule.render(), null, "still short of the room's revision: unknown");
    });
});

// ---------------------------------------------------------------------------
// missing(): which of these links does the room lack?
// ---------------------------------------------------------------------------

describe("sync: missing() answers the links the store lacks, only when the store is the room", () => {
    const room = [1, 2, 3].map((i) => makeLink({ source: `room-${i}` }));
    const absent = makeLink({ source: "absent" });

    /** The store is the room: `links` stored, the revision theirs. */
    function roomStore(links: LinkExpression[]): CountingStorage {
        setup(new MockTransport());
        const storage = new CountingStorage();
        initAdapters({ storage });
        for (const link of links) store.putLink(link);
        store.setSequence(9);
        store.setRevision(roomRevision(links));
        return storage;
    }

    class CountingStorage extends MockStorage {
        listings = 0;
        listKeys(prefix?: string): string[] {
            this.listings++;
            return super.listKeys(prefix);
        }
    }

    it("answers the links the store lacks, and lists no keys to answer", () => {
        const storage = roomStore(room);
        assert.deepEqual(syncModule.missing([room[0], absent, room[2]]), [absent]);

        storage.listings = 0;
        for (let i = 0; i < 3; i++) {
            assert.deepEqual(syncModule.missing([...room, absent]), [absent]);
        }
        assert.deepEqual(syncModule.missing([]), []);
        assert.equal(storage.listings, 0, "a call reads the links it is asked about, not the store");
    });

    it("is unknown (null) while a render is stored, and when the store is short or has no revision", () => {
        roomStore(room);
        store.setRenderProgress({ upto: null, next: null, page: 0 });
        assert.equal(syncModule.missing([absent]), null, "bootstrapping");
        store.clearRender();
        assert.deepEqual(syncModule.missing([absent]), [absent]);

        store.setRevision(roomRevision([...room, absent]));
        assert.equal(syncModule.missing([absent]), null, "the store is short of the room");

        setup(new MockTransport());
        assert.equal(syncModule.missing([absent]), null, "no revision yet");
    });

    it("matches a link with an empty predicate to the same link without one, both ways", () => {
        const empty = makeLink({ source: "empty", predicate: "" });
        const none = makeLink({ source: "none", predicate: undefined });
        roomStore([empty, none]);

        const asNone = { ...empty, data: { ...empty.data, predicate: undefined } };
        const asNull = { ...empty, data: { ...empty.data, predicate: null as unknown as string } };
        const asEmpty = { ...none, data: { ...none.data, predicate: "" } };
        assert.deepEqual(syncModule.missing([empty, none, asNone, asNull, asEmpty]), []);

        const other = makeLink({ source: "other", predicate: "" });
        assert.deepEqual(syncModule.missing([other]), [other], "a link the store lacks under either form");
    });
});
