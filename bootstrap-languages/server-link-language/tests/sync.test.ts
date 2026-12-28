/**
 * Tests for src/sync.ts: the single inbound path, which MUST call emitDiff
 * for every inbound link (see the "CRITICAL RULE" note in src/sync.ts), must
 * apply each log entry once and in order, and must not lose a link it cannot
 * decrypt yet. The language holds no link: the tests check what reaches the
 * executor (`executorView`, the emitted diffs replayed) against what the room
 * holds (`FakeLinkServer.live`).
 */

import { describe, it } from "node:test";
import assert from "node:assert/strict";

import type { RoomConfig } from "../src/adapters.js";
import { initAdapters, resetAdapters } from "../src/adapters.js";
import * as store from "../src/store.js";
import * as syncModule from "../src/sync.js";
import { base64ToBytes, bytesToBase64, generateRoomKey, openBatch, sealBatch, wireLinkHash, type KeyRing } from "../src/encryption.js";
import type { Entry, LinkExpression, PerspectiveDiff } from "../src/types.js";
import { EMPTY_REVISION, FakeLinkServer, MockStorage, MockTransport, jsonResponse } from "./fake-link-server.js";

// ---------------------------------------------------------------------------
// Harness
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

function manyLinks(n: number, prefix = "s"): LinkExpression[] {
    return Array.from({ length: n }, (_, i) => makeLink({ source: `${prefix}-${i}` }));
}

/** The room key `setup()` gives the agent: every room is E2E, so a member holding its key is the normal state. */
const TEST_KEY = generateRoomKey();

let emittedDiffs: PerspectiveDiff[];
let syncStates: string[];
let keyRing: KeyRing | null;
let storage: MockStorage;

interface Harness {
    transport: MockTransport;
    server: FakeLinkServer;
}

function setup(deps: Partial<Parameters<typeof syncModule.initSync>[0]> = {}): Harness {
    resetAdapters();
    syncModule._resetSyncStateForTests();
    const transport = new MockTransport();
    const server = new FakeLinkServer(transport);
    storage = new MockStorage();
    initAdapters({ storage, transport, config });
    emittedDiffs = [];
    syncStates = [];
    keyRing = new Map([[1, TEST_KEY]]);
    syncModule.initSync({
        config,
        getToken: async () => "test-token",
        emitDiff: (diff) => emittedDiffs.push(diff),
        emitSyncState: (state) => syncStates.push(state),
        getKeyRing: () => keyRing,
        ...deps,
    });
    return { transport, server };
}

/** What the executor holds after every emitted diff, by link hash. */
async function executorView(): Promise<string[]> {
    const view = new Set<string>();
    for (const diff of emittedDiffs) {
        for (const link of diff.additions) view.add(await wireLinkHash(link));
        for (const link of diff.removals) view.delete(await wireLinkHash(link));
    }
    return [...view].sort();
}

function roomView(server: FakeLinkServer): string[] {
    return [...server.live.keys()].sort();
}

const hashesOf = async (links: LinkExpression[]) => (await Promise.all(links.map(wireLinkHash))).sort();
const nothing: PerspectiveDiff = { additions: [], removals: [] };

/** `entry` with its ciphertext altered, so the key it names does not open it (an AES-GCM tag failure). */
function spoiled(entry: Entry): Entry {
    const bytes = base64ToBytes(entry.batch.ciphertext);
    bytes[0] ^= 0xff;
    return { ...entry, batch: { ...entry.batch, ciphertext: bytesToBase64(bytes) } };
}

/** Puts the cursor where a member that applied the room up to `sequence` has it. */
function cursorAt(server: FakeLinkServer, sequence: number): void {
    store.setCursor({ sequence, revision: server.revisionAt(sequence) });
}

// ---------------------------------------------------------------------------
// The inbound path
// ---------------------------------------------------------------------------

describe("sync: receivePush (the emitPerspectiveDiff trap)", () => {
    it("emits the next entry's links, moves the cursor to its sequence and revision, and stores no link", async () => {
        const { server } = setup();
        const link = makeLink();
        cursorAt(server, 0);
        const entry = await server.commit({ additions: [link] }, TEST_KEY);

        await syncModule.receivePush(entry);

        assert.deepEqual(emittedDiffs, [{ additions: [link], removals: [] }]);
        assert.deepEqual(store.getCursor(), { sequence: 1, revision: entry.revision });
        assert.deepEqual(storage.listKeys(""), ["cursor"], "the language keeps its cursor, no link");
    });

    it("a push ahead of the next entry starts a pull, which brings the entries between in order", { timeout: 5_000 }, async () => {
        const { server, transport } = setup();
        cursorAt(server, 0);
        const link = makeLink({ source: "added-then-removed" });
        await server.commit({ additions: [link] }, TEST_KEY);
        await server.commit({ removals: [link] }, TEST_KEY);
        const third = await server.commit({ additions: [makeLink({ source: "third" })] }, TEST_KEY);
        let pulled!: () => void;
        const pullStarted = new Promise<void>((resolve) => (pulled = resolve));
        const fetch = transport.fetch.bind(transport);
        transport.fetch = (url, method, headers, body) => {
            if (new URL(url).pathname.endsWith("/sync")) pulled();
            return fetch(url, method, headers, body);
        };

        await syncModule.receivePush(third); // entries 1 and 2 come first: it starts a pull
        await pullStarted; // the push's own pull: the test fails on its timeout without it
        await syncModule.catchUp(); // joins that pull

        assert.equal(new URL(transport.callsTo("/sync")[0].url).search, "?since=0");
        assert.equal(store.cursorSequence(), 3);
        assert.deepEqual(await executorView(), roomView(server));
        assert.deepEqual(emittedDiffs[1].removals, [link], "the removal follows the add");
    });

    it("an emit that throws leaves the cursor, so the entry applies again", async () => {
        let fail = true;
        const { server } = setup({
            emitDiff: (diff) => {
                if (fail) throw new Error("executor gone");
                emittedDiffs.push(diff);
            },
        });
        cursorAt(server, 0);
        const link = makeLink();
        const entry = await server.commit({ additions: [link] }, TEST_KEY);

        await assert.rejects(() => syncModule.receivePush(entry), /executor gone/);
        assert.equal(store.cursorSequence(), 0);

        fail = false;
        await syncModule.receivePush(entry);
        assert.deepEqual(emittedDiffs, [{ additions: [link], removals: [] }]);
        assert.equal(store.cursorSequence(), 1);
    });

    it("a push at or below the cursor is ignored, so it cannot re-add a link a later entry removed", async () => {
        const { server } = setup();
        const link = makeLink();
        const added = await server.commit({ additions: [link] }, TEST_KEY);
        await server.commit({ removals: [link] }, TEST_KEY);
        cursorAt(server, 2);

        await syncModule.receivePush(added);
        assert.deepEqual(emittedDiffs, []);
        assert.deepEqual(store.getCursor(), { sequence: 2, revision: server.revisionAt(2) });
    });

    it("a removal emits the removed link from its own batch: no stored copy is needed", async () => {
        const { server } = setup();
        const link = makeLink({ source: "removed-by-another-batch" });
        cursorAt(server, 0);
        await syncModule.receivePush(await server.commit({ additions: [link] }, TEST_KEY));
        await syncModule.receivePush(await server.commit({ removals: [link] }, TEST_KEY));

        assert.deepEqual(emittedDiffs, [{ additions: [link], removals: [] }, { additions: [], removals: [link] }]);
        assert.deepEqual(await executorView(), []);
    });

    it("emits only the links the entry's hash lists name: the server keeps only the part that changed", async () => {
        const { server } = setup();
        const kept = makeLink({ source: "already-in-room" });
        const fresh = makeLink({ source: "fresh" });
        await server.commit({ additions: [kept] }, TEST_KEY);
        cursorAt(server, 1);
        const entry = await server.commit({ additions: [kept, fresh] }, TEST_KEY);
        assert.deepEqual(entry.added, [await wireLinkHash(fresh)]);

        await syncModule.receivePush(entry);
        assert.deepEqual(emittedDiffs, [{ additions: [fresh], removals: [] }]);
    });

    it("entries that arrive together are applied in arrival order, though the first takes longer to open", async () => {
        const { server } = setup();
        cursorAt(server, 0);
        const link = makeLink({ source: "added-then-removed" });
        // A big first batch takes longer to decompress than the small second one.
        const first = await server.commit({ additions: [link, ...manyLinks(2000, "bulk")] }, TEST_KEY);
        const second = await server.commit({ removals: [link] }, TEST_KEY);

        await Promise.all([syncModule.receivePush(first), syncModule.receivePush(second)]);

        assert.equal(store.cursorSequence(), 2);
        assert.deepEqual(await executorView(), roomView(server), "the removal at 2 came after the add at 1");
    });

    it("skips an entry that is not a batch commit, a per-link diff included, and still moves the cursor", async () => {
        const { server } = setup();
        cursorAt(server, 4);
        const plain = makeLink({ source: "injected" }); // plaintext: what a server, not a member, could add

        await syncModule.receivePush({ additions: [plain], removals: [], sequence: 5, revision: "f".repeat(64) });

        assert.deepEqual(emittedDiffs, []);
        assert.deepEqual(store.heldEntries(), [], "nothing is held for a key either");
        assert.equal(store.cursorSequence(), 5);
    });

    it("ignores a push without a sequence and a revision", async () => {
        const { server } = setup();
        cursorAt(server, 0);
        const entry = await server.commit({ additions: [makeLink()] }, TEST_KEY);
        const { sequence: _, ...noSequence } = entry;

        await syncModule.receivePush(noSequence);
        assert.deepEqual(emittedDiffs, []);
        assert.equal(store.cursorSequence(), 0);
    });

    it("a removal in a batch under a later key version removes the link a batch under an earlier one added", async () => {
        const { server } = setup();
        const rk2 = generateRoomKey();
        keyRing = new Map([[1, TEST_KEY], [2, rk2]]);
        const link = makeLink({ source: "will-be-removed" });
        cursorAt(server, 0);

        await syncModule.receivePush(await server.commit({ additions: [link] }, TEST_KEY, 1));
        await syncModule.receivePush(await server.commit({ removals: [link] }, rk2, 2));

        assert.deepEqual(await executorView(), [], "the removal matches by link hash, not by key version");
    });
});

// ---------------------------------------------------------------------------
// Held entries
// ---------------------------------------------------------------------------

describe("sync: an entry no key opens yet is held, then read again", () => {
    it("holds an entry without a key: the cursor moves, the sequence and key version are kept, nothing is emitted", async () => {
        const { server } = setup();
        keyRing = null; // a freshly joined member awaiting a key grant
        cursorAt(server, 0);
        const entry = await server.commit({ additions: [makeLink()] }, TEST_KEY);

        await syncModule.receivePush(entry);

        assert.equal(store.cursorSequence(), 1, "the cursor moves: the entry is held, not lost");
        assert.deepEqual(store.heldEntries(), [{ sequence: 1, keyVersion: 1 }]);
        assert.deepEqual(emittedDiffs, []);
        assert.deepEqual(storage.listKeys("").sort(), ["cursor", "held/1"], "no batch and no link is kept");
    });

    it("reads a held entry again once its key arrives, and emits it", async () => {
        const { server } = setup();
        const rk2 = generateRoomKey();
        const link = makeLink({ source: "wrong-version" });
        cursorAt(server, 0);
        await syncModule.receivePush(await server.commit({ additions: [link] }, rk2, 2)); // the ring only has 1

        await syncModule.catchUp();
        assert.deepEqual(emittedDiffs, [], "version 1 does not open it");
        assert.deepEqual(store.heldEntries(), [{ sequence: 1, keyVersion: 2 }]);

        keyRing = new Map([[1, TEST_KEY], [2, rk2]]);
        await syncModule.catchUp();
        assert.deepEqual(emittedDiffs, [{ additions: [link], removals: [] }]);
        assert.deepEqual(store.heldEntries(), []);
    });

    it("a held entry whose emit throws stays held for the next retry", async () => {
        let fail = true;
        const { server } = setup({
            emitDiff: (diff) => {
                if (fail) throw new Error("executor gone");
                emittedDiffs.push(diff);
            },
        });
        keyRing = null;
        cursorAt(server, 0);
        const link = makeLink();
        await syncModule.receivePush(await server.commit({ additions: [link] }, TEST_KEY));
        keyRing = new Map([[1, TEST_KEY]]);

        await assert.rejects(() => syncModule.catchUp(), /executor gone/);
        assert.deepEqual(store.heldEntries(), [{ sequence: 1, keyVersion: 1 }]);

        fail = false;
        await syncModule.catchUp();
        assert.deepEqual(emittedDiffs, [{ additions: [link], removals: [] }]);
        assert.deepEqual(store.heldEntries(), []);
    });

    it("a held entry's links emit only what still holds: an addition a later entry removed, or a removal a later entry undid, does not", async () => {
        const { server } = setup();
        const rk2 = generateRoomKey();
        const removedLater = makeLink({ source: "removed-later" });
        const readded = makeLink({ source: "re-added" });
        const stays = makeLink({ source: "stays" });
        const goneForGood = makeLink({ source: "gone-for-good" });
        await server.commit({ additions: [readded, goneForGood] }, TEST_KEY);
        cursorAt(server, 1);

        // Held: entry 2 under version 2 adds two links and removes two.
        await syncModule.receivePush(
            await server.commit({ additions: [removedLater, stays], removals: [readded, goneForGood] }, rk2, 2),
        );
        // Opened: entry 3 removes one of its additions, entry 4 re-adds one of its removals.
        await syncModule.receivePush(await server.commit({ removals: [removedLater] }, TEST_KEY));
        await syncModule.receivePush(await server.commit({ additions: [readded] }, TEST_KEY));

        keyRing = new Map([[1, TEST_KEY], [2, rk2]]);
        const before = emittedDiffs.length;
        await syncModule.catchUp();

        assert.deepEqual(emittedDiffs.slice(before), [{ additions: [stays], removals: [goneForGood] }]);
        assert.deepEqual(store.heldEntries(), []);
    });

    it("a held entry no key opens is released without links; the held entries around it are emitted", async () => {
        const { server, transport } = setup();
        keyRing = null;
        cursorAt(server, 0);
        const [a, b] = [makeLink({ source: "a" }), makeLink({ source: "b" })];
        await syncModule.receivePush(await server.commit({ additions: [a] }, TEST_KEY));
        await syncModule.receivePush(await server.commit({ additions: [makeLink({ source: "spoiled" })] }, TEST_KEY));
        await syncModule.receivePush(await server.commit({ additions: [b] }, TEST_KEY));
        assert.equal(store.heldEntries().length, 3);
        server.log[1] = spoiled(server.log[1]);

        keyRing = new Map([[1, TEST_KEY]]);
        await syncModule.catchUp();

        assert.deepEqual(emittedDiffs.flatMap((diff) => diff.additions), [a, b]);
        assert.deepEqual(store.heldEntries(), []);
        assert.equal(transport.callsTo("/missing").length, 1, "one /missing for the page");
    });

    it("reads held entries a /sync page at a time, from the lowest held entry", async () => {
        const { server, transport } = setup();
        server.pageEntries = 2;
        keyRing = null;
        cursorAt(server, 0);
        const links = manyLinks(6, "held");
        for (const link of links) await syncModule.receivePush(await server.commit({ additions: [link] }, TEST_KEY));
        assert.equal(store.heldEntries().length, 6);

        keyRing = new Map([[1, TEST_KEY]]);
        await syncModule.catchUp();

        assert.deepEqual(await hashesOf(emittedDiffs.flatMap((diff) => diff.additions)), await hashesOf(links));
        assert.deepEqual(
            transport.callsTo("/sync").map((c) => new URL(c.url).searchParams.get("since")),
            ["6", "0", "2", "4"],
        );
        assert.deepEqual(store.heldEntries(), []);
    });

    it("a pull re-reads the key ring while entries are held, and emits them once a key opens them", async () => {
        let refreshed = 0;
        const { server } = setup({
            refreshKeyRing: async () => {
                refreshed++;
                keyRing = new Map([[1, TEST_KEY]]);
            },
        });
        keyRing = null;
        cursorAt(server, 0);
        const link = makeLink();
        await server.commit({ additions: [link] }, TEST_KEY);

        await syncModule.catchUp();

        assert.equal(refreshed, 1);
        assert.deepEqual(await executorView(), [await wireLinkHash(link)]);
        assert.deepEqual(store.heldEntries(), []);
    });

    it("a pull does not re-read the key ring when no entry is held", async () => {
        let refreshed = 0;
        const { server } = setup({ refreshKeyRing: async () => { refreshed++; } });
        cursorAt(server, 0);
        await server.commit({ additions: [makeLink()] }, TEST_KEY);

        await syncModule.catchUp();
        assert.equal(refreshed, 0);
    });

    it("an entry applied while /missing answers leaves the held entries held, and the next retry decides them on the room's present state", async () => {
        const { server, transport } = setup();
        const rk2 = generateRoomKey();
        const link = makeLink({ source: "re-added-meanwhile" });
        await server.commit({ additions: [link] }, TEST_KEY);
        cursorAt(server, 1);
        await syncModule.receivePush(await server.commit({ removals: [link] }, rk2, 2)); // held
        emittedDiffs = [{ additions: [link], removals: [] }]; // the executor holds what entry 1 added

        // The room answers at sequence 2 (the link is absent); before the answer
        // arrives, entry 3 adds the link again and is applied.
        let raced = false;
        transport.route(
            (url, m) => m === "POST" && new URL(url).pathname.endsWith("/missing"),
            async (_url, _m, body) => {
                const { hashes } = JSON.parse(body) as { hashes: string[] };
                const answer = { missing: hashes.filter((h) => !server.live.has(h)), sequence: server.head().sequence };
                if (!raced) {
                    raced = true;
                    await syncModule.receivePush(await server.commit({ additions: [link] }, TEST_KEY));
                }
                return jsonResponse(answer);
            },
        );
        keyRing = new Map([[1, TEST_KEY], [2, rk2]]);

        await syncModule.catchUp();
        assert.equal(emittedDiffs.length, 2, "only entry 3's addition: the answer is older than the cursor");
        assert.deepEqual(store.heldEntries(), [{ sequence: 2, keyVersion: 2 }]);
        await syncModule.catchUp();
        assert.equal(emittedDiffs.length, 2, "the room holds the link again: its removal is not emitted");
        assert.deepEqual(store.heldEntries(), []);
        assert.deepEqual(await executorView(), roomView(server));
        assert.deepEqual(await executorView(), [await wireLinkHash(link)]);
    });

    it("a pull asked for while a held retry's /missing is out runs after it: its data reset keeps the hold its render made at the same sequence", async () => {
        const { server, transport } = setup();
        const [rk2, rk3] = [generateRoomKey(), generateRoomKey()];
        const stale = makeLink({ source: "before-reset" });
        cursorAt(server, 0);
        await syncModule.receivePush(await server.commit({ additions: [makeLink({ source: "a" })] }, TEST_KEY));
        await syncModule.receivePush(await server.commit({ additions: [stale] }, rk2, 2)); // held at 2
        await syncModule.receivePush(await server.commit({ additions: [makeLink({ source: "c" })] }, TEST_KEY));
        keyRing = new Map([[1, TEST_KEY], [2, rk2]]);

        // While the retry's /missing is out, the server loses its data and
        // gets two new entries, and a pull is asked for. It runs after the
        // retry: it renders the room again and holds the new entry 2, under a
        // key version this member lacks.
        let second: Promise<void> | null = null;
        const fresh = makeLink({ source: "after-reset" });
        transport.route(
            (url, m) => m === "POST" && new URL(url).pathname.endsWith("/missing") && second === null,
            async (_url, _m, body) => {
                server.wipe();
                await server.commit({ additions: [makeLink({ source: "x" })] }, TEST_KEY);
                await server.commit({ additions: [stale, fresh] }, rk3, 3);
                second = syncModule.catchUp();
                const { hashes } = JSON.parse(body) as { hashes: string[] };
                return jsonResponse({ missing: hashes.filter((h) => !server.live.has(h)), sequence: server.head().sequence });
            },
        );
        emittedDiffs = [];

        await syncModule.catchUp();
        await second;

        assert.ok(second, "a pull was asked for during the retry");
        assert.equal(transport.callsTo("/render").length, 1, "the second pull found the reset and rendered the room again");
        assert.deepEqual(store.heldEntries(), [{ sequence: 2, keyVersion: 3 }], "the new hold waits for key version 3");
        assert.deepEqual(emittedDiffs.flatMap((diff) => diff.additions), [makeLink({ source: "x" })], "only the new render's entry 1");
    });

    it("an applied entry and a retried held entry hash each of their links once, with the native SHA-256", async (t) => {
        const { server } = setup();
        const rk2 = generateRoomKey();
        const held = Array.from({ length: 5 }, (_, i) => makeLink({ source: `held-${i}` }));
        const pushed = Array.from({ length: 3 }, (_, i) => makeLink({ source: `pushed-${i}` }));
        cursorAt(server, 0);
        const heldEntry = await server.commit({ additions: held }, rk2, 2);
        const pushedEntry = await server.commit({ additions: pushed }, TEST_KEY);
        const digest = t.mock.method(crypto.subtle, "digest");

        await syncModule.receivePush(heldEntry);
        assert.deepEqual(store.heldEntries(), [{ sequence: 1, keyVersion: 2 }]);
        await syncModule.receivePush(pushedEntry);
        assert.equal(digest.mock.callCount(), pushed.length, "the applied entry: one hash a link");

        keyRing = new Map([[1, TEST_KEY], [2, rk2]]);
        await syncModule.catchUp();
        assert.equal(digest.mock.callCount(), pushed.length + held.length, "the retried entry: one hash a link");
        digest.mock.restore();
        assert.deepEqual(store.heldEntries(), []);
        assert.deepEqual(await executorView(), await hashesOf([...held, ...pushed]));
    });

    it("a held entry the log no longer has is released", async () => {
        const { server } = setup();
        cursorAt(server, 0);
        store.hold(7, 1);

        await syncModule.catchUp();
        assert.deepEqual(emittedDiffs, []);
        assert.deepEqual(store.heldEntries(), []);
    });
});

// ---------------------------------------------------------------------------
// commit
// ---------------------------------------------------------------------------

describe("sync: commit", () => {
    it("refuses to commit without a key ring, and posts nothing: there is no plaintext mode", async () => {
        const { transport } = setup();
        keyRing = null;

        await assert.rejects(
            () => syncModule.commit({ additions: [makeLink()], removals: [makeLink({ source: "gone" })] }),
            /no room key/,
        );
        assert.deepEqual(transport.calls, []);
    });

    it("refuses to commit with an empty key ring", async () => {
        const { transport } = setup();
        keyRing = new Map();

        await assert.rejects(() => syncModule.commit({ additions: [makeLink()], removals: [] }), /no room key/);
        assert.deepEqual(transport.calls, []);
    });

    it("posts one batch sealed with the newest key: the hashes in the clear, the links only inside", async () => {
        const { transport } = setup();
        const rk2 = generateRoomKey();
        keyRing = new Map([[1, TEST_KEY], [2, rk2]]);
        const added = [makeLink({ source: "secret-a" }), makeLink({ source: "secret-b" })];
        const removed = makeLink({ source: "secret-gone" });

        await syncModule.commit({ additions: added, removals: [removed] });

        const posted = JSON.parse(transport.callsTo("/commit")[0].body);
        assert.deepEqual(Object.keys(posted).sort(), ["added", "batch", "removed"]);
        assert.deepEqual(Object.keys(posted.batch).sort(), ["ciphertext", "key_version", "nonce"]);
        assert.equal(posted.batch.key_version, 2);
        assert.deepEqual(posted.added, await Promise.all(added.map(wireLinkHash)));
        assert.deepEqual(posted.removed, [await wireLinkHash(removed)]);
        assert.ok(!JSON.stringify(posted).includes("secret"), "no link field travels in the clear");
        assert.deepEqual(await openBatch(posted.batch, keyRing), { additions: added, removals: [removed] });
    });

    it("a rate-limited commit waits as long as the server asks and is sent once more: the executor sees it accepted", async (t) => {
        const { transport, server } = setup();
        cursorAt(server, 0);
        let limited = 0;
        let answered429!: () => void;
        const limitedOnce = new Promise<void>((resolve) => (answered429 = resolve));
        transport.route(
            (url, m) => m === "POST" && new URL(url).pathname.endsWith("/commit") && limited === 0,
            () => {
                limited++;
                answered429();
                return jsonResponse({ error: "rate limit exceeded", retryAfterSec: 2 }, 429);
            },
        );
        t.mock.timers.enable({ apis: ["setTimeout"] });

        const done = syncModule.commit({ additions: [makeLink()], removals: [] });
        await limitedOnce;
        await new Promise((resolve) => setImmediate(resolve)); // the commit has started its wait
        t.mock.timers.tick(1_999);
        await new Promise((resolve) => setImmediate(resolve));
        assert.equal(transport.callsTo("/commit").length, 1, "no resend before the wait the server asked for");
        t.mock.timers.tick(1);
        await done;

        assert.equal(transport.callsTo("/commit").length, 2);
        assert.equal(server.log.length, 1, "the resend is in the room's log");
    });

    it("a commit the server does not accept rejects and writes nothing: the executor's retry is its only send", async () => {
        const { transport, server } = setup();
        cursorAt(server, 0);
        transport.route((url) => url.endsWith("/commit"), () => jsonResponse({ error: "down" }, 500));

        await assert.rejects(() => syncModule.commit({ additions: [makeLink()], removals: [] }));
        assert.deepEqual(storage.listKeys(""), ["cursor"]);
        assert.deepEqual(store.getCursor(), { sequence: 0, revision: EMPTY_REVISION });
    });

    it("an accepted commit stores no link, emits nothing and leaves the cursor: the pull reads our own entry back, harmlessly", async () => {
        const { server } = setup();
        cursorAt(server, 0);
        const ours = makeLink({ source: "ours" });

        await syncModule.commit({ additions: [ours], removals: [] });

        assert.deepEqual(emittedDiffs, []);
        assert.deepEqual(storage.listKeys(""), ["cursor"]);
        assert.equal(store.cursorSequence(), 0, "entry 1, ours, is still to apply");

        await syncModule.catchUp();
        assert.deepEqual(store.getCursor(), server.head());
        assert.deepEqual(emittedDiffs, [{ additions: [ours], removals: [] }], "the executor already holds it: it changes nothing");
    });

    it("a commit the server puts after entries the pull applied while the POST was out is applied too: the room's log is the order", async () => {
        const { server, transport } = setup();
        cursorAt(server, 0);
        const link = makeLink({ source: "added-removed-added" });
        // Another member adds the link at 1 and removes it at 2. This member
        // adds it too; while its POST is out, the pull applies 1 and 2, and
        // the server puts our commit at 3, which adds the link again.
        await server.commit({ additions: [link] }, TEST_KEY);
        await server.commit({ removals: [link] }, TEST_KEY);
        transport.route(
            (url, m) => m === "POST" && new URL(url).pathname.endsWith("/commit"),
            async (_url, _m, body) => {
                await syncModule.catchUp();
                const entry = server.append(JSON.parse(body));
                return jsonResponse(entry ? { sequence: entry.sequence, revision: entry.revision } : {});
            },
        );

        await syncModule.commit({ additions: [link], removals: [] });
        assert.equal(store.cursorSequence(), 2);
        await syncModule.catchUp();

        assert.deepEqual(store.getCursor(), server.head());
        assert.deepEqual(roomView(server), [await wireLinkHash(link)]);
        assert.deepEqual(await executorView(), roomView(server), "entry 3 restores the link entry 2 removed");
    });
});

// ---------------------------------------------------------------------------
// The pull: render, tail, reset
// ---------------------------------------------------------------------------

describe("sync: the pull", () => {
    it("a fresh member renders the room in pages pinned at the head, then sets the cursor to it", async () => {
        const { server, transport } = setup();
        server.pageEntries = 2;
        const links = manyLinks(5);
        for (const link of links) await server.commit({ additions: [link] }, TEST_KEY);

        await syncModule.catchUp();

        assert.deepEqual(
            transport.callsTo("/render").map((c) => new URL(c.url).search),
            ["?after=0", "?after=2&upto=5", "?after=4&upto=5"],
        );
        assert.deepEqual(store.getCursor(), server.head());
        assert.deepEqual(await executorView(), roomView(server));
        assert.deepEqual(syncStates.at(-1), "Synced");
    });

    it("the render emits only the links the room still holds", async () => {
        const { server } = setup();
        const [kept, removed] = [makeLink({ source: "kept" }), makeLink({ source: "removed" })];
        await server.commit({ additions: [kept, removed] }, TEST_KEY);
        await server.commit({ removals: [removed] }, TEST_KEY);
        await server.commit({ additions: [makeLink({ source: "dead" })] }, TEST_KEY);
        await server.commit({ removals: [makeLink({ source: "dead" })] }, TEST_KEY);

        await syncModule.catchUp();

        assert.deepEqual(emittedDiffs, [{ additions: [kept], removals: [] }]);
        assert.deepEqual(store.getCursor(), server.head(), "the cursor is the head, past the entries the render left out");
    });

    it("a render of an empty room sets the cursor to 0 and the empty revision, and the next pull tails", async () => {
        const { transport } = setup();

        await syncModule.catchUp();
        assert.deepEqual(store.getCursor(), { sequence: 0, revision: EMPTY_REVISION });

        await syncModule.catchUp();
        assert.equal(transport.callsTo("/render").length, 1);
    });

    it("a render cut off after its first page resumes from /sync at the cursor, and the executor ends with the room", async () => {
        const { server, transport } = setup();
        server.pageEntries = 2;
        const links = manyLinks(6);
        for (const link of links) await server.commit({ additions: [link] }, TEST_KEY);
        await server.commit({ removals: [links[1], links[4]] }, TEST_KEY);
        // The first /render page reaches the server; every later one fails.
        let renders = 0;
        transport.route(
            (url) => new URL(url).pathname.endsWith("/render") && renders++ >= 1,
            () => jsonResponse({ error: "down" }, 500),
        );

        await assert.rejects(() => syncModule.catchUp());
        assert.equal(store.cursorSequence(), 3, "the first page's entries moved the cursor");

        await syncModule.catchUp();
        assert.equal(transport.callsTo("/render").length, 2, "no render again: the cursor is above 0");
        assert.deepEqual(store.getCursor(), server.head());
        assert.deepEqual(await executorView(), roomView(server));
    });

    it("a push that arrives while a render runs applies nothing: the tail after the render brings it, so a later removal is not lost", async () => {
        const { server, transport } = setup();
        const link = makeLink({ source: "added-then-removed" });
        const added = await server.commit({ additions: [link] }, TEST_KEY);
        const removed = await server.commit({ removals: [link] }, TEST_KEY);
        // Entry 1 is pushed while the /render page is out. The page is pinned
        // at 2, where the room no longer holds the link: it has no entry.
        transport.route(
            (url) => new URL(url).pathname.endsWith("/render"),
            async () => {
                await syncModule.receivePush(added);
                return jsonResponse({ entries: [], next: null, upto: 2, revision: server.revisionAt(2) });
            },
        );

        await syncModule.catchUp();
        await syncModule.receivePush(removed);

        assert.deepEqual(store.getCursor(), server.head());
        assert.deepEqual(await executorView(), roomView(server), "the executor does not keep the removed link");
    });

    it("a member with a cursor sends no /render: it tails /sync from its cursor, page by page", async () => {
        const { server, transport } = setup();
        server.pageEntries = 2;
        for (const link of manyLinks(5)) await server.commit({ additions: [link] }, TEST_KEY);
        cursorAt(server, 1);

        await syncModule.catchUp();

        assert.equal(transport.callsTo("/render").length, 0);
        assert.deepEqual(
            transport.callsTo("/sync").map((c) => new URL(c.url).searchParams.get("since")),
            ["1", "3"],
        );
        assert.deepEqual(store.getCursor(), server.head());
    });

    it("is idempotent: a second pull against an unchanged room emits nothing", async () => {
        const { server } = setup();
        for (const link of manyLinks(3)) await server.commit({ additions: [link] }, TEST_KEY);

        await syncModule.catchUp();
        const first = emittedDiffs.length;
        await syncModule.catchUp();
        assert.equal(emittedDiffs.length, first);
    });

    it("a pull emits each entry's links as one diff and keeps none: a room of any size never passes through one call", async () => {
        const { server } = setup();
        server.pageEntries = 2;
        const batches = [manyLinks(3, "a"), manyLinks(4, "b"), manyLinks(5, "c")];
        for (const links of batches) await server.commit({ additions: links }, TEST_KEY);

        assert.equal(await syncModule.catchUp(), undefined, "the pull hands back no links");
        assert.equal(await syncModule.performSync().then((diff) => diff.additions.length), 0);

        assert.deepEqual(emittedDiffs, batches.map((links) => ({ additions: links, removals: [] })));
    });

    it("a pull asked for while one is out joins it and runs once more, so it sees an entry committed meanwhile", async () => {
        const { server, transport } = setup();
        cursorAt(server, 0);
        const late = makeLink({ source: "late" });
        let release!: () => void;
        const gate = new Promise<void>((resolve) => { release = resolve; });
        let first = true;
        transport.route(
            (url) => new URL(url).pathname.endsWith("/sync") && first,
            async () => {
                first = false;
                await gate;
                return jsonResponse({ entries: [], sequence: 0, next: null });
            },
        );

        const a = syncModule.catchUp();
        await server.commit({ additions: [late] }, TEST_KEY);
        const b = syncModule.catchUp();
        release();
        await Promise.all([a, b]);

        assert.deepEqual(await executorView(), [await wireLinkHash(late)]);
    });

    it("a pull asked for while one is out runs once more when the first fails, and both callers settle from that run", async () => {
        const { server, transport } = setup();
        cursorAt(server, 0);
        const late = makeLink({ source: "late" });
        let release!: () => void;
        const gate = new Promise<void>((resolve) => { release = resolve; });
        let first = true;
        transport.route(
            (url) => new URL(url).pathname.endsWith("/sync") && first,
            async () => {
                first = false;
                await gate;
                return jsonResponse({ error: "down" }, 500);
            },
        );

        const a = syncModule.catchUp();
        await server.commit({ additions: [late] }, TEST_KEY);
        const b = syncModule.catchUp();
        release();
        await Promise.all([a, b]);

        assert.equal(transport.callsTo("/sync").length, 2, "the rerun the second caller asked for");
        assert.deepEqual(await executorView(), [await wireLinkHash(late)]);
    });

    it("a pull asked for at any step after the running pull's last rerun check gets a pull that starts after its call", async () => {
        const late = makeLink({ source: "late" });
        const sealed = await sealBatch({ additions: [late], removals: [] }, TEST_KEY, 1);
        // The call comes `ticks` microtasks after the first pull's last step.
        for (let ticks = 0; ticks <= 12; ticks++) {
            let armed = true;
            let joined!: (pull: Promise<void>) => void;
            const second = new Promise<Promise<void>>((resolve) => (joined = resolve));
            const harness: Harness = setup({
                emitSyncState: (state) => {
                    if (state !== "Synced" || !armed) return;
                    armed = false;
                    let step = Promise.resolve();
                    for (let i = 0; i < ticks; i++) step = step.then(() => undefined);
                    void step.then(() => {
                        harness.server.append(sealed);
                        joined(syncModule.catchUp());
                    });
                },
            });
            cursorAt(harness.server, 0);

            await syncModule.catchUp();
            await (await second);

            assert.deepEqual(await executorView(), [await wireLinkHash(late)], `the call ${ticks} microtask(s) after the last step`);
        }
    });

    it("a /sync answer whose head is below the cursor a push moved meanwhile is not a data reset: the held entries stay", async () => {
        const { server, transport } = setup();
        const rk2 = generateRoomKey();
        cursorAt(server, 0);
        await syncModule.receivePush(await server.commit({ additions: [makeLink({ source: "held" })] }, rk2, 2));
        const pushed = await server.commit({ additions: [makeLink({ source: "pushed" })] }, TEST_KEY);
        // The server answers /sync?since=1 with its head before entry 2; entry 2's push is applied before that answer arrives.
        let raced = false;
        transport.route(
            (url) => new URL(url).pathname.endsWith("/sync") && !raced,
            async () => {
                raced = true;
                await syncModule.receivePush(pushed);
                return jsonResponse({ entries: [], next: null, sequence: 1 });
            },
        );

        await syncModule.catchUp();

        assert.equal(transport.callsTo("/render").length, 0, "no render again");
        assert.deepEqual(store.heldEntries(), [{ sequence: 1, keyVersion: 2 }]);
        assert.deepEqual(store.getCursor(), server.head());
    });

    it("a room whose head is below the cursor (the server lost entries) drops the cursor and the held entries, and renders again", async () => {
        const { server } = setup();
        for (const link of manyLinks(4, "old")) await server.commit({ additions: [link] }, TEST_KEY);
        await syncModule.catchUp();
        store.hold(2, 9);
        server.wipe();
        const fresh = makeLink({ source: "after-reset" });
        await server.commit({ additions: [fresh] }, TEST_KEY);
        emittedDiffs = [];

        await syncModule.catchUp();

        assert.deepEqual(emittedDiffs, [{ additions: [fresh], removals: [] }]);
        assert.deepEqual(store.getCursor(), server.head());
        assert.deepEqual(store.heldEntries(), []);
    });

    it("a fresh member's render holds what no key opens, and a key grant brings the whole room", async () => {
        const { server } = setup();
        const rk2 = generateRoomKey();
        const early = manyLinks(3, "v1");
        const late = manyLinks(3, "v2");
        for (const link of early) await server.commit({ additions: [link] }, TEST_KEY, 1);
        for (const link of late) await server.commit({ additions: [link] }, rk2, 2);
        await server.commit({ removals: [early[0], late[0]] }, rk2, 2);

        await syncModule.catchUp();
        assert.deepEqual(await executorView(), await hashesOf(early.slice(1)));
        assert.equal(store.heldEntries().length, 2, "the two live entries under version 2");

        keyRing = new Map([[1, TEST_KEY], [2, rk2]]);
        await syncModule.catchUp();
        assert.deepEqual(await executorView(), roomView(server));
    });

    // The executor's sync loop records a rejected sync() as `sync.lastError` and the
    // perspective as not synced; a sync() that resolved after a failed pull read as a success.
    it("performSync rejects with the error of a failed pull", async () => {
        const { transport } = setup();
        transport.route(() => true, () => jsonResponse({ error: "server error" }, 500));

        await assert.rejects(syncModule.performSync(), /server error/);
        assert.ok(!syncStates.includes("Synced"));
    });

    for (const what of ["fails", "succeeds"] as const) {
        it(`performSync runs the key grants (onPostSync) when its pull ${what}`, { timeout: 5_000 }, async () => {
            let granted!: () => void;
            const grants = new Promise<void>((resolve) => { granted = resolve; });
            const { transport, server } = setup({ onPostSync: async () => granted() });
            if (what === "fails") transport.route(() => true, () => jsonResponse({ error: "down" }, 500));

            await syncModule.performSync().catch(() => undefined);
            await grants; // the test fails on its timeout when onPostSync never runs

            if (what === "fails") {
                assert.deepEqual(syncStates, ["LinkLanguageInstalledButNotSynced"]);
                assert.equal(store.getCursor(), null);
            } else {
                assert.deepEqual(syncStates, ["Synced"]);
                assert.deepEqual(store.getCursor(), server.head(), "the pull rendered the room");
            }
        });
    }

    it("a 401 drops the token and the call runs once more with a fresh one", async () => {
        let invalidated = 0;
        let token = "stale";
        const { transport, server } = setup({
            getToken: async () => token,
            invalidateToken: () => {
                invalidated++;
                token = "fresh";
            },
        });
        cursorAt(server, 0);
        transport.route(
            (url, _m, headers) => new URL(url).pathname.endsWith("/sync") && headers["Authorization"] === "Bearer stale",
            () => jsonResponse({ error: "session revoked" }, 401),
        );

        await syncModule.catchUp();
        assert.equal(invalidated, 1);
        assert.deepEqual(
            transport.callsTo("/sync").map((c) => c.headers["Authorization"]),
            ["Bearer stale", "Bearer fresh"],
        );
    });

    it("refuses a /sync answer without the expected fields instead of reading it as a page", async () => {
        const { transport, server } = setup();
        cursorAt(server, 0);
        transport.route((url) => new URL(url).pathname.endsWith("/sync"), () => jsonResponse({ diffs: [], revision: "r" }));

        await assert.rejects(() => syncModule.catchUp(), /without the expected body/);
    });
});

// ---------------------------------------------------------------------------
// render / currentRevision / missing
// ---------------------------------------------------------------------------

describe("sync: what the room holds", () => {
    it("render() is always null: the language holds no link", async () => {
        const { server } = setup();
        await server.commit({ additions: [makeLink()] }, TEST_KEY);
        await syncModule.catchUp();
        assert.equal(syncModule.render(), null);
    });

    it("currentRevision() is empty before the first render, then the room's revision at the cursor", async () => {
        const { server } = setup();
        assert.equal(syncModule.currentRevision(), "");
        await server.commit({ additions: [makeLink()] }, TEST_KEY);
        await syncModule.catchUp();
        assert.equal(syncModule.currentRevision(), server.head().revision);
    });

    it("missing() asks POST /missing with the link hashes, and answers the links the room lacks", async () => {
        const { server, transport } = setup();
        const [inRoom, absent] = [makeLink({ source: "in-room" }), makeLink({ source: "absent" })];
        await server.commit({ additions: [inRoom] }, TEST_KEY);
        await syncModule.catchUp();

        assert.deepEqual(await syncModule.missing([inRoom, absent]), [absent]);
        assert.deepEqual(JSON.parse(transport.callsTo("/missing")[0].body), { hashes: await Promise.all([inRoom, absent].map(wireLinkHash)) });
    });

    it("missing() matches a link with an empty predicate in either form it may have been sent in", async () => {
        const { server } = setup();
        const sentWithEmpty = makeLink({ source: "empty", predicate: "" });
        const sentWithout = makeLink({ source: "none", predicate: undefined });
        await server.commit({ additions: [sentWithEmpty, sentWithout] }, TEST_KEY);
        await syncModule.catchUp();

        const asked = [
            { ...sentWithEmpty, data: { ...sentWithEmpty.data, predicate: undefined } },
            { ...sentWithout, data: { ...sentWithout.data, predicate: "" } },
        ];
        assert.deepEqual(await syncModule.missing(asked), []);
        const lacking = makeLink({ source: "lacking", predicate: undefined });
        assert.deepEqual(await syncModule.missing([lacking]), [lacking]);
    });

    it("missing() asks at most 10000 hashes per call", async () => {
        const { transport } = setup();
        await syncModule.catchUp();
        const links = manyLinks(5001).map((l) => ({ ...l, data: { ...l.data, predicate: undefined } }));

        const lacking = await syncModule.missing(links);

        assert.equal(lacking?.length, 5001);
        assert.deepEqual(
            transport.callsTo("/missing").map((c) => (JSON.parse(c.body) as { hashes: string[] }).hashes.length),
            [10_000, 2],
        );
    });

    it("missing() is null (unknown) before the first render, while an entry is held, and when the room's head is not the cursor", async () => {
        const { server } = setup();
        const link = makeLink();
        assert.equal(await syncModule.missing([link]), null, "before the first render");

        await syncModule.catchUp();
        store.hold(1, 2);
        assert.equal(await syncModule.missing([link]), null, "a held entry may remove a link the executor has");
        store.release(1);

        await server.commit({ additions: [makeLink({ source: "not-applied" })] }, TEST_KEY);
        assert.equal(await syncModule.missing([link]), null, "an entry not applied yet may remove one");

        await syncModule.catchUp();
        assert.deepEqual(await syncModule.missing([link]), [link]);
    });
});

describe("sync: syncStatus (perspectiveSyncStatus)", () => {
    it("before any pull it names the cursor 0 and no held entry, and leaves out the head and the pull time", () => {
        setup();
        assert.deepEqual(syncModule.syncStatus(), { cursor: 0, heldEntries: 0, waitingForKey: 0 });
    });

    it("after a pull it names the cursor, the room's head and when the pull ended", async () => {
        const { server } = setup();
        for (const link of manyLinks(3)) await server.commit({ additions: [link] }, TEST_KEY);
        const before = Date.now();

        await syncModule.catchUp();

        const status = syncModule.syncStatus();
        assert.equal(status.cursor, 3);
        assert.equal(status.roomHead, 3);
        assert.equal(status.heldEntries, 0);
        assert.ok(status.lastPullAt >= before && status.lastPullAt <= Date.now(), `${status.lastPullAt}`);
    });

    it("a push moves the head, and an entry no key opens counts as held", async () => {
        const { server } = setup();
        keyRing = null;
        cursorAt(server, 0);
        await syncModule.receivePush(await server.commit({ additions: [makeLink()] }, TEST_KEY));

        assert.deepEqual(syncModule.syncStatus(), { cursor: 1, roomHead: 1, heldEntries: 1, waitingForKey: 1 });
    });

    it("a /sync answer older than a push does not lower the head the push named", async () => {
        const { server, transport } = setup();
        await server.commit({ additions: [makeLink()] }, TEST_KEY);
        await syncModule.catchUp();
        const pushed = await server.commit({ additions: [makeLink({ source: "pushed" })] }, TEST_KEY);
        // The push lands while `/sync?since=1` is out; its answer names the head before it.
        transport.route(
            (url, method) => method === "GET" && new URL(url).pathname.endsWith("/sync"),
            async () => {
                await syncModule.receivePush(pushed);
                return jsonResponse({ entries: [], sequence: 1, next: null });
            },
        );

        await syncModule.catchUp();

        assert.deepEqual(syncModule.syncStatus().roomHead, 2);
    });

    it("a server that lost entries lowers the head", async () => {
        const { server } = setup();
        for (const link of manyLinks(2)) await server.commit({ additions: [link] }, TEST_KEY);
        await syncModule.catchUp();
        assert.equal(syncModule.syncStatus().roomHead, 2);
        server.log = [];
        server.live.clear();

        await syncModule.catchUp();

        assert.deepEqual(syncModule.syncStatus(), {
            cursor: 0,
            roomHead: 0,
            heldEntries: 0,
            waitingForKey: 0,
            lastPullAt: syncModule.syncStatus().lastPullAt,
        });
    });

    it("a failed pull leaves the last good pull's time", async () => {
        const { server, transport } = setup();
        await syncModule.catchUp();
        const good = syncModule.syncStatus().lastPullAt;
        assert.equal(typeof good, "number");
        await server.commit({ additions: [makeLink()] }, TEST_KEY);
        transport.route((url) => new URL(url).pathname.endsWith("/sync"), () => jsonResponse({ error: "down" }, 500));

        await assert.rejects(() => syncModule.catchUp());

        assert.equal(syncModule.syncStatus().lastPullAt, good);
    });

    it("waitingForKey is 1 while entries are held for a key", () => {
        setup();
        store.hold(1, 2);

        assert.equal(syncModule.syncStatus().waitingForKey, 1);
    });

    it("waitingForKey is 0 when nothing is held and the key ring has the room's newest version", async () => {
        const { server } = setup();
        const newer = generateRoomKey();
        keyRing = new Map([[1, TEST_KEY], [2, newer]]);
        await server.commit({ additions: [makeLink()] }, newer, 2);
        await syncModule.catchUp();

        assert.equal(store.heldEntries().length, 0);
        assert.equal(syncModule.syncStatus().waitingForKey, 0);
    });

    it("waitingForKey is 1 when the ring lacks the room's newest key version and nothing is held", async () => {
        const { server } = setup();
        const newer = generateRoomKey();
        keyRing = new Map([[1, TEST_KEY], [2, newer]]);
        await server.commit({ additions: [makeLink()] }, newer, 2);
        await syncModule.catchUp();
        assert.equal(store.heldEntries().length, 0);

        keyRing = new Map([[1, TEST_KEY]]);

        assert.equal(syncModule.syncStatus().waitingForKey, 1);
    });

    it("waitingForKey is 1 after a commit the ring has no key for, and 0 before that commit", async () => {
        setup();
        keyRing = null;
        assert.equal(store.heldEntries().length, 0);
        assert.equal(syncModule.syncStatus().waitingForKey, 0);

        await assert.rejects(() => syncModule.commit({ additions: [makeLink()], removals: [] }), /no room key/);

        assert.equal(syncModule.syncStatus().waitingForKey, 1);
    });

    it("waitingForKey is 0 after a reset drops the entries that named a key version the ring lacks", async () => {
        const { server } = setup();
        const newer = generateRoomKey();
        keyRing = new Map([[1, TEST_KEY]]);
        await server.commit({ additions: [makeLink()] }, newer, 2);
        await server.commit({ additions: [makeLink({ source: "also-new" })] }, newer, 2);
        await syncModule.catchUp();
        assert.equal(syncModule.syncStatus().waitingForKey, 1);
        assert.equal(store.cursorSequence(), 2);

        // The server lost those entries. The rebuilt room names only version 1, and its head is below the cursor.
        server.wipe();
        await server.commit({ additions: [makeLink({ source: "rebuilt" })] }, TEST_KEY, 1);

        await syncModule.catchUp();

        assert.equal(store.heldEntries().length, 0);
        assert.equal(store.cursorSequence(), 1);
        assert.equal(syncModule.syncStatus().waitingForKey, 0);
    });
});
