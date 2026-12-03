/**
 * Tests for src/store.ts: the language's local state is its cursor in the
 * room's log and the entries it holds for a key, never a link.
 */

import { describe, it, beforeEach } from "node:test";
import assert from "node:assert/strict";

import { initAdapters, resetAdapters } from "../src/adapters.js";
import * as store from "../src/store.js";
import { MockStorage } from "./fake-link-server.js";

let storage: MockStorage;

beforeEach(() => {
    resetAdapters();
    storage = new MockStorage();
    initAdapters({ storage });
});

describe("store: cursor", () => {
    it("is null and sequence 0 before the first render", () => {
        assert.equal(store.getCursor(), null);
        assert.equal(store.cursorSequence(), 0);
    });

    it("keeps the sequence and revision it was set to, and nothing else", () => {
        store.setCursor({ sequence: 7, revision: "abc", extra: 1 } as store.Cursor);
        assert.deepEqual(store.getCursor(), { sequence: 7, revision: "abc" });
        assert.equal(store.cursorSequence(), 7);
    });

    it("resetCursor drops the cursor and every held entry", () => {
        store.setCursor({ sequence: 9, revision: "r" });
        store.hold(2, 1);
        store.hold(5, 3);

        store.resetCursor();

        assert.equal(store.getCursor(), null);
        assert.deepEqual(store.heldEntries(), []);
        assert.deepEqual(storage.listKeys(""), []);
    });
});

describe("store: held entries", () => {
    it("lists held entries by sequence, numerically, with their key versions", () => {
        store.hold(10, 2);
        store.hold(9, 1);
        store.hold(100, 3);
        assert.deepEqual(store.heldEntries(), [
            { sequence: 9, keyVersion: 1 },
            { sequence: 10, keyVersion: 2 },
            { sequence: 100, keyVersion: 3 },
        ]);
    });

    it("isHeld and release work per sequence", () => {
        store.hold(3, 1);
        store.hold(4, 1);
        assert.equal(store.isHeld(3), true);

        store.release(3);

        assert.equal(store.isHeld(3), false);
        assert.deepEqual(store.heldEntries(), [{ sequence: 4, keyVersion: 1 }]);
    });
});
