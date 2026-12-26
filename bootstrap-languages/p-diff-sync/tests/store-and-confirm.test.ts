/**
 * Tests for store-and-confirm.ts: `storeAndConfirm` hands a pull's links to
 * the executor and only then moves the DNA's `current_revision`. The order
 * is the lost-diff fix: a revision confirmed before the executor stored the
 * diff would never deliver those links again, so the confirm may only run
 * after the link callback resolves, only when the revision actually moved.
 */

import { describe, it } from "node:test";
import assert from "node:assert/strict";

import { hashToHex, storeAndConfirm, StoreAndConfirmContext } from "../store-and-confirm.ts";

// Two holo-hash shaped values (byte arrays) whose hex forms differ.
const BASE = [1, 2, 3];
const NEXT = [4, 5, 6];
const NEXT_HEX = hashToHex(NEXT);

function pullResult(diff: any, base: any = BASE, current: any = NEXT) {
    return { diff, base_revision: base, current_revision: current };
}

/** A `StoreAndConfirmContext` that records the zome calls and the revision it would set. */
function harness(linkCallback: StoreAndConfirmContext["linkCallback"] = null) {
    const calls: { fn: string; payload: any }[] = [];
    const state = {
        revision: null as string | null,
        answer: true as any,
    };
    const ctx: StoreAndConfirmContext = {
        call: async (fn, payload) => {
            calls.push({ fn, payload });
            return state.answer;
        },
        linkCallback,
        setRevision: (hex) => {
            state.revision = hex;
        },
    };
    return { calls, state, ctx };
}

/** Let every pending microtask and I/O callback run. */
const flush = () => new Promise((r) => setImmediate(r));

describe("storeAndConfirm", () => {
    it("stores the diff, then confirms and adopts the revision — in that order", async () => {
        const order: string[] = [];
        let releaseCallback!: () => void;
        const callbackGate = new Promise<void>((resolve) => (releaseCallback = resolve));
        const { calls, state, ctx } = harness(async () => {
            order.push("callback-start");
            await callbackGate;
            order.push("callback-end");
        });
        const innerCall = ctx.call;
        ctx.call = async (fn, payload) => {
            order.push(fn);
            return innerCall(fn, payload);
        };

        const pending = storeAndConfirm(pullResult({ additions: [{}], removals: [] }), ctx);
        await flush();
        assert.deepEqual(order, ["callback-start"], "confirm_revision waits on the callback");

        releaseCallback();
        await pending;
        assert.deepEqual(order, ["callback-start", "callback-end", "confirm_revision"]);
        assert.equal(calls.length, 1);
        assert.equal(calls[0].fn, "confirm_revision");
        assert.deepEqual(calls[0].payload, { base: BASE, revision: NEXT });
        assert.equal(state.revision, NEXT_HEX);
    });

    it("a rejected link callback skips confirm_revision and keeps the revision", async () => {
        const { calls, state, ctx } = harness(async () => {
            throw new Error("executor dropped the diff");
        });

        await assert.rejects(
            storeAndConfirm(pullResult({ additions: [{}] }), ctx),
            /dropped the diff/,
        );
        assert.deepEqual(calls, [], "no confirm_revision after a failed store");
        assert.equal(state.revision, null);
    });

    it("a diff with links and no registered callback skips confirm_revision", async () => {
        const { calls, state, ctx } = harness(null);

        await storeAndConfirm(pullResult({ additions: [{}] }), ctx);

        assert.deepEqual(calls, [], "nothing stored, nothing confirmed");
        assert.equal(state.revision, null);
    });

    it("an empty diff still confirms, without a callback", async () => {
        const { calls, state, ctx } = harness(null);

        await storeAndConfirm(pullResult({ additions: [], removals: [] }), ctx);

        assert.deepEqual(calls.map((c) => c.fn), ["confirm_revision"]);
        assert.equal(state.revision, NEXT_HEX);
    });

    it("skips confirm_revision when the pull's revision is already the base", async () => {
        let callbackRan = false;
        const { calls, state, ctx } = harness(() => {
            callbackRan = true;
        });

        await storeAndConfirm(pullResult({ additions: [{}] }, BASE, BASE), ctx);

        assert.equal(callbackRan, true, "the links are still handed to the executor");
        assert.deepEqual(calls, [], "no confirm when the revision did not move");
        assert.equal(state.revision, null);
    });

    it("a confirm_revision of false leaves the revision", async () => {
        const { calls, state, ctx } = harness(null);
        state.answer = false;

        await storeAndConfirm(pullResult({ additions: [] }), ctx);

        assert.deepEqual(calls.map((c) => c.fn), ["confirm_revision"]);
        assert.equal(state.revision, null, "the language does not adopt a revision the DNA refused");
    });

    it("a pull result without a current_revision stores and confirms nothing", async () => {
        const { calls, state, ctx } = harness(() => {
            assert.fail("no links means the callback never runs");
        });

        await storeAndConfirm({ diff: { additions: [{}] } }, ctx);

        assert.deepEqual(calls, []);
        assert.equal(state.revision, null);
    });
});
