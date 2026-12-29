import { test } from "node:test";
import assert from "node:assert/strict";
import { CommittedLinks, COMMITTED_HORIZON_MS, prepareLink } from "../missing.ts";

const START = Date.parse("2026-12-28T10:00:00.000Z");
const at = (ms: number) => new Date(START + ms).toISOString();

const link = (target: string, timestamp: string = at(1000), predicate: string | null = "ad4m://has") => ({
    author: "did:key:alice",
    timestamp,
    data: { source: "ad4m://self", predicate, target },
    proof: { signature: "s", key: "k" },
    status: "shared",
});

const noZome = async () => {
    throw new Error("zome called");
};

async function quietly<T>(run: () => Promise<T>): Promise<T> {
    const originalError = console.error;
    console.error = () => {};
    try {
        return await run();
    } finally {
        console.error = originalError;
    }
}

test("a committed link is held, with no zome call", async () => {
    const committed = new CommittedLinks(START);
    const a = link("a");
    committed.record([a], START + 2000);
    assert.deepEqual(await committed.missing([a], noZome, START + 3000), []);
});

test("an uncommitted link stamped after the start is missing, with no zome call", async () => {
    const committed = new CommittedLinks(START);
    const a = link("a");
    const b = link("b");
    committed.record([a], START + 2000);
    assert.deepEqual(await committed.missing([a, b], noZome, START + 3000), [b]);
});

test("an empty predicate asked matches the null committed", async () => {
    const committed = new CommittedLinks(START);
    const a = link("a", at(1000), "");
    committed.record([a], START + 2000);
    assert.deepEqual(await committed.missing([a], noZome, START + 3000), []);
});

test("a link older than the start goes to the zome, in one call", async () => {
    const committed = new CommittedLinks(START);
    const old1 = link("o1", at(-5000));
    const old2 = link("o2", at(-4000));
    const fresh = link("f");
    let calls = 0;
    const answer = await committed.missing([old1, fresh, old2], async (prepared) => {
        calls++;
        assert.equal(prepared.length, 2);
        return [prepared[1]];
    }, START + 3000);
    assert.equal(calls, 1);
    assert.deepEqual(answer, [fresh, old2]);
});

test("a link whose timestamp does not parse goes to the zome", async () => {
    const committed = new CommittedLinks(START);
    const odd = link("odd", "not a time");
    const answer = await committed.missing([odd], async (prepared) => [prepared[0]], START + 3000);
    assert.deepEqual(answer, [odd]);
});

test("keys older than the horizon are dropped and their links go to the zome", async () => {
    const committed = new CommittedLinks(START);
    const a = link("a");
    committed.record([a], START + 2000);
    const now = START + 2000 + COMMITTED_HORIZON_MS + 1;
    let asked: object[] = [];
    const answer = await committed.missing([a], async (prepared) => {
        asked = prepared;
        return [];
    }, now);
    assert.equal(asked.length, 1);
    assert.deepEqual(answer, []);
    // The key is gone, not only skipped: a link newer than the horizon start is now missing.
    const b = link("b", new Date(now - 1000).toISOString());
    assert.deepEqual(await committed.missing([b], noZome, now), [b]);
});

test("a link that was never recorded is not held because the commit failed", async () => {
    const committed = new CommittedLinks(START);
    const a = link("a");
    // The commit threw, so the caller never recorded the link.
    assert.deepEqual(await committed.missing([a], noZome, START + 3000), [a]);
});

test("a zome call that fails for the old links is unknown, not empty", async () => {
    const committed = new CommittedLinks(START);
    const answer = await quietly(() =>
        committed.missing([link("o", at(-5000))], async () => { throw new Error("no cell"); }, START + 3000));
    assert.equal(answer, null);
});

test("a zome answer that is not a list is unknown", async () => {
    const committed = new CommittedLinks(START);
    assert.equal(await committed.missing([link("o", at(-5000))], async () => null, START + 3000), null);
});

test("nothing asked, no zome call", async () => {
    assert.deepEqual(await new CommittedLinks(START).missing([], noZome, START), []);
});

test("prepareLink turns empty parts into none", () => {
    assert.deepEqual((prepareLink({ data: { source: "", predicate: "", target: "t" } }) as any).data,
        { source: null, predicate: null, target: "t" });
});
