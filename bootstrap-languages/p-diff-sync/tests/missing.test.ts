import { test } from "node:test";
import assert from "node:assert/strict";
import { missingLinks, prepareLink } from "../missing.ts";

const link = (target: string, predicate: string | null = "ad4m://has") => ({
    author: "did:key:alice",
    timestamp: "2026-12-28T10:00:00.000Z",
    data: { source: "ad4m://self", predicate, target },
    proof: { signature: "s", key: "k" },
    status: "shared",
});

test("returns the asked links the zome reports lacking, as asked", async () => {
    const asked = [link("a"), link("b"), link("c")];
    const answer = await missingLinks(asked, async (prepared) => [prepared[1]]);
    assert.deepEqual(answer, [asked[1]]);
});

test("an empty predicate asked is matched to the null the zome answers", async () => {
    const asked = [link("a", ""), link("b", "")];
    const answer = await missingLinks(asked, async (prepared) => {
        assert.equal((prepared[0] as any).data.predicate, null);
        return [prepared[0]];
    });
    assert.deepEqual(answer, [asked[0]]);
});

test("a zome call that fails is unknown, not empty", async () => {
    const originalError = console.error;
    console.error = () => {};
    try {
        assert.equal(await missingLinks([link("a")], async () => { throw new Error("no cell"); }), null);
    } finally {
        console.error = originalError;
    }
});

test("an answer that is not a list is unknown", async () => {
    assert.equal(await missingLinks([link("a")], async () => null), null);
});

test("nothing asked, no zome call", async () => {
    assert.deepEqual(await missingLinks([], async () => { throw new Error("called"); }), []);
});

test("prepareLink turns empty parts into none", () => {
    assert.deepEqual((prepareLink({ data: { source: "", predicate: "", target: "t" } }) as any).data,
        { source: null, predicate: null, target: "t" });
});
