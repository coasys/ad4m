// node --test bootstrap-languages/neighbourhood-language/tests/*.test.ts
import { describe, it } from "node:test";
import assert from "node:assert/strict";

import { storeNeighbourhood, type Http } from "../store.ts";

const GATEWAY = "https://gateway.example/";
const KEY = "bafkreikey";
const neighbourhood = { linkLanguage: "Qmlink", meta: { links: [] } };
// The executor's signer sorts the keys of the data (`sort_json_value`) before it signs.
const sorted = (value: any): any =>
    Array.isArray(value)
        ? value.map(sorted)
        : value && typeof value === "object"
          ? Object.fromEntries(Object.keys(value).sort().map((k) => [k, sorted(value[k])]))
          : value;
const sign = (data: object, timestamp: string) => ({ author: "did:key:a", timestamp, data: sorted(data), proof: { signature: timestamp } });
// A link in the order of the executor's `LinkExpression` struct, which is not sorted.
const withLink = {
    linkLanguage: "Qmlink",
    meta: { links: [{ author: "did:key:a", timestamp: "t0", data: { source: "s", predicate: "p", target: "t" }, proof: { signature: "x", key: "k" } }] },
};

/** A gateway like the real one: write once, 400 "Key already exists", and axiod's throw on a non-2xx answer. */
function fakeGateway(options: { loseAnswerOnce?: boolean; status?: number } = {}) {
    const store = new Map<string, string>();
    let lose = options.loseAnswerOnce ?? false;
    const posts: string[] = [];
    const http: Http = {
        async post(url, body: any) {
            assert.equal(url, GATEWAY);
            posts.push(body.key);
            if (options.status) throw Object.assign(new Error("gateway"), { response: { status: options.status, data: "boom" } });
            if (store.has(body.key)) throw Object.assign(new Error("400"), { response: { status: 400, data: "Key already exists" } });
            store.set(body.key, body.value);
            if (lose) {
                lose = false;
                throw new Error("timeout");
            }
            return { status: 200, data: "Stored" };
        },
        async get(url) {
            if (url.startsWith(`${GATEWAY}?key=`)) return { status: 200, data: { url: `${GATEWAY}object/${decodeURIComponent(url.split("=")[1])}` } };
            const value = store.get(url.slice(`${GATEWAY}object/`.length));
            if (value === undefined) throw Object.assign(new Error("404"), { response: { status: 404, data: "" } });
            return { status: 200, data: value };
        },
    };
    return { http, store, posts };
}

describe("storeNeighbourhood", () => {
    it("stores a new neighbourhood and returns the expression it stored", async () => {
        const { http, store } = fakeGateway();
        const expression = sign(neighbourhood, "t1");
        assert.deepEqual(await storeNeighbourhood(http, GATEWAY, KEY, expression), expression);
        assert.equal(store.get(KEY), JSON.stringify(expression));
    });

    it("publishes again after the gateway stored the first POST but its answer was lost", async () => {
        const { http, store } = fakeGateway({ loseAnswerOnce: true });
        const first = sign(neighbourhood, "t1");
        await assert.rejects(() => storeNeighbourhood(http, GATEWAY, KEY, first), /timeout/);
        // The retry signs again (new time): the stored first expression is the one that stays.
        const stored = await storeNeighbourhood(http, GATEWAY, KEY, sign(neighbourhood, "t2"));
        assert.deepEqual(stored, first);
        assert.equal(store.get(KEY), JSON.stringify(first));
    });

    it("publishes again a neighbourhood with a link in meta, whose keys the signer reorders", async () => {
        const { http } = fakeGateway({ loseAnswerOnce: true });
        const first = sign(withLink, "t1");
        await assert.rejects(() => storeNeighbourhood(http, GATEWAY, KEY, first), /timeout/);
        assert.deepEqual(await storeNeighbourhood(http, GATEWAY, KEY, sign(withLink, "t2")), first);
    });

    it("fails on a 400 Key already exists when another agent stored the same neighbourhood", async () => {
        const { http, store } = fakeGateway();
        store.set(KEY, JSON.stringify({ ...sign(neighbourhood, "t1"), author: "did:key:b" }));
        await assert.rejects(() => storeNeighbourhood(http, GATEWAY, KEY, sign(neighbourhood, "t2")), /another agent/);
    });

    it("fails on a 400 Key already exists when the stored value is another neighbourhood", async () => {
        const { http, store } = fakeGateway();
        store.set(KEY, JSON.stringify(sign({ linkLanguage: "Qmother" }, "t1")));
        await assert.rejects(() => storeNeighbourhood(http, GATEWAY, KEY, sign(neighbourhood, "t2")), /another value/);
    });

    it("fails on a 400 Key already exists when the stored value cannot be read", async () => {
        const { http, store } = fakeGateway();
        store.set(KEY, "not json");
        await assert.rejects(() => storeNeighbourhood(http, GATEWAY, KEY, sign(neighbourhood, "t2")), /another value/);
    });

    it("fails on any other status, a 400 with another text included", async () => {
        for (const status of [400, 403, 413, 500]) {
            const { http } = fakeGateway({ status });
            await assert.rejects(() => storeNeighbourhood(http, GATEWAY, KEY, sign(neighbourhood, "t")), /gateway/);
        }
    });

    it("fails on a non-2xx answer that the client returns instead of throwing", async () => {
        const http: Http = { post: async () => ({ status: 500, data: "x" }), get: async () => ({ status: 200 }) };
        await assert.rejects(() => storeNeighbourhood(http, GATEWAY, KEY, sign(neighbourhood, "t")), /answered 500/);
    });
});
