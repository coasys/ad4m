import { fake } from "./ad4m-host.mjs";
import { test, beforeEach } from "node:test";
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const language = await import("../agent-language.js");

const STORE = "http://127.0.0.1:9100";
// A did:scid:coasys:1 whose SCID is a base58 sha2-256 multihash.
const SCID = "QmNp5n7FFav5ZDaHAj6HzuhJ8LDbL1N6NRzAgT6piWS2Kx";
const DID = `did:scid:coasys:1:${SCID}`;
const HEAD = { scid: SCID, seq: 3, hash: "Qmhash", time: 1700000000, store: "did:key:z6Mkstore", sig: "zsig" };
const REQ = {
    req: {
        did: DID, store: "did:key:z6Mkstore", keyId: "k1", kelSeq: 1, kelHash: "Qmkel",
        method: "GET", path: "/x", bodyHash: "Qmbody", nonce: "n", expires: 1,
    },
    sig: "zreq",
};

function reply(status, body) {
    return { status, body: typeof body === "string" ? body : JSON.stringify(body) };
}

function answerWith(status, body) {
    fake.http = async () => reply(status, body);
}

/** The refusal an export throws, parsed from the error message the executor reads. */
async function refusalOf(call) {
    try {
        await call();
    } catch (e) {
        return JSON.parse(e.message);
    }
    assert.fail("the call did not throw");
}

function decodeHeader(text) {
    return JSON.parse(Buffer.from(text, "base64url").toString("utf8"));
}

beforeEach(async () => {
    fake.settings = { storeUrl: STORE };
    fake.calls = [];
    answerWith(200, {});
    await language.init();
});

// The executor detects a capability from the flat export of its name: every identity export of
// rust-executor/src/languages/capability.rs must be a function here.
test("the language exports every identity call the executor detects", () => {
    const source = readFileSync(
        join(dirname(fileURLToPath(import.meta.url)), "../../../rust-executor/src/languages/capability.rs"),
        "utf8",
    );
    const names = [...source.matchAll(/=> "(identity[A-Za-z]+)"/g)].map((m) => m[1]);
    assert.equal(names.length, 20, "capability.rs lists 20 identity exports");
    for (const name of names) assert.equal(typeof language[name], "function", name);
});

test("identityLog reads one page of the log from a sequence number", async () => {
    const page = { events: [{ a: 1 }], appendedAt: [5], head: HEAD, vouched: true };
    answerWith(200, page);
    assert.deepEqual(await language.identityLog(DID, 2), page);
    const [call] = fake.calls;
    assert.equal(call.method, "GET");
    assert.equal(call.url, `${STORE}/v1/logs/${SCID}?from=2`);
    assert.equal(call.body, "");
    assert.equal(call.maxBytes, 257 * 64 * 1024);
});

test("identityLog answers null for a log the store does not hold", async () => {
    answerWith(404, { error: "not-found" });
    assert.equal(await language.identityLog(DID, 0), null);
});

test("identityLog refuses a page of more than 256 events", async () => {
    answerWith(200, { events: new Array(257).fill({}), appendedAt: [], head: HEAD, vouched: false });
    assert.deepEqual(await refusalOf(() => language.identityLog(DID, 0)), { code: "invalid", reason: "too-large" });
});

test("identityLog refuses an event that names a member twice", async () => {
    const text = `{"events":[{"k":1,"k":2}],"appendedAt":[1],"head":${JSON.stringify(HEAD)},"vouched":true}`;
    answerWith(200, text);
    assert.deepEqual(await refusalOf(() => language.identityLog(DID, 0)), {
        code: "invalid",
        reason: "DuplicateMember",
    });
});

test("identityLog takes a repeated member name inside a string or another object", async () => {
    const text = `{"events":[{"k":"\\"k\\":1,\\"k\\":2","n":{"k":1},"m":{"k":2}}],"appendedAt":[1],"head":${JSON.stringify(HEAD)},"vouched":true}`;
    answerWith(200, text);
    assert.equal((await language.identityLog(DID, 0)).events.length, 1);
});

test("identityLog answers unavailable for a reply that is no log page", async () => {
    answerWith(200, "not json");
    assert.deepEqual(await refusalOf(() => language.identityLog(DID, 0)), { code: "unavailable" });
    answerWith(200, { events: [] });
    assert.deepEqual(await refusalOf(() => language.identityLog(DID, 0)), { code: "unavailable" });
});

test("a DID that is no did:scid:coasys:1 is invalid and sends nothing", async () => {
    for (const bad of ["did:key:z6Mk", `did:scid:coasys:1:${SCID}x`, "did:scid:coasys:1:Qm0OIl", "", undefined]) {
        assert.deepEqual(await refusalOf(() => language.identityHead(bad)), { code: "invalid", reason: "did" });
    }
    assert.equal(fake.calls.length, 0);
});

test("identityHead reads the head and answers null for none", async () => {
    answerWith(200, HEAD);
    assert.deepEqual(await language.identityHead(DID), HEAD);
    assert.equal(fake.calls[0].url, `${STORE}/v1/heads/${SCID}`);
    assert.equal(fake.calls[0].method, "GET");
    answerWith(404, {});
    assert.equal(await language.identityHead(DID), null);
});

test("identityAppend posts the canonical JSON of the request and answers the new head", async () => {
    answerWith(200, { head: HEAD });
    const request = { z: 1, event: { b: [2, { y: "é", x: null }], a: true } };
    assert.deepEqual(await language.identityAppend(DID, request), HEAD);
    const [call] = fake.calls;
    assert.equal(call.method, "POST");
    assert.equal(call.url, `${STORE}/v1/logs/${SCID}/events`);
    assert.equal(call.body, '{"event":{"a":true,"b":[2,{"x":null,"y":"é"}]},"z":1}');
    assert.equal(call.headers["Content-Type"], "application/json");
});

test("identityAppend maps a 409 with the store's head to conflict", async () => {
    answerWith(409, { error: "conflict", head: HEAD });
    assert.deepEqual(await refusalOf(() => language.identityAppend(DID, {})), { code: "conflict", head: HEAD });
});

test("a 409 without a head is key-taken for a taken key and invalid otherwise", async () => {
    answerWith(409, { error: "key-taken", key: "z6Mkk" });
    assert.deepEqual(await refusalOf(() => language.identityAppend(DID, {})), { code: "key-taken", key: "z6Mkk" });
    answerWith(409, { error: "other" });
    assert.deepEqual(await refusalOf(() => language.identityAppend(DID, {})), { code: "invalid", reason: "other" });
    answerWith(409, "");
    assert.deepEqual(await refusalOf(() => language.identityAppend(DID, {})), { code: "invalid", reason: "conflict" });
});

test("identityKeyOwner reads the key index and passes the wait", async () => {
    const entry = { scid: SCID, keyId: "k1" };
    answerWith(200, entry);
    assert.deepEqual(await language.identityKeyOwner("z6Mk+key", 5), entry);
    assert.equal(fake.calls[0].url, `${STORE}/v1/keys/z6Mk%2Bkey?wait=5`);
    await language.identityKeyOwner("z6Mkkey", 0);
    assert.equal(fake.calls[1].url, `${STORE}/v1/keys/z6Mkkey`);
    await language.identityKeyOwner("z6Mkkey");
    assert.equal(fake.calls[2].url, `${STORE}/v1/keys/z6Mkkey`);
    answerWith(404, {});
    assert.equal(await language.identityKeyOwner("z6Mkkey", 0), null);
});

test("identityPowParams reads /v1/pow", async () => {
    answerWith(200, { bits: 12 });
    assert.deepEqual(await language.identityPowParams(), { bits: 12 });
    assert.equal(fake.calls[0].method, "GET");
    assert.equal(fake.calls[0].url, `${STORE}/v1/pow`);
});

test("identityAttachNote posts the token with the signed request header", async () => {
    answerWith(200, { note: 1 });
    assert.deepEqual(await language.identityAttachNote(DID, "tok", REQ), { note: 1 });
    const [call] = fake.calls;
    assert.equal(call.method, "POST");
    assert.equal(call.url, `${STORE}/v1/notes/${SCID}`);
    assert.equal(call.body, '{"token":"tok"}');
    assert.deepEqual(decodeHeader(call.headers["X-Coasys-Request"]), REQ);
});

test("identityPutAgent puts the record, with the signed request when there is one", async () => {
    const record = { did: "did:key:z6Mkagent", version: 1, sig: "zs" };
    assert.equal(await language.identityPutAgent(record, null), undefined);
    let [call] = fake.calls;
    assert.equal(call.method, "PUT");
    assert.equal(call.url, `${STORE}/v1/agents/did:key:z6Mkagent`);
    assert.equal(call.body, '{"did":"did:key:z6Mkagent","sig":"zs","version":1}');
    assert.equal(call.headers["X-Coasys-Request"], undefined);
    await language.identityPutAgent(record, REQ);
    call = fake.calls[1];
    assert.deepEqual(decodeHeader(call.headers["X-Coasys-Request"]), REQ);
});

test("identityOpenOffer posts the signed offer to its identity's route", async () => {
    const offer = { offer: { scid: SCID, id: "o1" }, sig: "z" };
    answerWith(200, { id: "o1" });
    assert.deepEqual(await language.identityOpenOffer(offer), { id: "o1" });
    const [call] = fake.calls;
    assert.equal(call.method, "POST");
    assert.equal(call.url, `${STORE}/v1/offers/${SCID}`);
    assert.equal(call.body, '{"offer":{"id":"o1","scid":"' + SCID + '"},"sig":"z"}');
});

test("identityListOffers, identityCancelOffer, identityClaimOffer and identityOfferState use their routes", async () => {
    answerWith(200, []);
    assert.deepEqual(await language.identityListOffers(DID, REQ, 8), []);
    assert.equal(fake.calls[0].method, "GET");
    assert.equal(fake.calls[0].url, `${STORE}/v1/offers/${SCID}?wait=8`);
    assert.deepEqual(decodeHeader(fake.calls[0].headers["X-Coasys-Request"]), REQ);

    answerWith(200, {});
    assert.equal(await language.identityCancelOffer(DID, "o/1", REQ), undefined);
    assert.equal(fake.calls[1].method, "DELETE");
    assert.equal(fake.calls[1].url, `${STORE}/v1/offers/${SCID}/o%2F1`);
    assert.deepEqual(decodeHeader(fake.calls[1].headers["X-Coasys-Request"]), REQ);

    answerWith(200, { receipt: 1 });
    assert.deepEqual(await language.identityClaimOffer(DID, "o1", { claim: true }), { receipt: 1 });
    assert.equal(fake.calls[2].method, "POST");
    assert.equal(fake.calls[2].url, `${STORE}/v1/offers/${SCID}/o1/claim`);
    assert.equal(fake.calls[2].body, '{"claim":true}');
    assert.equal(fake.calls[2].headers["X-Coasys-Request"], undefined);

    answerWith(200, { state: "open" });
    assert.deepEqual(await language.identityOfferState(DID, "o1", "z6Mkkey", 4), { state: "open" });
    assert.equal(fake.calls[3].method, "GET");
    assert.equal(fake.calls[3].url, `${STORE}/v1/offers/${SCID}/o1/state?key=z6Mkkey&wait=4`);
    await language.identityOfferState(DID, "o1", "z6Mkkey", 0);
    assert.equal(fake.calls[4].url, `${STORE}/v1/offers/${SCID}/o1/state?key=z6Mkkey`);
});

test("the inbox calls address a pre-join or a joined inbox", async () => {
    answerWith(200, { id: "m1" });
    const write = { sealed: "s", ttl: 60 };
    assert.deepEqual(await language.identityInboxPut({ pre: "p1" }, write, REQ), { id: "m1" });
    assert.equal(fake.calls[0].method, "PUT");
    assert.equal(fake.calls[0].url, `${STORE}/v1/inbox/pre/p1`);
    assert.equal(fake.calls[0].body, '{"sealed":"s","ttl":60}');
    assert.deepEqual(decodeHeader(fake.calls[0].headers["X-Coasys-Request"]), REQ);

    await language.identityInboxPut({ scid: SCID, keyId: "k1" }, write, REQ);
    assert.equal(fake.calls[1].url, `${STORE}/v1/inbox/${SCID}/k1`);

    answerWith(200, []);
    assert.deepEqual(await language.identityInboxList({ scid: SCID, keyId: "k1" }, REQ, 8, 0), []);
    assert.equal(fake.calls[2].method, "GET");
    assert.equal(fake.calls[2].url, `${STORE}/v1/inbox/${SCID}/k1?wait=8`);
    assert.deepEqual(decodeHeader(fake.calls[2].headers["X-Coasys-Request"]), REQ);
    assert.equal(fake.calls[2].headers["X-Coasys-Inbox"], undefined);

    const pre = { address: "p1", sign: "zk", store: "did:key:z6Mkstore", method: "GET", path: "/p", nonce: "n", expires: 9, sig: "zs" };
    await language.identityInboxList({ pre: "p1" }, pre, 0, 7);
    assert.equal(fake.calls[3].url, `${STORE}/v1/inbox/pre/p1?after=7`);
    assert.deepEqual(decodeHeader(fake.calls[3].headers["X-Coasys-Inbox"]), pre);
    assert.equal(fake.calls[3].headers["X-Coasys-Request"], undefined);

    answerWith(200, {});
    assert.equal(await language.identityInboxAck({ pre: "p1" }, "m 1", pre), undefined);
    assert.equal(fake.calls[4].method, "DELETE");
    assert.equal(fake.calls[4].url, `${STORE}/v1/inbox/pre/p1/m%201`);
    assert.deepEqual(decodeHeader(fake.calls[4].headers["X-Coasys-Inbox"]), pre);
});

test("identityGetRecord and identityPutRecord use /v1/private", async () => {
    const stored = { record: { v: 1 }, receipt: { seq: 1 } };
    answerWith(200, stored);
    assert.deepEqual(await language.identityGetRecord(DID, REQ), stored);
    assert.equal(fake.calls[0].method, "GET");
    assert.equal(fake.calls[0].url, `${STORE}/v1/private/${SCID}`);
    assert.deepEqual(decodeHeader(fake.calls[0].headers["X-Coasys-Request"]), REQ);
    answerWith(404, {});
    assert.equal(await language.identityGetRecord(DID, REQ), null);

    answerWith(200, { receipt: 2 });
    assert.deepEqual(await language.identityPutRecord(DID, { version: 2 }, REQ), { receipt: 2 });
    assert.equal(fake.calls[2].method, "PUT");
    assert.equal(fake.calls[2].url, `${STORE}/v1/private/${SCID}`);
    assert.equal(fake.calls[2].body, '{"version":2}');
});

test("the request box calls use /v1/requests", async () => {
    answerWith(200, { id: "r1" });
    const post = { body: { kind: "link" }, expires: 99 };
    assert.deepEqual(await language.identityPostRequest(DID, post, REQ), { id: "r1" });
    assert.equal(fake.calls[0].method, "POST");
    assert.equal(fake.calls[0].url, `${STORE}/v1/requests/${SCID}`);
    assert.equal(fake.calls[0].body, '{"body":{"kind":"link"},"expires":99}');

    answerWith(200, []);
    assert.deepEqual(await language.identityListRequests(DID, 12, REQ), []);
    assert.equal(fake.calls[1].method, "GET");
    assert.equal(fake.calls[1].url, `${STORE}/v1/requests/${SCID}?since=12`);

    answerWith(200, {});
    assert.equal(await language.identityDeleteRequest(DID, "r1", REQ), undefined);
    assert.equal(fake.calls[2].method, "DELETE");
    assert.equal(fake.calls[2].url, `${STORE}/v1/requests/${SCID}/r1`);
    assert.deepEqual(decodeHeader(fake.calls[2].headers["X-Coasys-Request"]), REQ);
});

test("store errors map onto the executor's refusals", async () => {
    const call = () => language.identityPowParams();
    answerWith(400, { error: "since", detail: "in the future" });
    assert.deepEqual(await refusalOf(call), { code: "invalid", reason: "since: in the future" });
    answerWith(400, { error: "bad" });
    assert.deepEqual(await refusalOf(call), { code: "invalid", reason: "malformed" });
    for (const reason of ["vouch", "pow", "claim", "signer", "secret", "bound", "cosig", "writer", "store"]) {
        answerWith(403, { error: reason });
        assert.deepEqual(await refusalOf(call), { code: "forbidden", reason });
    }
    answerWith(403, { error: "mystery" });
    assert.deepEqual(await refusalOf(call), { code: "invalid", reason: "mystery" });
    answerWith(403, {});
    assert.deepEqual(await refusalOf(call), { code: "invalid", reason: "forbidden" });
    answerWith(404, {});
    assert.deepEqual(await refusalOf(call), { code: "not-found" });
    answerWith(410, { state: "claimed" });
    assert.deepEqual(await refusalOf(call), { code: "gone", state: "claimed" });
    answerWith(410, {});
    assert.deepEqual(await refusalOf(call), { code: "gone", state: "gone" });
    answerWith(413, {});
    assert.deepEqual(await refusalOf(call), { code: "invalid", reason: "too-large" });
    answerWith(429, { scope: "global", retryAfter: 7 });
    assert.deepEqual(await refusalOf(call), { code: "rate-limited", scope: "global", retryAfterSec: 7 });
    answerWith(429, { scope: "identity" });
    assert.deepEqual(await refusalOf(call), { code: "rate-limited", scope: "identity", retryAfterSec: 60 });
    answerWith(429, "");
    assert.deepEqual(await refusalOf(call), { code: "rate-limited", scope: "address", retryAfterSec: 60 });
    for (const status of [500, 502, 503]) {
        answerWith(status, "oops");
        assert.deepEqual(await refusalOf(call), { code: "unavailable" });
    }
    answerWith(418, {});
    assert.deepEqual(await refusalOf(call), { code: "invalid", reason: "status-418" });
    answerWith(418, { error: "teapot" });
    assert.deepEqual(await refusalOf(call), { code: "invalid", reason: "teapot" });
});

test("a network failure or timeout is unavailable, a reply past the cap is too-large", async () => {
    fake.http = async () => { throw new Error("httpFetch GET http://x timed out after 10000 ms"); };
    assert.deepEqual(await refusalOf(() => language.identityPowParams()), { code: "unavailable" });

    fake.http = async () => {
        const e = new Error("refused: the reply body is larger than the cap");
        e.code = "too-large";
        throw e;
    };
    assert.deepEqual(await refusalOf(() => language.identityPowParams()), { code: "invalid", reason: "too-large" });

    // A host that ignores maxBytes: the language checks the length again, on any status.
    answerWith(500, "x".repeat(257 * 64 * 1024 + 1));
    assert.deepEqual(await refusalOf(() => language.identityPowParams()), { code: "invalid", reason: "too-large" });
});

test("a 2xx reply that is no JSON is unavailable and an empty one is null", async () => {
    answerWith(200, "<html>");
    assert.deepEqual(await refusalOf(() => language.identityPowParams()), { code: "unavailable" });
    answerWith(200, "");
    assert.equal(await language.identityPowParams(), null);
});

test("an unset or refused storeUrl is invalid store-url and sends nothing", async () => {
    const refused = { code: "invalid", reason: "store-url" };
    for (const settings of [
        {},
        { storeUrl: "" },
        { storeUrl: 5 },
        { storeUrl: "ftp://127.0.0.1" },
        { storeUrl: "http://store.example" },
        { storeUrl: "http://store.example\\@127.0.0.1" },
        { storeUrl: "http://127.0.0.1@store.example" },
        { storeUrl: "http://127.0.0.1.example" },
        { storeUrl: "http://128.0.0.1" },
        { storeUrl: "http://[::2]:80" },
        { storeUrl: "127.0.0.1:8080" },
        { storeUrl: "http://" },
    ]) {
        fake.settings = settings;
        assert.deepEqual(await refusalOf(() => language.identityPowParams()), refused, JSON.stringify(settings));
    }
    assert.equal(fake.calls.length, 0);
});

test("https and plain http to a loopback address are allowed", async () => {
    for (const url of [
        "https://store.example",
        "http://localhost:8080",
        "http://127.0.0.1:8080/base/",
        "http://127.9.9.9",
        "http://[::1]:8080",
        "http://[0:0:0:0:0:0:0:1]",
    ]) {
        fake.settings = { storeUrl: url };
        fake.calls = [];
        answerWith(200, { bits: 1 });
        assert.deepEqual(await language.identityPowParams(), { bits: 1 }, url);
        assert.equal(fake.calls.length, 1, url);
    }
    fake.settings = { storeUrl: "http://127.0.0.1:8080/base/" };
    await language.identityPowParams();
    assert.equal(fake.calls.at(-1).url, "http://127.0.0.1:8080/base/v1/pow");
});

test("the store URL is read on every call", async () => {
    await language.identityPowParams();
    fake.settings = { storeUrl: "http://127.0.0.1:9200" };
    await language.identityPowParams();
    assert.deepEqual(fake.calls.map((c) => c.url), [`${STORE}/v1/pow`, "http://127.0.0.1:9200/v1/pow"]);
});

test("the profile calls keep working in the KV beside the identity calls", async () => {
    const content = { did: "did:key:test", perspective: { links: [] } };
    assert.equal(await language.expressionCreate(content), "did:key:test");
    assert.equal((await language.expressionGet("did:key:test")).data.did, "did:key:test");
    assert.equal(fake.calls.length, 0);
});
