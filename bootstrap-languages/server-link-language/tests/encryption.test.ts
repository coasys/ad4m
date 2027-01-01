/**
 * Tests for src/encryption.ts — room keys sealed to members' DIDs in the
 * executor's sealed-box format, and commit batches (brotli, then AES-256-GCM). No mocking
 * of the crypto primitives: the mock agents open with the noble reference
 * of the executor's opening (tests/sealed-box.ts), so a broken wire format
 * or a swapped key fails the round trip.
 */

import { describe, it } from "node:test";
import assert from "node:assert/strict";
import { ed25519, x25519 } from "@noble/curves/ed25519";
import { gcm } from "@noble/ciphers/aes";
import { brotliCompressSync, brotliDecompressSync, constants as zlibConstants } from "node:zlib";

import type { AgentAdapter } from "../src/adapters.js";
import {
    AES_KEY_BYTES,
    buildKeyRing,
    bytesToBase64,
    bytesToHex,
    base64ToBytes,
    generateRoomKey,
    hexToBytes,
    latestKeyVersion,
    MAX_BATCH_BYTES,
    openRoomKey,
    openBatch,
    opensOwnBoxes,
    randomBytes,
    roomKeyCommitment,
    sealBatch,
    sealToDid,
    wireLinkHash,
} from "../src/encryption.js";
import type { EncryptedBatch, LinkExpression, SealedBox } from "../src/types.js";
import { didForEd25519PublicKey, openSealed } from "./sealed-box.js";

/** An agent whose executor opens like the real one. */
class OpeningAgent implements AgentAdapter {
    readonly secret: Uint8Array;
    readonly didValue: string;
    constructor(secret: Uint8Array = ed25519.utils.randomPrivateKey()) {
        this.secret = secret;
        this.didValue = didForEd25519PublicKey(ed25519.getPublicKey(secret));
    }
    did(): string {
        return this.didValue;
    }
    signStringHex(): string {
        throw new Error("room keys need no signature");
    }
    openSealed(sealed: SealedBox): string {
        return bytesToHex(openSealed(sealed, this.secret));
    }
}

// ---------------------------------------------------------------------------
// hex helpers
// ---------------------------------------------------------------------------

describe("encryption: hex helpers", () => {
    it("round-trips bytes through hex", () => {
        const bytes = randomBytes(32);
        assert.deepEqual(hexToBytes(bytesToHex(bytes)), bytes);
    });

    it("throws on odd-length hex", () => {
        assert.throws(() => hexToBytes("abc"));
    });

    it("throws on invalid hex characters", () => {
        assert.throws(() => hexToBytes("zz"));
    });
});

// ---------------------------------------------------------------------------
// The executor's sealed box, pinned on both sides
// ---------------------------------------------------------------------------

describe("encryption: the sealed box format", () => {
    // `rust-executor/src/agent/sealed_box.rs` pins the same values. Changing
    // either side makes every room key sealed so far unreadable.
    const secret = new Uint8Array(32).fill(1);

    it("maps a did:key's Ed25519 key to X25519 like the executor", () => {
        const did = didForEd25519PublicKey(ed25519.getPublicKey(secret));
        assert.equal(did, "did:key:z6Mkon3Necd6NkkyfoGoHxid2znGc59LU3K7mubaRcFbLfLX");
        const x25519Public = ed25519.utils.toMontgomery(ed25519.getPublicKey(secret));
        const x25519Secret = ed25519.utils.toMontgomerySecret(secret);
        assert.equal(bytesToHex(x25519Public), "1b1b58dd50ea14b60da17b790cd02754d970c9bab864ebb3c0f3016fe51d3f57");
        assert.equal(bytesToHex(x25519Secret), "58e86efb75fa4e2c410f46e16de9f6acae1a1703528651b69bc176c088bef36e");
        assert.deepEqual(x25519.getPublicKey(x25519Secret), x25519Public, "the two maps agree");
    });

    it("seals the box the executor opens", () => {
        const did = didForEd25519PublicKey(ed25519.getPublicKey(secret));
        const sealed = sealToDid(
            did,
            new TextEncoder().encode("ad4m room key v1"),
            new Uint8Array(32).fill(2),
            new Uint8Array(12).fill(3),
        );
        assert.deepEqual(sealed, {
            ephemeralPublicKey: "ce8d3ad1ccb633ec7b70c17814a5c76ecd029685050d344745ba05870e587d59",
            nonce: "030303030303030303030303",
            ciphertext: "11b99acbd7bdf173901c669b2ed8c4794cb801ac9c2ac9642531fd873dfde2cc",
        });
        assert.equal(new TextDecoder().decode(openSealed(sealed, secret)), "ad4m room key v1");
    });
});

// ---------------------------------------------------------------------------
// Room keys sealed to DIDs
// ---------------------------------------------------------------------------

describe("encryption: sealToDid / openRoomKey", () => {
    it("seals a room key to a member by DID alone, and the member opens it", () => {
        const member = new OpeningAgent();
        const roomKey = generateRoomKey();

        const sealed = sealToDid(member.did(), roomKey);
        assert.deepEqual(openRoomKey(member, sealed), roomKey);
    });

    it("produces a different box each time (fresh ephemeral key + nonce)", () => {
        const member = new OpeningAgent();
        const roomKey = generateRoomKey();
        const box1 = sealToDid(member.did(), roomKey);
        const box2 = sealToDid(member.did(), roomKey);
        assert.notEqual(box1.ephemeralPublicKey, box2.ephemeralPublicKey);
        assert.notEqual(box1.ciphertext, box2.ciphertext);
        assert.deepEqual(openRoomKey(member, box1), roomKey);
        assert.deepEqual(openRoomKey(member, box2), roomKey);
    });

    it("another agent cannot open it", () => {
        const member = new OpeningAgent();
        const impostor = new OpeningAgent();
        const sealed = sealToDid(member.did(), generateRoomKey());
        assert.throws(() => openRoomKey(impostor, sealed));
    });

    it("refuses a sealed value that is not a room key", () => {
        const member = new OpeningAgent();
        const sealed = sealToDid(member.did(), new Uint8Array(16));
        assert.throws(() => openRoomKey(member, sealed), /32 bytes/);
    });

    it("generateRoomKey returns AES_KEY_BYTES (32) random bytes", () => {
        const key = generateRoomKey();
        assert.equal(key.length, AES_KEY_BYTES);
        assert.notDeepEqual(key, generateRoomKey());
    });
});

// ---------------------------------------------------------------------------
// Commit batches
// ---------------------------------------------------------------------------

function makeLink(overrides?: Partial<LinkExpression["data"]>): LinkExpression {
    return {
        author: "did:key:z6MkAuthor",
        timestamp: "2026-01-01T00:00:00.000Z",
        data: {
            source: "channel://main",
            target: "expr://msg-001",
            predicate: "flux://has_message",
            ...overrides,
        },
        proof: { signature: "sig", key: "key" },
    };
}

/** A batch built by hand from `content`: Node's brotli, then AES-256-GCM, the format `sealBatch` writes. */
function handBatch(content: unknown, key: Uint8Array, keyVersion = 1): EncryptedBatch {
    const nonce = randomBytes(12);
    const compressed = new Uint8Array(brotliCompressSync(Buffer.from(JSON.stringify(content))));
    return { ciphertext: bytesToBase64(gcm(key, nonce).encrypt(compressed)), nonce: bytesToBase64(nonce), key_version: keyVersion };
}

describe("encryption: sealBatch / openBatch", () => {
    it("seals a diff into one batch, with only the link hashes in the clear, and opens it back", async () => {
        const key = generateRoomKey();
        const added = [makeLink(), { ...makeLink({ target: "expr://msg-002" }), status: "shared" }];
        const removed = [makeLink({ target: "expr://gone" })];
        const sealed = await sealBatch({ additions: added, removals: removed }, key, 2);

        assert.deepEqual(Object.keys(sealed).sort(), ["added", "batch", "removed"]);
        assert.deepEqual(Object.keys(sealed.batch).sort(), ["ciphertext", "key_version", "nonce"]);
        assert.equal(sealed.batch.key_version, 2);
        assert.deepEqual(sealed.added, await Promise.all(added.map(wireLinkHash)));
        assert.deepEqual(sealed.removed, await Promise.all(removed.map(wireLinkHash)));
        assert.deepEqual(await openBatch(sealed.batch, new Map([[2, key]])), { additions: added, removals: removed });
    });

    it("compresses before it encrypts: the plaintext under the key is standard brotli of the diff's JSON", async () => {
        const key = generateRoomKey();
        const additions = Array.from({ length: 50 }, (_, i) => makeLink({ target: `expr://msg-${i}` }));
        const sealed = await sealBatch({ additions, removals: [] }, key, 1);
        const plaintext = gcm(key, base64ToBytes(sealed.batch.nonce)).decrypt(base64ToBytes(sealed.batch.ciphertext));
        const json = JSON.stringify({ additions, removals: [] });
        assert.equal(brotliDecompressSync(plaintext).toString("utf8"), json);
        assert.ok(plaintext.length < json.length / 4, `${plaintext.length} compressed bytes for ${json.length} of JSON`);
    });

    it("opens a batch Node's brotli wrote, so the format is not tied to one runtime's stream", async () => {
        const key = generateRoomKey();
        const diff = { additions: [makeLink()], removals: [] };
        assert.deepEqual(await openBatch(handBatch(diff, key), new Map([[1, key]])), diff);
    });

    it("keeps nothing in the clear: no field of a link shows in the batch", async () => {
        const sealed = await sealBatch({ additions: [makeLink({ source: "s3cr3t://topic" })], removals: [] }, generateRoomKey(), 1);
        assert.equal(JSON.stringify(sealed).includes("s3cr3t"), false);
        assert.equal(JSON.stringify(sealed).includes("z6MkAuthor"), false);
        assert.match(sealed.batch.nonce, /^[A-Za-z0-9+/]{16}$/, "a 12-byte nonce is 16 base64 characters");
    });

    it("uses a fresh nonce per batch", async () => {
        const key = generateRoomKey();
        const diff = { additions: [makeLink()], removals: [] };
        const [a, b] = [await sealBatch(diff, key, 1), await sealBatch(diff, key, 1)];
        assert.notEqual(a.batch.nonce, b.batch.nonce);
        assert.notEqual(a.batch.ciphertext, b.batch.ciphertext);
    });

    it("refuses a batch the key does not open, or a version the ring lacks", async () => {
        const sealed = await sealBatch({ additions: [makeLink()], removals: [] }, generateRoomKey(), 1);
        await assert.rejects(openBatch(sealed.batch, new Map([[1, generateRoomKey()]])));
        await assert.rejects(openBatch(sealed.batch, new Map([[2, generateRoomKey()]])), /no key for version 1/);
    });

    it("refuses content that is not brotli, not a diff, or holds something that is not a link", async () => {
        const key = generateRoomKey();
        const ring = new Map([[1, key]]);
        const nonce = randomBytes(12);
        const raw: EncryptedBatch = {
            ciphertext: bytesToBase64(gcm(key, nonce).encrypt(new TextEncoder().encode("not brotli"))),
            nonce: bytesToBase64(nonce),
            key_version: 1,
        };
        await assert.rejects(openBatch(raw, ring));
        await assert.rejects(openBatch(handBatch([makeLink()], key), ring), /not \{additions, removals\}/);
        // Author, timestamp and proof always travel inside the batch: a link's data alone is not a link.
        const dataOnly = { additions: [{ source: "s", predicate: "p", target: "t" }], removals: [] };
        await assert.rejects(openBatch(handBatch(dataOnly, key), ring), /not a link expression/);
    });

    it("refuses a link the executor would not read, whatever field is wrong", async () => {
        const key = generateRoomKey();
        const ring = new Map([[1, key]]);
        const link = makeLink();
        const bad: Record<string, unknown> = {
            "author is a number": { ...link, author: 7 },
            "timestamp is a number": { ...link, timestamp: 7 },
            "source is a number": { ...link, data: { ...link.data, source: 7 } },
            "target is an object": { ...link, data: { ...link.data, target: {} } },
            "predicate is a list": { ...link, data: { ...link.data, predicate: [] } },
            "proof has no key": { ...link, proof: { signature: "sig" } },
            "signature is null": { ...link, proof: { key: "key", signature: null } },
            "anchor is a text": { ...link, proof: { ...link.proof, anchor: "3" } },
            "anchor is negative": { ...link, proof: { ...link.proof, anchor: -1 } },
            "status is unknown": { ...link, status: "secret" },
        };
        for (const [what, raw] of Object.entries(bad)) {
            await assert.rejects(openBatch(handBatch({ additions: [link, raw], removals: [] }, key), ring), /not a link expression/, `${what}, added`);
            await assert.rejects(openBatch(handBatch({ additions: [], removals: [raw] }, key), ring), /not a link expression/, `${what}, removed`);
        }
    });

    it("opens every link the executor reads: no predicate, a null end, an anchor, each status", async () => {
        const key = generateRoomKey();
        const link = makeLink();
        const good = [
            { ...link, data: { source: "s", target: "t" } },
            { ...link, data: { source: null, target: null, predicate: null } },
            { ...link, proof: { ...link.proof, anchor: 3 } },
            { ...link, proof: { ...link.proof, anchor: null } },
            ...["SHARED", "LOCAL", "shared", "local"].map((status) => ({ ...link, status })),
        ];
        const opened = await openBatch(handBatch({ additions: good, removals: [] }, key), new Map([[1, key]]));
        assert.deepEqual(opened.additions, good);
    });

    it("stops decompressing a batch at MAX_BATCH_BYTES: a small brotli bomb does not fill the memory", async () => {
        const key = generateRoomKey();
        const nonce = randomBytes(12);
        // 64 MiB of zeros compress to a few hundred bytes.
        const bomb = brotliCompressSync(Buffer.alloc(64 * 1024 * 1024), {
            params: { [zlibConstants.BROTLI_PARAM_QUALITY]: 1 },
        });
        assert.ok(bomb.length < 100_000);
        const batch: EncryptedBatch = {
            ciphertext: bytesToBase64(gcm(key, nonce).encrypt(new Uint8Array(bomb))),
            nonce: bytesToBase64(nonce),
            key_version: 1,
        };
        await assert.rejects(openBatch(batch, new Map([[1, key]])), /more than MAX_BATCH_BYTES/);
    });

    it("does not seal a diff whose JSON passes MAX_BATCH_BYTES", async () => {
        const huge = makeLink({ target: "x".repeat(MAX_BATCH_BYTES) });
        await assert.rejects(sealBatch({ additions: [huge], removals: [] }, generateRoomKey(), 1), /more than MAX_BATCH_BYTES/);
    });

    it("names a link by the same hash whichever key version carries it, so a removal meets its addition", async () => {
        const ring = new Map([[1, generateRoomKey()], [2, generateRoomKey()]]);
        const link = makeLink();
        const add = await sealBatch({ additions: [link], removals: [] }, ring.get(1)!, 1);
        const remove = await sealBatch({ additions: [], removals: [link] }, ring.get(2)!, 2);
        assert.deepEqual(add.added, remove.removed);
        assert.deepEqual((await openBatch(add.batch, ring)).additions, (await openBatch(remove.batch, ring)).removals);
    });
});

// ---------------------------------------------------------------------------
// Key ring helpers
// ---------------------------------------------------------------------------

describe("encryption: buildKeyRing / latestKeyVersion", () => {
    const entry = (did: string, key: Uint8Array, version: number, committed = key) => ({
        encryptedKey: sealToDid(did, key),
        version,
        commitment: roomKeyCommitment(committed),
    });

    it("builds a KeyRing from the boxes sealed to this agent", () => {
        const agent = new OpeningAgent();
        const rk1 = generateRoomKey();
        const rk2 = generateRoomKey();
        const { ring, spoiled } = buildKeyRing([entry(agent.did(), rk1, 1), entry(agent.did(), rk2, 2)], agent);
        assert.equal(ring.size, 2);
        assert.deepEqual(ring.get(1), rk1);
        assert.deepEqual(ring.get(2), rk2);
        assert.deepEqual(spoiled, []);
    });

    it("spoils a version that does not open, so one bad grant does not lock the room", () => {
        const agent = new OpeningAgent();
        const other = new OpeningAgent();
        const rk1 = generateRoomKey();
        const { ring, spoiled } = buildKeyRing(
            [entry(agent.did(), rk1, 1), entry(other.did(), generateRoomKey(), 2)],
            agent,
        );
        assert.deepEqual([...ring.keys()], [1]);
        assert.deepEqual(ring.get(1), rk1);
        assert.deepEqual(spoiled, [2]);
    });

    it("spoils a version whose box opens to a key other than the committed one", () => {
        const agent = new OpeningAgent();
        const rk1 = generateRoomKey();
        // A member holding version 1 sealed a key of its own under it.
        const { ring, spoiled } = buildKeyRing([entry(agent.did(), generateRoomKey(), 1, rk1)], agent);
        assert.equal(ring.size, 0);
        assert.deepEqual(spoiled, [1]);
    });

    it("spoils a version with no commitment", () => {
        const agent = new OpeningAgent();
        const { ring, spoiled } = buildKeyRing(
            [{ encryptedKey: sealToDid(agent.did(), generateRoomKey()), version: 1 }],
            agent,
        );
        assert.equal(ring.size, 0);
        assert.deepEqual(spoiled, [1]);
    });

    it("is empty when no version opens: the agent waits for a key, and an admin rotates", () => {
        const agent = new OpeningAgent();
        const other = new OpeningAgent();
        const { ring } = buildKeyRing([entry(other.did(), generateRoomKey(), 1)], agent);
        assert.equal(ring.size, 0);
    });

    it("tells a box that is spoiled from an executor that opens nothing now", () => {
        const agent = new OpeningAgent();
        assert.equal(opensOwnBoxes(agent, agent.did()), true, "the agent opens a box sealed to itself");

        // A locked agent: the executor cannot use the key, so every box fails, good ones too.
        const locked: Pick<AgentAdapter, "openSealed"> = {
            openSealed: () => {
                throw new Error("main key not found");
            },
        };
        const rk1 = generateRoomKey();
        const { ring, spoiled } = buildKeyRing([entry(agent.did(), rk1, 1)], locked);
        assert.equal(ring.size, 0);
        assert.deepEqual(spoiled, [1], "the good box failed too");
        assert.equal(opensOwnBoxes(locked, agent.did()), false, "so its failure is not the box's");

        // An executor that answers with bytes other than the box's.
        const wrong: Pick<AgentAdapter, "openSealed"> = { openSealed: () => bytesToHex(generateRoomKey()) };
        assert.equal(opensOwnBoxes(wrong, agent.did()), false);
        assert.equal(opensOwnBoxes(agent, "not a did"), false);
    });

    it("latestKeyVersion returns the highest version", () => {
        const ring = new Map([[1, generateRoomKey()], [3, generateRoomKey()], [2, generateRoomKey()]]);
        assert.equal(latestKeyVersion(ring), 3);
    });

    it("latestKeyVersion returns 0 for an empty ring", () => {
        assert.equal(latestKeyVersion(new Map()), 0);
    });
});


