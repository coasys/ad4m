import { describe, it } from "node:test";
import assert from "node:assert/strict";

import { ed25519, x25519 } from "@noble/curves/ed25519";
import { gcm } from "@noble/ciphers/aes";
import { sha256 } from "@noble/hashes/sha2";
import { hkdf } from "@noble/hashes/hkdf";

import {
    MAX_MESSAGE_BYTES,
    MESSAGE_PREDICATE,
    messageOf,
    openMessage,
    openMessages,
    sealMessage,
    type LinkExpression,
    type PerspectiveExpression,
} from "../src/messages.ts";
import { bytesToHex, hexToBytes, sealToDid, type SealedBox } from "../src/seal.ts";

const BASE58 = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz";

function base58Encode(bytes: Uint8Array): string {
    const digits = [0];
    for (const byte of bytes) {
        let carry = byte;
        for (let i = 0; i < digits.length; i++) {
            carry += digits[i] << 8;
            digits[i] = carry % 58;
            carry = (carry / 58) | 0;
        }
        while (carry > 0) {
            digits.push(carry % 58);
            carry = (carry / 58) | 0;
        }
    }
    let out = "";
    for (const byte of bytes) {
        if (byte !== 0) break;
        out += "1";
    }
    return out + digits.reverse().map((d) => BASE58[d]).join("");
}

/** An agent with its Ed25519 secret, opening boxes as the executor does (`agent/sealed_box.rs`). */
class Agent {
    readonly secret = ed25519.utils.randomPrivateKey();
    readonly did = `did:key:z${base58Encode(new Uint8Array([0xed, 0x01, ...ed25519.getPublicKey(this.secret)]))}`;

    open = (sealed: SealedBox): string => {
        const secret = ed25519.utils.toMontgomerySecret(this.secret);
        const ephemeral = hexToBytes(sealed.ephemeralPublicKey);
        const recipient = x25519.getPublicKey(secret);
        const salt = new Uint8Array(64);
        salt.set(ephemeral);
        salt.set(recipient, 32);
        const key = hkdf(sha256, x25519.getSharedSecret(secret, ephemeral), salt, new TextEncoder().encode("ad4m:sealed-box:v1"), 32);
        return bytesToHex(gcm(key, hexToBytes(sealed.nonce)).decrypt(hexToBytes(sealed.ciphertext)));
    };
}

function message(author: string, text = "hello"): PerspectiveExpression {
    return {
        author,
        timestamp: "2026-12-17T20:00:00.000Z",
        data: { links: [{ author, timestamp: "2026-12-17T20:00:00.000Z", data: { source: "ad4m://self", predicate: "ad4m://body", target: `literal:string:${text}` }, proof: { signature: "aa", key: `${author}#k` } }] },
        proof: { signature: "bb", key: `${author}#k` },
    };
}

function messageLink(recipient: string, body: PerspectiveExpression): LinkExpression {
    return {
        author: body.author,
        timestamp: "2026-12-17T20:00:01.000Z",
        data: { source: recipient, predicate: MESSAGE_PREDICATE, target: `literal:json:${encodeURIComponent(JSON.stringify(body))}` },
        proof: { signature: "cc", key: `${body.author}#k` },
    };
}

describe("seal", () => {
    it("seals the box the executor opens", () => {
        // The vector rust-executor/src/agent/sealed_box.rs and the server link language pin:
        // the agent of Ed25519 seed 0x01 * 32, ephemeral secret 0x02 * 32, nonce 0x03 * 12.
        const secret = new Uint8Array(32).fill(1);
        const did = `did:key:z${base58Encode(new Uint8Array([0xed, 0x01, ...ed25519.getPublicKey(secret)]))}`;
        assert.equal(did, "did:key:z6Mkon3Necd6NkkyfoGoHxid2znGc59LU3K7mubaRcFbLfLX");
        const sealed = sealToDid(did, new TextEncoder().encode("ad4m room key v1"), new Uint8Array(32).fill(2), new Uint8Array(12).fill(3));
        assert.deepEqual(sealed, {
            ephemeralPublicKey: "ce8d3ad1ccb633ec7b70c17814a5c76ecd029685050d344745ba05870e587d59",
            nonce: "030303030303030303030303",
            ciphertext: "11b99acbd7bdf173901c669b2ed8c4794cb801ac9c2ac9642531fd873dfde2cc",
        });
    });
});

describe("messages", () => {
    const bob = new Agent();
    const alice = new Agent();

    it("a sealed message link opens to itself, for the recipient only", () => {
        const link = messageLink(bob.did, message(alice.did));
        const sealed = sealMessage(link, bob.did);
        assert.deepEqual(openMessage(sealed, bob.did, bob.open), link);
        assert.deepEqual(messageOf(link, bob.did), message(alice.did));
        assert.throws(() => openMessage(sealed, bob.did, alice.open));
    });

    it("leaves out a box that does not open and keeps the rest", () => {
        const kept = messageLink(bob.did, message(alice.did, "kept"));
        const forAlice = sealMessage(messageLink(alice.did, message(bob.did)), alice.did);
        const opened = openMessages([forAlice, sealMessage(kept, bob.did)], bob.did, bob.open);
        assert.deepEqual(opened, [kept]);
    });

    it("refuses a link that is not a message to the recipient", () => {
        const link = messageLink(bob.did, message(alice.did));
        assert.throws(() => sealMessage(link, alice.did), /starts at the recipient/);
        assert.throws(() => sealMessage({ ...link, data: { ...link.data, predicate: "ad4m://other" } }, bob.did), /predicate/);
        assert.throws(() => sealMessage({ ...link, data: { ...link.data, target: "literal:string:hi" } }, bob.did), /literal:json:/);
        assert.throws(() => sealMessage({ ...link, author: bob.did }, bob.did), /signed by the message's author/);
    });

    it("refuses a message larger than the network takes", () => {
        const link = messageLink(bob.did, message(alice.did, "x".repeat(MAX_MESSAGE_BYTES)));
        assert.throws(() => sealMessage(link, bob.did), /at most/);
    });
});
