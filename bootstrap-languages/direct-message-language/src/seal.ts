/**
 * Sealing a message to the recipient's DID.
 *
 * The format is the host's sealed box (docs-src/host-contract.md, "Sealed
 * boxes"): the X25519 form of the Ed25519 key in the recipient's `did:key`,
 * an ephemeral X25519 ECDH, HKDF-SHA256 (salt = ephemeral public key ||
 * recipient key, info "ad4m:sealed-box:v1") and AES-256-GCM, every field
 * hex. Anyone seals from the DID alone; only the recipient's executor opens,
 * with the `agentOpenSealed` host import. The server link language seals the
 * same way (bootstrap-languages/server-link-language/src/encryption.ts).
 */

import { ed25519, x25519 } from "@noble/curves/ed25519";
import { gcm } from "@noble/ciphers/aes";
import { sha256 } from "@noble/hashes/sha2";
import { hkdf } from "@noble/hashes/hkdf";

export interface SealedBox {
    ephemeralPublicKey: string;
    nonce: string;
    ciphertext: string;
}

const SEALED_BOX_INFO = "ad4m:sealed-box:v1";

export function bytesToHex(bytes: Uint8Array): string {
    let out = "";
    for (let i = 0; i < bytes.length; i++) out += bytes[i].toString(16).padStart(2, "0");
    return out;
}

export function hexToBytes(hex: string): Uint8Array {
    const clean = hex.trim();
    if (clean.length % 2 !== 0 || !/^[0-9a-fA-F]*$/.test(clean)) {
        throw new Error("not an even-length hex string");
    }
    const out = new Uint8Array(clean.length / 2);
    for (let i = 0; i < out.length; i++) out[i] = parseInt(clean.substring(i * 2, i * 2 + 2), 16);
    return out;
}

function randomBytes(length: number): Uint8Array {
    const out = new Uint8Array(length);
    globalThis.crypto.getRandomValues(out);
    return out;
}

const BASE58_ALPHABET = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz";

function base58Decode(input: string): Uint8Array {
    const bytes: number[] = [0];
    for (const ch of input) {
        let carry = BASE58_ALPHABET.indexOf(ch);
        if (carry < 0) throw new Error(`base58: invalid character '${ch}'`);
        for (let j = 0; j < bytes.length; j++) {
            carry += bytes[j] * 58;
            bytes[j] = carry & 0xff;
            carry >>= 8;
        }
        while (carry > 0) {
            bytes.push(carry & 0xff);
            carry >>= 8;
        }
    }
    let zeros = 0;
    while (zeros < input.length && input[zeros] === "1") zeros++;
    const result = new Uint8Array(zeros + bytes.length);
    result.set(bytes.reverse(), zeros);
    return result;
}

/** The Ed25519 key of an Ed25519 `did:key` (multicodec 0xed01); a `#fragment` is ignored. */
export function didToEd25519PublicKey(did: string): Uint8Array {
    const base = did.split("#")[0];
    if (!base.startsWith("did:key:z")) throw new Error(`not a base58btc did:key: ${did}`);
    const decoded = base58Decode(base.slice("did:key:z".length));
    if (decoded.length !== 34 || decoded[0] !== 0xed || decoded[1] !== 0x01) {
        throw new Error(`not an Ed25519 did:key: ${did}`);
    }
    return decoded.slice(2);
}

/**
 * Seals `plaintext` to `did`. `ephemeralSecret` and `nonce` are for test
 * vectors only.
 */
export function sealToDid(
    did: string,
    plaintext: Uint8Array,
    ephemeralSecret: Uint8Array = randomBytes(32),
    nonce: Uint8Array = randomBytes(12),
): SealedBox {
    const recipientPublicKey = ed25519.utils.toMontgomery(didToEd25519PublicKey(did));
    const ephemeralPublicKey = x25519.getPublicKey(ephemeralSecret);
    const shared = x25519.getSharedSecret(ephemeralSecret, recipientPublicKey);
    const salt = new Uint8Array(64);
    salt.set(ephemeralPublicKey);
    salt.set(recipientPublicKey, 32);
    const key = hkdf(sha256, shared, salt, new TextEncoder().encode(SEALED_BOX_INFO), 32);
    return {
        ephemeralPublicKey: bytesToHex(ephemeralPublicKey),
        nonce: bytesToHex(nonce),
        ciphertext: bytesToHex(gcm(key, nonce).encrypt(plaintext)),
    };
}
