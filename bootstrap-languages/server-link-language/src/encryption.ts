/**
 * E2E encryption for room links.
 *
 * ## Room keys, sealed to members' DIDs
 *
 * A room key version is a random AES-256-GCM key. Whoever holds it seals it
 * to a member with `sealToDid`: the X25519 form of the Ed25519 key in the
 * member's `did:key` (RFC 7748 map), an ephemeral X25519 ECDH, HKDF-SHA256
 * and AES-256-GCM (docs-src/host-contract.md "Sealed boxes"). The member's
 * executor opens it with the `agentOpenSealed` host import, from the agent's
 * own key; the language never holds an agent secret. Any member's X25519
 * key follows from its DID, so the room admin seals each new version to
 * every ACL member, including one that never connected, and any member
 * holding a version can grant it to a member lacking it. The server stores
 * and relays the boxes and never sees a room key.
 *
 * ## Link confidentiality
 *
 * A commit travels as one batch: `sealBatch` brotli-compresses the JSON of
 * the whole diff (every LinkExpression with its author, timestamp, proof and
 * data) and encrypts it with one AES-256-GCM under the room's latest key.
 * Beside the batch go only the link hashes it adds and removes, in the
 * clear, for the server's OR-Set. `openBatch` reverses it.
 */

import { ed25519, x25519 } from "@noble/curves/ed25519";
import { gcm } from "@noble/ciphers/aes";
import { sha256 } from "@noble/hashes/sha2";
import { hkdf } from "@noble/hashes/hkdf";

import type { AgentAdapter } from "./adapters.js";
import type {
    BatchCommit,
    EncryptedBatch,
    KeysResponseEntry,
    LinkExpression,
    PerspectiveDiff,
    SealedBox,
} from "./types.js";

export const AES_KEY_BYTES = 32; // AES-256
export const AES_NONCE_BYTES = 12; // standard GCM nonce size

// ---------------------------------------------------------------------------
// Byte / hex helpers
// ---------------------------------------------------------------------------

export function bytesToHex(bytes: Uint8Array): string {
    let out = "";
    for (let i = 0; i < bytes.length; i++) {
        out += bytes[i].toString(16).padStart(2, "0");
    }
    return out;
}

const HEX_PAIR = /^[0-9a-fA-F]{2}$/;

export function hexToBytes(hex: string): Uint8Array {
    const clean = hex.trim();
    if (clean.length % 2 !== 0) {
        throw new Error(`hexToBytes: odd-length hex string (${clean.length} chars)`);
    }
    const out = new Uint8Array(clean.length / 2);
    for (let i = 0; i < out.length; i++) {
        const byte = clean.substring(i * 2, i * 2 + 2);
        if (!HEX_PAIR.test(byte)) {
            throw new Error(`hexToBytes: invalid hex byte "${byte}" at offset ${i * 2}`);
        }
        out[i] = parseInt(byte, 16);
    }
    return out;
}

export function bytesToBase64(bytes: Uint8Array): string {
    let binary = "";
    for (let i = 0; i < bytes.length; i++) binary += String.fromCharCode(bytes[i]);
    return btoa(binary);
}

export function base64ToBytes(b64: string): Uint8Array {
    const binary = atob(b64.trim());
    const out = new Uint8Array(binary.length);
    for (let i = 0; i < binary.length; i++) out[i] = binary.charCodeAt(i);
    return out;
}

function utf8ToBytes(str: string): Uint8Array {
    return new TextEncoder().encode(str);
}

function bytesToUtf8(bytes: Uint8Array): string {
    return new TextDecoder().decode(bytes);
}

/** Cryptographically secure random bytes via the WebCrypto global — present
 * in both the Deno language sandbox (deno_runtime bundles deno_crypto) and
 * Node.js 20+ test environments. */
export function randomBytes(length: number): Uint8Array {
    const out = new Uint8Array(length);
    globalThis.crypto.getRandomValues(out);
    return out;
}

// ---------------------------------------------------------------------------
// Base58btc decoder (minimal — avoids @scure/base dependency)
// ---------------------------------------------------------------------------

const BASE58_ALPHABET = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz";
const BASE58_MAP = new Map<string, number>();
for (let i = 0; i < BASE58_ALPHABET.length; i++) BASE58_MAP.set(BASE58_ALPHABET[i], i);

function base58Decode(input: string): Uint8Array {
    if (input.length === 0) return new Uint8Array(0);
    const bytes: number[] = [0];
    for (const ch of input) {
        const val = BASE58_MAP.get(ch);
        if (val === undefined) throw new Error(`base58: invalid character '${ch}'`);
        let carry = val;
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
    // Preserve leading zeros (base58 '1' == 0x00)
    let leadingZeros = 0;
    for (const ch of input) { if (ch === "1") leadingZeros++; else break; }
    const result = new Uint8Array(leadingZeros + bytes.length);
    bytes.reverse();
    result.set(bytes, leadingZeros);
    return result;
}

// ---------------------------------------------------------------------------
// DID:key → Ed25519 public key extraction
// ---------------------------------------------------------------------------

const ED25519_MULTICODEC = new Uint8Array([0xed, 0x01]);

/**
 * Extracts the raw 32-byte Ed25519 public key from a `did:key:z...` string.
 * Only supports ed25519 keys (multicodec prefix 0xed01). Strips any
 * `#fragment` key-id suffix.
 */
function didToEd25519PublicKey(did: string): Uint8Array {
    const base = did.includes("#") ? did.slice(0, did.indexOf("#")) : did;
    const prefix = "did:key:";
    if (!base.startsWith(prefix)) throw new Error(`not a did:key DID: ${did}`);
    const multibase = base.slice(prefix.length);
    if (!multibase.startsWith("z")) throw new Error(`unsupported multibase: ${did}`);
    const decoded = base58Decode(multibase.slice(1));
    if (decoded.length !== 34 || decoded[0] !== ED25519_MULTICODEC[0] || decoded[1] !== ED25519_MULTICODEC[1]) {
        throw new Error(`unsupported did:key type: ${did}`);
    }
    return decoded.slice(2);
}

// ---------------------------------------------------------------------------
// Room keys sealed to DIDs (the executor's sealed boxes)
// ---------------------------------------------------------------------------

/** HKDF `info` of every sealed box, as `rust-executor/src/agent/sealed_box.rs` has it. */
export const SEALED_BOX_INFO = "ad4m:sealed-box:v1";

/** Generates a fresh random 32-byte AES-256 room key. */
export function generateRoomKey(): Uint8Array {
    return randomBytes(AES_KEY_BYTES);
}

export const ROOM_KEY_COMMITMENT_INFO = "ad4m:room-key-commitment:v1";

/**
 * The admin's commitment to a room key version, published with the rotation:
 * SHA-256 of a domain tag and the key, hex. A member keeps an opened key only
 * if it matches, so a granter cannot hand it a wrong key that decrypts.
 */
export function roomKeyCommitment(roomKey: Uint8Array): string {
    const tag = utf8ToBytes(ROOM_KEY_COMMITMENT_INFO);
    const input = new Uint8Array(tag.length + roomKey.length);
    input.set(tag);
    input.set(roomKey, tag.length);
    return bytesToHex(sha256(input));
}

export function deriveSealKey(sharedSecret: Uint8Array, ephemeralPublicKey: Uint8Array, recipientPublicKey: Uint8Array): Uint8Array {
    const salt = new Uint8Array(64);
    salt.set(ephemeralPublicKey);
    salt.set(recipientPublicKey, 32);
    return hkdf(sha256, sharedSecret, salt, utf8ToBytes(SEALED_BOX_INFO), AES_KEY_BYTES);
}

/**
 * Seals `plaintext` to the agent `did`, which only that agent's executor
 * opens. Needs only the DID. `ephemeralSecret` and `nonce` are for test
 * vectors only.
 */
export function sealToDid(
    did: string,
    plaintext: Uint8Array,
    ephemeralSecret: Uint8Array = randomBytes(32),
    nonce: Uint8Array = randomBytes(AES_NONCE_BYTES),
): SealedBox {
    const recipientPublicKey = ed25519.utils.toMontgomery(didToEd25519PublicKey(did));
    const ephemeralPublicKey = x25519.getPublicKey(ephemeralSecret);
    const sharedSecret = x25519.getSharedSecret(ephemeralSecret, recipientPublicKey);
    const ciphertext = gcm(deriveSealKey(sharedSecret, ephemeralPublicKey, recipientPublicKey), nonce).encrypt(plaintext);
    return {
        ephemeralPublicKey: bytesToHex(ephemeralPublicKey),
        nonce: bytesToHex(nonce),
        ciphertext: bytesToHex(ciphertext),
    };
}

/**
 * Opens a room key sealed to this agent. Throws for a box sealed to anyone
 * else, an altered box, or a sealed value that is not a 32-byte key.
 */
export function openRoomKey(agent: Pick<AgentAdapter, "openSealed">, sealed: SealedBox): Uint8Array {
    const roomKey = hexToBytes(agent.openSealed(sealed));
    if (roomKey.length !== AES_KEY_BYTES) {
        throw new Error(`a room key has ${AES_KEY_BYTES} bytes, the box held ${roomKey.length}`);
    }
    return roomKey;
}

/**
 * Whether this agent's executor opens a box sealed to `did` right now. While it
 * cannot use the agent's key (a locked agent), every box fails to open, and
 * none of them is spoiled.
 */
export function opensOwnBoxes(agent: Pick<AgentAdapter, "openSealed">, did: string): boolean {
    const probe = generateRoomKey();
    try {
        return bytesToHex(openRoomKey(agent, sealToDid(did, probe))) === bytesToHex(probe);
    } catch {
        return false;
    }
}

// ---------------------------------------------------------------------------
// Key ring
// ---------------------------------------------------------------------------

/** Ordered map of key version → decrypted room key. */
export type KeyRing = Map<number, Uint8Array>;

/**
 * The versions sealed to this agent whose box opens to the key the rotation
 * committed to. A box that does not open, or opens to another key (a member
 * granted a wrong one), is `spoiled`: left out with a log line, so it costs
 * that version, not the room, and the caller drops it so it is granted again.
 * When none opens, the ring is empty and the caller treats the agent as
 * holding no key ("pending").
 */
export function buildKeyRing(
    entries: KeysResponseEntry[],
    agent: Pick<AgentAdapter, "openSealed">,
): { ring: KeyRing; spoiled: number[] } {
    const ring: KeyRing = new Map();
    const spoiled: number[] = [];
    const failures: string[] = [];
    for (const entry of entries) {
        try {
            const key = openRoomKey(agent, entry.encryptedKey);
            if (roomKeyCommitment(key) !== entry.commitment) {
                throw new Error("the key does not match the rotation's commitment");
            }
            ring.set(entry.version, key);
        } catch (err) {
            spoiled.push(entry.version);
            failures.push(`version ${entry.version}: ${err instanceof Error ? err.message : String(err)}`);
        }
    }
    if (failures.length > 0) {
        console.error(`[server-link-language] room key versions that do not open: ${failures.join("; ")}`);
    }
    return { ring, spoiled };
}

export function latestKeyVersion(ring: KeyRing): number {
    let max = 0;
    for (const v of ring.keys()) {
        if (v > max) max = v;
    }
    return max;
}

// ---------------------------------------------------------------------------
// Commit batches (room key, brotli, AES-256-GCM)
// ---------------------------------------------------------------------------

/**
 * `status` is optional on LinkExpression. Spreading this
 * in (rather than always assigning `status: link.status`) keeps an absent
 * status truly absent from the reconstructed object instead of leaving a
 * `status: undefined` own-property behind — which would otherwise fail
 * strict deep-equality checks and any `"status" in link` guard elsewhere.
 */
export function statusField(status: string | undefined): { status?: string } {
    return status !== undefined ? { status } : {};
}

/**
 * A link's hash on the wire, in a batch's `added` and `removed`: SHA-256 of
 * the canonical plaintext fields, the same inputs as the server's linkHash.
 * The server's OR-Set and revision work on these hashes alone.
 *
 * WebCrypto, not a JS SHA-256: the executor runs language JS without V8's
 * optimising tiers (`--max-opt=0`), where a JS SHA-256 costs some 0.15 ms a
 * link and a large room's join spends most of its time hashing.
 */
export async function wireLinkHash(link: LinkExpression): Promise<string> {
    const canonical = JSON.stringify({
        source: link.data.source,
        predicate: link.data.predicate ?? null,
        target: link.data.target,
        author: link.author,
        timestamp: link.timestamp,
    });
    return bytesToHex(new Uint8Array(await crypto.subtle.digest("SHA-256", utf8ToBytes(canonical) as Uint8Array<ArrayBuffer>)));
}

/**
 * The most bytes the JSON of one batch's diff may take, before compression.
 * The server's request limit is a different one: it counts the whole request
 * body, base64 ciphertext and hash lists included. `sealBatch` does not seal a larger
 * diff, and `openBatch` stops decompressing past it, so a small compressed
 * batch cannot expand without bound in a receiving executor.
 */
export const MAX_BATCH_BYTES = 10 * 1024 * 1024;

function tooLarge(): Error {
    return new Error(`the batch's JSON takes more than MAX_BATCH_BYTES (${MAX_BATCH_BYTES})`);
}

/** Runs `bytes` through a compression or decompression stream; throws once the output passes `limit` bytes. */
async function transform(
    bytes: Uint8Array,
    stream: CompressionStream | DecompressionStream,
    limit = Infinity,
): Promise<Uint8Array> {
    const writer = stream.writable.getWriter();
    const written = writer.write(bytes as Uint8Array<ArrayBuffer>).then(() => writer.close());
    // A stream that errors or is cancelled rejects this too, after the read below throws: it must not go unhandled.
    written.catch(() => undefined);
    const chunks: Uint8Array[] = [];
    let length = 0;
    const reader = stream.readable.getReader();
    for (;;) {
        const { done, value } = await reader.read();
        if (done) break;
        length += value.length;
        if (length > limit) {
            await reader.cancel();
            throw tooLarge();
        }
        chunks.push(value);
    }
    await written;
    const out = new Uint8Array(length);
    let offset = 0;
    for (const chunk of chunks) {
        out.set(chunk, offset);
        offset += chunk.length;
    }
    return out;
}

/** Brotli, which the executor's Deno and Node both provide. The links of a
 *  batch repeat their author, proof key and predicates, so they compress well. */
const BROTLI = "brotli" as CompressionFormat;

/**
 * AES-256-GCM over a batch, through WebCrypto: a JS AES costs some 0.3 ms a
 * KB where the executor runs language JS without V8's optimising tiers. The
 * same cipher as `gcm` (nonce of `AES_NONCE_BYTES`, 16-byte tag appended).
 * A wrong key or a changed ciphertext rejects.
 */
async function batchCipher(
    direction: "encrypt" | "decrypt",
    key: Uint8Array,
    nonce: Uint8Array,
    data: Uint8Array,
): Promise<Uint8Array> {
    const cryptoKey = await crypto.subtle.importKey("raw", key as Uint8Array<ArrayBuffer>, "AES-GCM", false, [direction]);
    const params = { name: "AES-GCM", iv: nonce as Uint8Array<ArrayBuffer> };
    const out = direction === "encrypt"
        ? await crypto.subtle.encrypt(params, cryptoKey, data as Uint8Array<ArrayBuffer>)
        : await crypto.subtle.decrypt(params, cryptoKey, data as Uint8Array<ArrayBuffer>);
    return new Uint8Array(out);
}

/**
 * Seals `diff` for the wire as one batch commit: the JSON of the whole diff,
 * brotli-compressed, then AES-256-GCM under `roomKey` with a fresh nonce.
 * The server sees only the ciphertext and the hashes (`wireLinkHash`) of the
 * links it adds and removes.
 */
export async function sealBatch(diff: PerspectiveDiff, roomKey: Uint8Array, keyVersion: number): Promise<BatchCommit> {
    const plaintext = utf8ToBytes(JSON.stringify({ additions: diff.additions, removals: diff.removals }));
    if (plaintext.length > MAX_BATCH_BYTES) throw tooLarge();
    const compressed = await transform(plaintext, new CompressionStream(BROTLI));
    const nonce = randomBytes(AES_NONCE_BYTES);
    return {
        batch: {
            ciphertext: bytesToBase64(await batchCipher("encrypt", roomKey, nonce, compressed)),
            nonce: bytesToBase64(nonce),
            key_version: keyVersion,
        },
        added: await Promise.all(diff.additions.map(wireLinkHash)),
        removed: await Promise.all(diff.removals.map(wireLinkHash)),
    };
}

const isText = (value: unknown): value is string => typeof value === "string";
/** The executor reads a missing or null text of a link as an empty one. */
const isOptionalText = (value: unknown): boolean => value === undefined || value === null || isText(value);
const LINK_STATUSES: readonly unknown[] = [undefined, null, "SHARED", "LOCAL", "shared", "local"];

/**
 * Whether the executor can read `raw` as a link: the types of `LinkExpression` in
 * rust-executor/src/types/core.rs, no stricter and no looser. A member of the room writes the batch,
 * and the server cannot read it, so nothing else checks these types. A link the executor cannot read
 * makes the emit throw, and an emit that throws leaves its entry to apply again: that one entry would
 * stop the sync of every member for good.
 */
function isLinkExpression(raw: unknown): raw is LinkExpression {
    const link = raw as { author?: unknown; timestamp?: unknown; status?: unknown; data?: Record<string, unknown>; proof?: Record<string, unknown> } | null;
    if (!link || typeof link !== "object" || !isText(link.author) || !link.author || !isText(link.timestamp)) return false;
    const { data, proof } = link;
    if (!data || typeof data !== "object" || Array.isArray(data) || !proof || typeof proof !== "object" || Array.isArray(proof)) return false;
    const anchor = proof.anchor ?? 0;
    return isOptionalText(data.source) && isOptionalText(data.target) && isOptionalText(data.predicate) &&
        isText(proof.key) && isText(proof.signature) && Number.isSafeInteger(anchor) && (anchor as number) >= 0 &&
        LINK_STATUSES.includes(link.status);
}

/** The link a batch's JSON holds at one position, or a throw when the executor could not read it. */
function batchLink(raw: unknown): LinkExpression {
    if (!isLinkExpression(raw)) {
        throw new Error("openBatch: an item of the batch is not a link expression {author, timestamp, proof, data}");
    }
    return {
        author: raw.author,
        timestamp: raw.timestamp,
        proof: raw.proof,
        ...statusField(raw.status),
        data: raw.data,
    };
}

/**
 * Reverses `sealBatch` with the key the batch names from `ring`. Throws when
 * the ring lacks that version, the key does not open the ciphertext (wrong
 * key, tampering), or the content is not a compressed diff of links.
 */
export async function openBatch(batch: EncryptedBatch, ring: KeyRing): Promise<PerspectiveDiff> {
    const key = ring.get(batch.key_version);
    if (!key) {
        throw new Error(`openBatch: no key for version ${batch.key_version} (have ${[...ring.keys()].join(", ")})`);
    }
    const compressed = await batchCipher("decrypt", key, base64ToBytes(batch.nonce), base64ToBytes(batch.ciphertext));
    const json = await transform(compressed, new DecompressionStream(BROTLI), MAX_BATCH_BYTES);
    const parsed = JSON.parse(bytesToUtf8(json)) as {
        additions?: unknown;
        removals?: unknown;
    };
    if (!parsed || !Array.isArray(parsed.additions) || !Array.isArray(parsed.removals)) {
        throw new Error("openBatch: the batch is not {additions, removals}");
    }
    return { additions: parsed.additions.map(batchLink), removals: parsed.removals.map(batchLink) };
}
