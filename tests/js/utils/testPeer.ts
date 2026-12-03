import { createHash, generateKeyPairSync, sign as signBytes } from "crypto";
import { base58 } from "./sharedStores.js";

/** A peer this executor has never seen: its own did:key, signing links as the executor does
 *  (sha256 over the link's JSON and the timestamp, Ed25519). */
export function testPeer() {
    const { publicKey, privateKey } = generateKeyPairSync("ed25519");
    const raw = publicKey.export({ format: "der", type: "spki" }).subarray(-32);
    const did = "did:key:z" + base58(Buffer.concat([Buffer.from([0xed, 0x01]), raw]));
    return {
        did,
        link(data: { source: string, predicate: string, target: string }) {
            const timestamp = new Date().toISOString();
            // Field order of the executor's `Link`: predicate, source, target.
            const signed = { predicate: data.predicate, source: data.source, target: data.target };
            const hash = createHash("sha256").update(JSON.stringify(signed)).update(timestamp).digest();
            const signature = signBytes(null, hash, privateKey).toString("hex");
            return { author: did, timestamp, data: signed, proof: { key: did + "#" + did.slice(8), signature } };
        },
    };
}
