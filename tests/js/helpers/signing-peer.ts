import { createHash, generateKeyPairSync, sign as signBytes } from "node:crypto";

const B58 = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz";

function base58btc(bytes: Buffer): string {
  let n = BigInt("0x" + bytes.toString("hex"));
  let out = "";
  while (n > 0n) {
    out = B58[Number(n % 58n)] + out;
    n = n / 58n;
  }
  for (const byte of bytes) {
    if (byte !== 0) break;
    out = "1" + out;
  }
  return out;
}

/**
 * A peer of a neighbourhood: a real `did:key` that signs links as the executor
 * does (Ed25519 over the SHA-256 of the link's JSON and the timestamp).
 * `perspective.addLinkExpression` stores such a link under its author, the same
 * way a synced link arrives, and the reads that admit only verified links count it.
 */
export function signingPeer() {
  const { publicKey, privateKey } = generateKeyPairSync("ed25519");
  const raw = publicKey.export({ format: "der", type: "spki" }).subarray(-32);
  const did = "did:key:z" + base58btc(Buffer.concat([Buffer.from([0xed, 0x01]), raw]));

  return {
    did,
    link(data: { source: string; predicate: string; target: string }, timestamp = new Date().toISOString()) {
      // Field order of the executor's `Link`: predicate, source, target.
      const signed = { predicate: data.predicate, source: data.source, target: data.target };
      const hash = createHash("sha256").update(JSON.stringify(signed)).update(timestamp).digest();
      const signature = signBytes(null, hash, privateKey).toString("hex");
      return { author: did, timestamp, data: signed, proof: { key: did + "#" + did.slice(8), signature } };
    },
  };
}
