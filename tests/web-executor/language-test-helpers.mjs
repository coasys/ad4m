// Shared helpers for the web-executor language tests
// (language-install, attach-reload, shared-url): the content address a
// language bundle is stored under and a did:key signer for its meta.

import { createHash } from 'node:crypto';
import { pathToFileURL } from 'node:url';
import { createRequire } from 'node:module';
import path from 'node:path';

// ── The content address ──
//
// CIDv1 (raw codec 0x00) of a sha2-256 multihash over the bundle's bytes,
// base58btc with the "Qm" prefix — the algorithm host_hash
// (rust-executor/src/web/languages/mod.rs) and
// bootstrap-languages/local/generate-seed.mjs compute. A language's
// address is the hash of its source: fetched bytes verify themselves.

const BASE58_ALPHABET = '123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz';

export const base58Encode = (bytes) => {
  const digits = [0];
  for (const byte of bytes) {
    let carry = byte;
    for (let j = 0; j < digits.length; j++) {
      carry += digits[j] << 8;
      digits[j] = carry % 58;
      carry = (carry / 58) | 0;
    }
    while (carry > 0) {
      digits.push(carry % 58);
      carry = (carry / 58) | 0;
    }
  }
  let result = '';
  for (const byte of bytes) {
    if (byte !== 0) break;
    result += BASE58_ALPHABET[0];
  }
  for (let i = digits.length - 1; i >= 0; i--) result += BASE58_ALPHABET[digits[i]];
  return result;
};

export const languageHash = (content) => {
  const sha256 = createHash('sha256').update(content, 'utf8').digest();
  const multihash = Buffer.concat([Buffer.from([0x12, 0x20]), sha256]);
  const cidBytes = Buffer.concat([Buffer.from([0x01, 0x00]), multihash]);
  return 'Qm' + 'z' + base58Encode(cidBytes);
};

// ── The meta signature ──
//
// `agent::create_signed_expression`: the signature is ed25519 over
// SHA-256(serialized data + timestamp), and the proof verifies against the
// author's did:key. `serialized data` is serde_json's: keys in file order.
// Every meta these tests write has its `data` built in sorted-key order,
// so the stored JSON, the signature input and the executor's
// re-serialization are all the same bytes.

export const sortKeys = (value) => {
  if (Array.isArray(value)) return value.map(sortKeys);
  if (value !== null && typeof value === 'object') {
    return Object.fromEntries(
      Object.keys(value).sort().map((key) => [key, sortKeys(value[key])]),
    );
  }
  return value;
};
export const canonicalJson = (value) => JSON.stringify(sortKeys(value));

// A did:key signer, built on the link-server's own @noble/ed25519 and the
// did:key codec of its dist/auth.js (`did:key:z` + base58btc(0xed01 ‖
// pubkey) — the same key format agent::PatchedKeyPair verifies). `root` is
// the repository root.
export const makeSigner = async (root) => {
  const require = createRequire(path.join(root, 'link-server/package.json'));
  const ed = require('@noble/ed25519');
  const { publicKeyToDid, signHex } = await import(
    pathToFileURL(path.join(root, 'link-server/dist/auth.js')).href
  );
  const privateKey = ed.utils.randomPrivateKey();
  const publicKey = await ed.getPublicKeyAsync(privateKey);
  const did = publicKeyToDid(publicKey);
  return {
    did,
    sign: async (data) => {
      const timestamp = new Date().toISOString();
      const message = createHash('sha256').update(canonicalJson(data)).update(timestamp).digest();
      return {
        author: did,
        timestamp,
        data,
        proof: { key: `${did}#signing`, signature: await signHex(privateKey, message) },
      };
    },
  };
};
