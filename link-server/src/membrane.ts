import { createHash } from "node:crypto";
import * as ed from "@noble/ed25519";
import { base58 } from "@scure/base";

/**
 * The membrane check of a write (section 18 of `docs-src/identity/did-scid-coasys-1.md`): the
 * header `X-Coasys-Membrane` carries a pass that the identity store signed for a vouched
 * identity, and a request signature by the device key the pass names. The Rust reference is
 * `ad4m-identity-core/src/membrane.rs`; `tests/membrane.test.ts` runs this code against its
 * vectors (`ad4m-identity-core/vectors/membrane.json`), so the two cannot drift.
 */

export const MEMBRANE_HEADER = "x-coasys-membrane";
/** A pass expires at most this long after the store makes it. */
export const PASS_MAX_TTL_S = 3600;
/** A request expires at most this long after its signer makes it. */
export const REQUEST_MAX_TTL_S = 120;

export const PASS_DOMAIN = "coasys:membrane-pass";
export const REQUEST_DOMAIN = "coasys:membrane-request";
const DID_PREFIX = "did:scid:coasys:1:";
const ED25519_MULTICODEC = [0xed, 0x01];
const SHA2_256 = [0x12, 0x20];

export interface MembranePass {
  did: string;
  key: string;
  exp: number;
}

interface MembraneRequest {
  aud: string;
  method: string;
  path: string;
  bodyHash: string;
  exp: number;
}

/** The name of a failed check: `malformed`, `pass-expired`, `audience`, ... (the vectors pin them). */
export class MembraneError extends Error {
  constructor(readonly reason: string, detail: string) {
    super(detail);
  }
}

/** What the server knows about the write it checks. */
export interface Expected {
  /** The service's own host name, with the port when the URL has one. */
  aud: string;
  method: string;
  /** The path as received, without the query. */
  path: string;
  body: Uint8Array;
  /** Unix seconds. */
  now: number;
  /** The identity store's multikeys. */
  storeKeys: readonly string[];
}

/** The keys of `--membrane-store-keys` and `MEMBRANE_STORE_KEYS`: comma-separated multikeys. */
export function parseStoreKeys(list: string | undefined): string[] {
  return (list ?? "")
    .split(",")
    .map((key) => key.trim())
    .filter(Boolean);
}

const isObject = (value: unknown): value is Record<string, unknown> =>
  typeof value === "object" && value !== null && !Array.isArray(value);

const isCount = (value: unknown): value is number => typeof value === "number" && Number.isSafeInteger(value) && value >= 0;

/** Whether `value` is an object with exactly the members `names`. */
const hasMembers = (value: unknown, names: string[]): value is Record<string, unknown> =>
  isObject(value) && Object.keys(value).length === names.length && names.every((name) => name in value);

/** RFC 8785 text of a value made of objects, strings and non-negative integers (all a membrane holds). */
function canonical(value: unknown): string {
  if (isObject(value)) {
    return `{${Object.keys(value)
      .sort()
      .map((key) => `${JSON.stringify(key)}:${canonical(value[key])}`)
      .join(",")}}`;
  }
  return JSON.stringify(value);
}

/** The bytes a key signs for `value` under `domain`: `JCS(value + {"domain": domain})`. */
export const signingBytes = (domain: string, value: object): Uint8Array =>
  new TextEncoder().encode(canonical({ ...value, domain }));

/** The multihash text of the SHA-256 of `bytes` (`Qm...`). */
export function hashText(bytes: Uint8Array): string {
  return base58.encode(Uint8Array.from([...SHA2_256, ...createHash("sha256").update(bytes).digest()]));
}

/** The raw key of a multikey (`z6Mk...`), or null. */
function multikeyBytes(multikey: string): Uint8Array | null {
  if (!multikey.startsWith("z")) return null;
  try {
    const decoded = base58.decode(multikey.slice(1));
    if (decoded.length !== 34 || decoded[0] !== ED25519_MULTICODEC[0] || decoded[1] !== ED25519_MULTICODEC[1]) return null;
    return decoded.slice(2);
  } catch {
    return null;
  }
}

/** The 64-byte signature of a proof value (`z` and base58btc), or null. */
function proofBytes(value: string): Uint8Array | null {
  if (!value.startsWith("z") || value.length > 200) return null;
  try {
    const bytes = base58.decode(value.slice(1));
    return bytes.length === 64 ? bytes : null;
  } catch {
    return null;
  }
}

/** The path with its `%XX` escapes decoded, or null for a broken escape or bytes that are not UTF-8. */
export function percentDecode(path: string): string | null {
  if (/%(?![0-9A-Fa-f]{2})/.test(path)) return null;
  const bytes: number[] = [];
  const source = Buffer.from(path, "utf8");
  for (let i = 0; i < source.length; i++) {
    if (source[i] === 0x25) {
      bytes.push(parseInt(source.subarray(i + 1, i + 3).toString("latin1"), 16));
      i += 2;
    } else {
      bytes.push(source[i]);
    }
  }
  try {
    return new TextDecoder("utf-8", { fatal: true }).decode(Uint8Array.from(bytes));
  } catch {
    return null;
  }
}

async function verifies(domain: string, value: object, multikey: string, signature: Uint8Array): Promise<boolean> {
  const key = multikeyBytes(multikey);
  if (!key) return false;
  try {
    return await ed.verifyAsync(signature, signingBytes(domain, value), key);
  } catch {
    return false;
  }
}

function decode(header: string): { pass: MembranePass; passSig: string; req: MembraneRequest; sig: string } {
  let parsed: unknown;
  try {
    const bytes = Buffer.from(header.trim().replace(/=+$/, ""), "base64url");
    parsed = JSON.parse(bytes.toString("utf8"));
  } catch {
    throw new MembraneError("malformed", "the header is not base64url of JSON");
  }
  if (
    !hasMembers(parsed, ["pass", "passSig", "req", "sig"]) ||
    !hasMembers(parsed.pass, ["did", "key", "exp"]) ||
    !hasMembers(parsed.req, ["aud", "method", "path", "bodyHash", "exp"]) ||
    typeof parsed.passSig !== "string" ||
    typeof parsed.sig !== "string" ||
    typeof parsed.pass.did !== "string" ||
    typeof parsed.pass.key !== "string" ||
    !isCount(parsed.pass.exp) ||
    typeof parsed.req.aud !== "string" ||
    typeof parsed.req.method !== "string" ||
    typeof parsed.req.path !== "string" ||
    typeof parsed.req.bodyHash !== "string" ||
    !isCount(parsed.req.exp)
  ) {
    throw new MembraneError("malformed", "the header is not a membrane header");
  }
  return parsed as ReturnType<typeof decode>;
}

/** Whether `did` is a `did:scid:coasys:1` DID: the prefix and a SHA-256 multihash text. */
function isScidDid(did: string): boolean {
  if (!did.startsWith(DID_PREFIX)) return false;
  try {
    const hash = base58.decode(did.slice(DID_PREFIX.length));
    return hash.length === 34 && hash[0] === SHA2_256[0] && hash[1] === SHA2_256[1];
  } catch {
    return false;
  }
}

/**
 * Checks the header of a write and answers the pass, the identity the write is for. Throws a
 * `MembraneError` that names the failed check. Two Ed25519 verifies, no call to the store.
 */
export async function verifyMembrane(header: string, expected: Expected): Promise<MembranePass> {
  const { pass, passSig, req, sig } = decode(header);
  if (!isScidDid(pass.did)) throw new MembraneError("malformed", "the pass names no did:scid");
  if (pass.exp <= expected.now) throw new MembraneError("pass-expired", "the pass has expired");
  if (pass.exp > expected.now + PASS_MAX_TTL_S) throw new MembraneError("pass-too-long", "the pass lasts longer than 1 hour");
  if (req.exp <= expected.now) throw new MembraneError("request-expired", "the request has expired");
  if (req.exp > expected.now + REQUEST_MAX_TTL_S) {
    throw new MembraneError("request-too-long", "the request lasts longer than 120 seconds");
  }
  if (req.aud !== expected.aud) throw new MembraneError("audience", "the request is for another service");
  if (req.method.toUpperCase() !== expected.method.toUpperCase()) throw new MembraneError("method", "the request is for another method");
  if (percentDecode(expected.path) !== req.path) throw new MembraneError("path", "the request is for another path");
  if (req.bodyHash !== hashText(expected.body)) throw new MembraneError("body", "the body does not match bodyHash");
  const passSignature = proofBytes(passSig);
  if (!passSignature) throw new MembraneError("malformed", "the pass signature is malformed");
  let signed = false;
  for (const key of expected.storeKeys) {
    if (await verifies(PASS_DOMAIN, pass, key, passSignature)) {
      signed = true;
      break;
    }
  }
  if (!signed) throw new MembraneError("pass-signature", "the pass is not signed by a store key of this universe");
  const signature = proofBytes(sig);
  if (!signature) throw new MembraneError("malformed", "the signature is malformed");
  if (!(await verifies(REQUEST_DOMAIN, req, pass.key, signature))) {
    throw new MembraneError("request-signature", "the request is not signed by the pass's key");
  }
  return pass;
}
