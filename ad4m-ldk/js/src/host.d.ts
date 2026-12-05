/**
 * Ambient module declaration for the `ad4m:host` synthetic Deno module.
 *
 * At runtime, the executor's StringModuleLoader resolves `ad4m:host`
 * to the host import bridge (`rust-executor/src/js_core/host.js`).
 * This declaration lets TypeScript resolve imports from the same
 * specifier at compile time.
 */

declare module "ad4m:host" {
    // Agent (Spec section 7.1)
    export function agentDid(): string;
    export function agentSigningKeyId(): string;
    export function agentSign(payload: Uint8Array): Uint8Array;
    export function agentSignStringHex(payload: string): string;
    // A box sealed to a DID's Ed25519 key; every field is hex (see
    // docs-src/host-contract.md, "Sealed boxes").
    export interface SealedBox {
        ephemeralPublicKey: string;
        nonce: string;
        ciphertext: string;
    }
    // Opens a box sealed to the calling agent (the node or the managed user
    // the call runs for) and returns the plaintext as hex. Throws for a box
    // sealed to any other DID, or an altered one.
    export function agentOpenSealed(sealed: SealedBox): string;
    export function agentCreateSignedExpression(data: unknown): object;
    export function agentGetAllLocalUserDids(): string[];
    export function agentCreateSignedExpressionForUser(userEmail: string, data: unknown): object;
    export function agentDidForUser(userEmail: string): string;

    // Holochain (Spec section 7.2)
    export function holochainRegisterDnas(dnas: object[]): Promise<object[]>;
    export function holochainCall(dnaNick: string, zome: string, fnName: string, params: unknown): Promise<unknown>;
    export function holochainCallAsync(dnaNick: string, zome: string, fnName: string, params: unknown): Promise<unknown>;

    // HTTP fetch (Spec section 7.2b)
    export interface HttpFetchResponse {
        status: number;
        body: string;
    }
    // Rejects on network failures, when the call (headers and body) takes
    // longer than 10 s (the timeout error names the URL), and when the reply
    // body passes the host's limit (32 MiB) or the lower `maxBytes`: the body
    // is read as a stream and refused as soon as it passes, with an error
    // whose `code` is "too-large".
    export function httpFetch(url: string, method: string, headersJson: string, body: string, maxBytes?: number): Promise<HttpFetchResponse>;

    // Runtime utilities (Spec section 7.7)
    // Canonical AD4M content-address hash: SHA-256 multihash in a CIDv1
    // (raw codec), base32-lower multibase — a "bafk…" string. The
    // deterministic address function used by every content-addressed
    // Language. (Legacy "Qmz…" addresses were `ad4m-legacy-hash-v0`.)
    export function hash(data: string): string;

    // Language context (Spec section 7.3)
    export function languageStorageDirectory(): string;
    export function languageAddress(): string;
    export function languageSettings(): string;

    // Event emission (Spec section 7.5)
    export function emitPerspectiveDiff(diff: unknown): void;
    export function emitSyncStateChange(state: unknown): void;
    export function emitTelepresenceSignal(payload: unknown, recipientDid?: string): void;
    export function emitSignal(data: unknown): void;

    // Storage KV -- CORE (Spec section 7.4)
    // Always available; every runtime implements this. One store per
    // language. A put or delete is durable when it returns and throws
    // when it fails. storageListKeys returns every key with the prefix,
    // in key order. A key, value or prefix that is not well-formed UTF-16
    // (a lone surrogate) throws a TypeError.
    export function storageGet(key: string): string | null;
    export function storagePut(key: string, value: string): void;
    export function storageDelete(key: string): void;
    export function storageListKeys(prefix?: string): string[];

    // Storage File I/O -- OPTIONAL EXTENSION (Spec section 7.6)
    // Raw filesystem-like read/write. NOT required by all runtimes.
    // Languages that import these must be prepared for them to throw
    // at call time on runtimes that don't install the extension.
    // Prefer the KV API above unless you specifically need custom
    // storage layouts or shared paths outside per-language scope
    // (e.g. test fixtures storing language bundles). writeStorageFile
    // replaces the file atomically.
    export function readStorageFile(path: string): string;
    export function writeStorageFile(path: string, content: string): void;
}
