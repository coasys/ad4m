/**
 * Adapters that talk to a real link-server (booted in-process by
 * link-server/tests/helpers.ts): real HTTP fetch, in-memory storage,
 * a real ed25519 agent that signs the way the AD4M executor does. No mocks
 * of the server — shared by the tests that drive the client modules or the
 * whole language (`integration.test.ts`, `startup-login.test.ts`).
 */

import { ed25519 } from "@noble/curves/ed25519";

import type {
  AgentAdapter,
  StorageAdapter,
  Transport,
  TransportResponse,
  WebSocketFactory,
  WSConnection,
} from "../src/adapters.js";
import { bytesToHex } from "../src/encryption.js";
import type { SealedBox } from "../src/types.js";
import { openSealed } from "./sealed-box.js";

// Link-server auth utilities: DID construction + the SHA-256 pre-hash
// convention of the executor's agentSignStringHex.
import {
  publicKeyToDid,
  hashMessageForVerify,
} from "../../../link-server/src/auth.js";

export class FetchTransport implements Transport {
  async fetch(
    url: string,
    method: string,
    headers: Record<string, string>,
    body: string,
  ): Promise<TransportResponse> {
    const res = await globalThis.fetch(url, {
      method,
      headers,
      body: method !== "GET" && method !== "HEAD" ? body : undefined,
    });
    const text = await res.text();
    const resHeaders: Record<string, string> = {};
    res.headers.forEach((v, k) => { resHeaders[k] = v; });
    return { status: res.status, headers: resHeaders, body: text };
  }
}

/** A FetchTransport that records each request (all methods, and the GET paths) and can fail chosen requests. */
export class RecordingTransport extends FetchTransport {
  requests: string[] = [];
  gets: string[] = [];
  failIf: ((url: string) => boolean) | null = null;

  async fetch(url: string, method: string, headers: Record<string, string>, body: string): Promise<TransportResponse> {
    const path = new URL(url).pathname.replace(/^.*\/rooms\/[^/]+/, "") + new URL(url).search;
    this.requests.push(`${method} ${path}`);
    if (method === "GET") this.gets.push(path);
    if (this.failIf?.(url)) throw new Error("httpFetch GET timed out after 10000 ms");
    return super.fetch(url, method, headers, body);
  }
}

export class MemoryStorage implements StorageAdapter {
  private data = new Map<string, string>();
  get(key: string): string | null { return this.data.get(key) ?? null; }
  put(key: string, value: string): void { this.data.set(key, value); }
  delete(key: string): void { this.data.delete(key); }
  listKeys(prefix?: string): string[] {
    return [...this.data.keys()].filter((k) => !prefix || k.startsWith(prefix));
  }
}

/** Real ed25519 agent that signs using the AD4M executor convention:
 *  sign(SHA-256(payload)), matching what the server verifies.
 *  Uses @noble/curves/ed25519 (sync API) — already a devDep of this package. */
export class RealAgent implements AgentAdapter {
  readonly didValue: string;
  private readonly privateKey: Uint8Array;

  constructor(didValue: string, privateKey: Uint8Array) {
    this.didValue = didValue;
    this.privateKey = privateKey;
  }

  did(): string { return this.didValue; }

  signStringHex(payload: string): string {
    // The AD4M executor convention: sign(SHA-256(message)).
    // hashMessageForVerify returns the SHA-256 digest as Uint8Array.
    const hashed = hashMessageForVerify(payload);
    const sig = ed25519.sign(hashed, this.privateKey);
    return Buffer.from(sig).toString("hex");
  }

  /** The executor's `agentOpenSealed`, with this agent's key. */
  openSealed(sealed: SealedBox): string {
    return bytesToHex(openSealed(sealed, this.privateKey));
  }

  static create(): RealAgent {
    const privateKey = ed25519.utils.randomPrivateKey();
    const publicKey = ed25519.getPublicKey(privateKey);
    const didValue = publicKeyToDid(publicKey);
    return new RealAgent(didValue, privateKey);
  }
}

/** No-op WS factory — the HTTP-only integration tests don't open WebSockets.
 *  A push is handed to `receivePush` as the language's onDiff does. */
export class NullWsFactory implements WebSocketFactory {
  connect(_url: string): WSConnection {
    throw new Error("NullWsFactory: WebSocket not available in this test suite");
  }
}
