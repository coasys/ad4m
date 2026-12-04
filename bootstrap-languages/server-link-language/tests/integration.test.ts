/**
 * Integration tests: server-link-language client modules against a real link-server.
 *
 * Wires the pure client modules (auth, api, sync, store, ws-client) against
 * a real link-server instance (booted per test from ../../link-server), with
 * real ed25519 signing matching the AD4M executor convention. No mocks of
 * the server. Closes the gap between "client logic works against mock
 * transport" and "client logic works against a real server."
 *
 * Tests validate:
 *   - Real DID challenge-response auth flow
 *   - Commit → HTTP sync round-trip
 *   - Bootstrap (cold-start /render pull)
 *   - Catch-up sync (/sync?since=N)
 *   - Inbound WebSocket diff push
 *   - Two-agent sync through the same server
 */

import { describe, it, afterEach, mock } from "node:test";
import { randomBytes } from "node:crypto";
import assert from "node:assert/strict";
import { ed25519 } from "@noble/curves/ed25519";

import type {
  AgentAdapter,
  StorageAdapter,
  Transport,
  TransportResponse,
  WebSocketFactory,
  WSConnection,
} from "../src/adapters.js";
import { initAdapters, resetAdapters } from "../src/adapters.js";
import * as auth from "../src/auth.js";
import * as store from "../src/store.js";
import * as syncModule from "../src/sync.js";
import * as api from "../src/api.js";
import {
  buildKeyRing,
  bytesToHex,
  generateRoomKey,
  openBatch,
  sealBatch,
  sealToDid,
  wireLinkHash,
  type KeyRing,
} from "../src/encryption.js";
import { grantMissingRoomKeys, rotateRoomKey } from "../src/room-keys.js";
import type { BatchCommit, LinkExpression, PerspectiveDiff, RenderResponse, SealedBox, SyncResponse } from "../src/types.js";
import { openSealed } from "./sealed-box.js";

// Link-server imports — test helpers to boot a real server, and auth
// utilities for DID construction + the SHA-256 pre-hash convention.
import {
  startTestServer,
  type TestServerHandle,
} from "../../../link-server/tests/helpers.js";
import { sha256Hex } from "../../../link-server/src/types.js";
import {
  publicKeyToDid,
  hashMessageForVerify,
} from "../../../link-server/src/auth.js";

// ---------------------------------------------------------------------------
// Real adapters (no mocks — talk to the real server)
// ---------------------------------------------------------------------------

class FetchTransport implements Transport {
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

class MemoryStorage implements StorageAdapter {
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
class RealAgent implements AgentAdapter {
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
 *  A real WS test would import `ws` from the link-server's devDeps. */
class NullWsFactory implements WebSocketFactory {
  connect(_url: string): WSConnection {
    throw new Error("NullWsFactory: WebSocket not available in this test suite");
  }
}

// ---------------------------------------------------------------------------
// Test harness
// ---------------------------------------------------------------------------

let _server: TestServerHandle | null = null;
const _cleanups: Array<() => void> = [];

async function bootServer(): Promise<TestServerHandle> {
  if (_server) await _server.close();
  _server = await startTestServer({ autoAdmit: true });
  return _server;
}

/** The room key every agent of these tests holds, as members do once the admin's rotation reached them.
 *  Rooms this language creates refuse plaintext, so every commit is encrypted. */
const SHARED_RING: KeyRing = new Map([[1, generateRoomKey()]]);

/** Wire the server-link-language adapters against a real server + agent. */
function wireClient(
  serverUrl: string,
  roomId: string,
  agent: RealAgent,
  storage: MemoryStorage = new MemoryStorage(),
  transport: Transport = new FetchTransport(),
  ring: KeyRing | null = SHARED_RING,
): { emittedDiffs: PerspectiveDiff[]; syncStates: string[] } {
  resetAdapters();
  syncModule._resetRenderStateForTests();
  auth.resetAuth();

  const emittedDiffs: PerspectiveDiff[] = [];
  const syncStates: string[] = [];

  initAdapters({
    storage,
    transport,
    agent,
    wsFactory: new NullWsFactory(),
    config: { serverUrl, roomId },
  });

  store.initStore(sha256Hex);

  syncModule.initSync({
    config: { serverUrl, roomId },
    getToken: () => auth.getValidToken(),
    invalidateToken: () => auth.invalidateSession(),
    emitDiff: (diff) => emittedDiffs.push(diff),
    emitSyncState: (state) => syncStates.push(state),
    getKeyRing: () => ring,
  });

  return { emittedDiffs, syncStates };
}

afterEach(async () => {
  for (const fn of _cleanups.splice(0)) fn();
  resetAdapters();
  syncModule._resetRenderStateForTests();
  auth.resetAuth();
  if (_server) {
    await _server.close();
    _server = null;
  }
});

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

describe("integration: auth against real server", () => {
  it("authenticate() returns a valid JWT via real DID challenge-response", async () => {
    const server = await bootServer();
    const agent = RealAgent.create();
    wireClient(server.url, "auth-test-room", agent);

    const session = await auth.authenticate();

    assert.ok(session.token, "must receive a token");
    assert.ok(session.token.split(".").length === 3, "token must look like a JWT");
    assert.ok(session.expiresAt! > Date.now(), "token must expire in the future");
  });

  it("getValidToken() caches and returns the same token on subsequent calls", async () => {
    const server = await bootServer();
    const agent = RealAgent.create();
    wireClient(server.url, "cache-test-room", agent);

    const t1 = await auth.getValidToken();
    const t2 = await auth.getValidToken();
    assert.equal(t1, t2, "cached token must match");
  });
});

describe("integration: a room is end-to-end encrypted from creation", () => {
  it("the server refuses plaintext before any key exists, and a member with no key commits nothing", async () => {
    const server = await bootServer();
    const roomId = "e2e-from-creation-room";
    const admin = RealAgent.create();
    wireClient(server.url, roomId, admin, new MemoryStorage(), new FetchTransport(), null);
    const adminToken = await auth.getValidToken();
    // Plaintext sent straight to the server, past the language: refused before any key or commit exists.
    await assert.rejects(
      () => api.commitDiff({ serverUrl: server.url, roomId }, adminToken, {
        additions: [{
          author: admin.did(),
          timestamp: new Date().toISOString(),
          data: { source: "test://plain", predicate: "test://p", target: "test://t" },
        }],
        removals: [],
      } as unknown as BatchCommit),
      (err) => err instanceof api.ApiError && err.status === 400,
    );

    // A member signs in before the admin rotated a key in: it holds none.
    const member = RealAgent.create();
    wireClient(server.url, roomId, member, new MemoryStorage(), new FetchTransport(), null);
    const memberToken = await auth.getValidToken();
    assert.deepEqual(await api.fetchRoomKeys({ serverUrl: server.url, roomId }, memberToken), { keys: [] });
    await assert.rejects(() => syncModule.commit({
      additions: [{
        author: member.did(),
        timestamp: new Date().toISOString(),
        data: { source: "test://first", predicate: "test://p", target: "test://t" },
        proof: { signature: "sig", key: `${member.did()}#primary` },
      }],
      removals: [],
    }));
    const render = await api.fetchRender({ serverUrl: server.url, roomId }, memberToken, null);
    assert.deepEqual(render.batches, [], "nothing reached the server");
  });
});

describe("integration: commit + HTTP sync", () => {
  it("a commit is one sealed batch: /render and /sync carry it with its link hashes, the links only inside", async () => {
    const server = await bootServer();
    const agent = RealAgent.create();
    const roomId = "commit-sync-room";
    wireClient(server.url, roomId, agent);

    const links = ["one", "two"].map((s) => linkOf(agent, `test://int-${s}`));
    await syncModule.commit({ additions: links, removals: [] });
    await syncModule.commit({ additions: [], removals: [links[0]] });

    // Verify via direct HTTP (bypass the client — confirm server state)
    const token = await auth.getValidToken();
    const get = async <T>(path: string): Promise<T> => {
      const res = await new FetchTransport().fetch(`${server.url}/rooms/${roomId}${path}`, "GET", { Authorization: `Bearer ${token}` }, "");
      return JSON.parse(res.body) as T;
    };

    const synced = await get<SyncResponse>("/sync?since=0");
    assert.deepEqual(synced.diffs.map((d) => Object.keys(d).sort()), [
      ["added", "batch", "removed", "sequence"],
      ["added", "batch", "removed", "sequence"],
    ]);
    assert.deepEqual(synced.diffs[0].added, links.map(wireLinkHash));
    assert.deepEqual(synced.diffs[1].removed, [wireLinkHash(links[0])]);
    assert.ok(!JSON.stringify(synced).includes("test://int"), "the server holds no link in the clear");
    assert.deepEqual(await openBatch(synced.diffs[0].batch, SHARED_RING), { additions: links, removals: [] });

    // The render sends the first batch with the hash of its one link still active.
    const rendered = await get<RenderResponse>("/render");
    assert.deepEqual(rendered.batches.map((b) => [b.sequence, b.hashes]), [[1, [wireLinkHash(links[1])]]]);
    assert.equal(rendered.revision, wireLinkHash(links[1]), "the room's revision is the XOR of its one link hash");
  });
});

describe("integration: a rejected session is replaced", () => {
  // The server drops sessions (ACL change, expiry sweep, data reset). The
  // cached JWT then 401s on every call; the language must re-authenticate
  // instead of retrying the dead token until the executor restarts.
  it("commit and catchUp re-authenticate after the server revokes the session", async () => {
    const server = await bootServer();
    const agent = RealAgent.create();
    wireClient(server.url, "revoked-session-room", agent);

    const link = (source: string): LinkExpression => ({
      author: agent.did(),
      timestamp: new Date().toISOString(),
      data: { source, predicate: "test://p", target: "test://t" },
      proof: { signature: "test-sig", key: `${agent.did()}#primary` },
    });

    await syncModule.commit({ additions: [link("test://before")], removals: [] });
    server.built.db.deleteSessionsForDid("revoked-session-room", agent.did());
    await syncModule.commit({ additions: [link("test://after")], removals: [] });

    server.built.db.deleteSessionsForDid("revoked-session-room", agent.did());
    await syncModule.catchUp();

    server.built.db.deleteSessionsForDid("revoked-session-room", agent.did());
    await syncModule.bootstrap();
    const sources = store.allLinks().links.map((l) => (l.data as { source: string }).source).sort();
    assert.deepEqual(sources, ["test://after", "test://before"], "both commits must be on the server");
  });
});

describe("integration: bootstrap (cold-start /render pull)", () => {
  it("bootstrap() pulls existing links from a populated room", async () => {
    const server = await bootServer();
    const agentA = RealAgent.create();
    const roomId = "bootstrap-room";

    // Agent A commits links
    wireClient(server.url, roomId, agentA);
    for (let i = 0; i < 3; i++) {
      await syncModule.commit({
        additions: [{
          author: agentA.did(),
          timestamp: new Date().toISOString(),
          data: { source: `test://boot-${i}`, predicate: "test://p", target: "test://t" },
          proof: { signature: `sig-${i}`, key: `${agentA.did()}#primary` },
        }],
        removals: [],
      });
    }

    // Agent B bootstraps into the same room
    const agentB = RealAgent.create();
    const { emittedDiffs: bDiffs } = wireClient(server.url, roomId, agentB);

    await syncModule.bootstrap();

    // The executor only learns of links from emitted diffs: bootstrap emits
    // the room's links, each once.
    const emitted = bDiffs.flatMap((d) => d.additions).map((l) => (l.data as { source: string }).source).sort();
    assert.deepEqual(emitted, ["test://boot-0", "test://boot-1", "test://boot-2"]);

    const links = store.allLinks().links;
    assert.equal(links.length, 3, "B's store must contain all 3 of A's links");

    const sources = links.map((l) => (l.data as { source: string }).source).sort();
    assert.deepEqual(sources, ["test://boot-0", "test://boot-1", "test://boot-2"]);
  });
});

describe("integration: catch-up sync", () => {
  it("catchUp() fetches diffs committed after the stored sequence cursor", async () => {
    const server = await bootServer();
    const agentA = RealAgent.create();
    const roomId = "catchup-room";

    // A commits 2 links
    wireClient(server.url, roomId, agentA);
    await syncModule.commit({
      additions: [{
        author: agentA.did(),
        timestamp: new Date().toISOString(),
        data: { source: "test://early", predicate: "test://p", target: "test://t" },
        proof: { signature: "sig-early", key: `${agentA.did()}#primary` },
      }],
      removals: [],
    });
    await syncModule.commit({
      additions: [{
        author: agentA.did(),
        timestamp: new Date().toISOString(),
        data: { source: "test://late", predicate: "test://p", target: "test://t" },
        proof: { signature: "sig-late", key: `${agentA.did()}#primary` },
      }],
      removals: [],
    });

    // B bootstraps (gets both links), then A commits a third
    const agentB = RealAgent.create();
    const bStorage = new MemoryStorage();
    wireClient(server.url, roomId, agentB, bStorage);
    await syncModule.bootstrap();
    assert.equal(store.allLinks().links.length, 2);

    // Switch back to A and commit a third link
    wireClient(server.url, roomId, agentA);
    await syncModule.commit({
      additions: [{
        author: agentA.did(),
        timestamp: new Date().toISOString(),
        data: { source: "test://missed", predicate: "test://p", target: "test://t" },
        proof: { signature: "sig-missed", key: `${agentA.did()}#primary` },
      }],
      removals: [],
    });

    // B, with its store and cursor from the bootstrap, catches up
    const { emittedDiffs: bDiffs2 } = wireClient(server.url, roomId, agentB, bStorage);
    await syncModule.catchUp();

    const sources = bDiffs2.flatMap((d) => d.additions).map((l) => (l.data as { source: string }).source);
    assert.deepEqual(sources, ["test://missed"], "catch-up emits only the missed link");
  });
});

describe("integration: two-agent commit + sync through real server", () => {
  it("agent A commits, agent B syncs and sees A's links; B commits, A syncs and sees B's", async () => {
    const server = await bootServer();
    const agentA = RealAgent.create();
    const agentB = RealAgent.create();
    const roomId = "two-agent-room";

    // A commits
    wireClient(server.url, roomId, agentA);
    await syncModule.commit({
      additions: [{
        author: agentA.did(),
        timestamp: new Date().toISOString(),
        data: { source: "test://from-a", predicate: "test://p", target: "test://to-a" },
        proof: { signature: "sig-a", key: `${agentA.did()}#primary` },
      }],
      removals: [],
    });

    // B bootstraps — should see A's link
    const bDiffs: PerspectiveDiff[] = [];
    wireClient(server.url, roomId, agentB);
    syncModule.initSync({
      config: { serverUrl: server.url, roomId },
      getToken: () => auth.getValidToken(),
      emitDiff: (diff) => bDiffs.push(diff),
      emitSyncState: () => {},
      getKeyRing: () => SHARED_RING,
    });
    await syncModule.bootstrap();
    assert.equal(store.allLinks().links.length, 1);
    assert.equal(
      (store.allLinks().links[0].data as { source: string }).source,
      "test://from-a"
    );

    // B commits
    await syncModule.commit({
      additions: [{
        author: agentB.did(),
        timestamp: new Date().toISOString(),
        data: { source: "test://from-b", predicate: "test://p", target: "test://to-b" },
        proof: { signature: "sig-b", key: `${agentB.did()}#primary` },
      }],
      removals: [],
    });

    // A syncs — should see B's link
    wireClient(server.url, roomId, agentA);
    syncModule.initSync({
      config: { serverUrl: server.url, roomId },
      getToken: () => auth.getValidToken(),
      emitDiff: () => {},
      emitSyncState: () => {},
      getKeyRing: () => SHARED_RING,
    });
    await syncModule.bootstrap();
    const aLinks = store.allLinks().links;
    assert.equal(aLinks.length, 2);
    const aSources = aLinks.map((l) => (l.data as { source: string }).source).sort();
    assert.deepEqual(aSources, ["test://from-a", "test://from-b"]);
  });
});

describe("integration: performSync", () => {
  it("performSync() reports Synced on success", async () => {
    const server = await bootServer();
    const agent = RealAgent.create();
    const { syncStates } = wireClient(server.url, "perfsync-room", agent);

    const result = await syncModule.performSync();
    assert.deepEqual(result, { additions: [], removals: [] });
    assert.ok(syncStates.includes("Synced"), "must report Synced state");
  });
});

// ---------------------------------------------------------------------------
// Room keys: sealed to DIDs, rotated by the admin, granted by any member
// ---------------------------------------------------------------------------

describe("integration: room keys", () => {
  const roomId = "room-keys-room";

  /** Authenticates `agent` as the language would, and returns its token. */
  async function signIn(serverUrl: string, agent: RealAgent): Promise<string> {
    wireClient(serverUrl, roomId, agent);
    return auth.getValidToken();
  }

  async function admit(serverUrl: string, adminToken: string, did: string): Promise<void> {
    const res = await fetch(`${serverUrl}/rooms/${roomId}/acl`, {
      method: "POST",
      headers: { "content-type": "application/json", authorization: `Bearer ${adminToken}` },
      body: JSON.stringify({ action: "add", did }),
    });
    assert.equal(res.status, 200);
  }

  async function ringOf(serverUrl: string, agent: RealAgent) {
    const token = await signIn(serverUrl, agent);
    const keys = await api.fetchRoomKeys({ serverUrl, roomId }, token);
    return buildKeyRing(keys?.keys ?? [], agent).ring;
  }

  it("the admin seals a new version to every ACL member, including one that never connected", async () => {
    const server = await bootServer();
    const admin = RealAgent.create();
    const member = RealAgent.create();
    const adminToken = await signIn(server.url, admin);
    await admit(server.url, adminToken, member.did());

    const rotated = await rotateRoomKey({ serverUrl: server.url, roomId }, adminToken);
    assert.equal(rotated?.version, 1);
    assert.deepEqual(rotated?.recipients.sort(), [admin.did(), member.did()].sort());

    const adminRing = await ringOf(server.url, admin);
    const memberRing = await ringOf(server.url, member);
    assert.deepEqual([...memberRing.keys()], [1]);
    assert.deepEqual(memberRing.get(1), adminRing.get(1), "both hold the same room key");
  });

  it("a member who is not the admin grants the versions it holds, and only those", async () => {
    const server = await bootServer();
    const admin = RealAgent.create();
    const bob = RealAgent.create();
    const carol = RealAgent.create();
    const config = { serverUrl: server.url, roomId };

    const adminToken = await signIn(server.url, admin);
    await rotateRoomKey(config, adminToken); // version 1: the admin alone
    await admit(server.url, adminToken, bob.did());
    await rotateRoomKey(config, adminToken); // version 2: the admin and Bob
    await admit(server.url, adminToken, carol.did()); // Carol: no version, never connected

    const bobRing = await ringOf(server.url, bob);
    assert.deepEqual([...bobRing.keys()], [2]);
    const bobToken = await signIn(server.url, bob);
    const bobGrants = await grantMissingRoomKeys(config, bobToken, bobRing, bob.did());
    assert.deepEqual(bobGrants, [{ did: carol.did(), versions: [2] }], "Bob grants Carol the version he holds");

    const adminRing = await ringOf(server.url, admin);
    const adminGrants = await grantMissingRoomKeys(config, await signIn(server.url, admin), adminRing, admin.did());
    assert.deepEqual(
      adminGrants.map((g) => [g.did, g.versions]).sort(),
      [[bob.did(), [1]], [carol.did(), [1]]].sort(),
      "the admin fills in version 1",
    );

    const carolRing = await ringOf(server.url, carol);
    assert.deepEqual([...carolRing.keys()].sort(), [1, 2]);
    assert.deepEqual(carolRing.get(1), adminRing.get(1));
    assert.deepEqual(carolRing.get(2), adminRing.get(2));

    const again = await grantMissingRoomKeys(config, await signIn(server.url, bob), await ringOf(server.url, bob), bob.did());
    assert.deepEqual(again, [], "nobody lacks a version any more");
  });

  it("a wrong key a member grants is spoiled, dropped, and replaced by an honest grant", async () => {
    const server = await bootServer();
    const admin = RealAgent.create();
    const mallory = RealAgent.create();
    const late = RealAgent.create();
    const config = { serverUrl: server.url, roomId };

    const adminToken = await signIn(server.url, admin);
    await admit(server.url, adminToken, mallory.did());
    await rotateRoomKey(config, adminToken); // version 1: the admin and Mallory
    await admit(server.url, adminToken, late.did());

    // Mallory holds version 1, so the server lets her grant it: she seals a key of her own.
    await api.grantKeys(config, await signIn(server.url, mallory), late.did(), [
      { version: 1, encryptedKey: sealToDid(late.did(), generateRoomKey()) },
    ]);
    const lateToken = await signIn(server.url, late);
    const first = buildKeyRing((await api.fetchRoomKeys(config, lateToken))?.keys ?? [], late);
    assert.equal(first.ring.size, 0, "the wrong key is not taken");
    assert.deepEqual(first.spoiled, [1]);

    await api.deleteRoomKey(config, lateToken, 1);
    const adminRing = await ringOf(server.url, admin);
    const grants = await grantMissingRoomKeys(config, await signIn(server.url, admin), adminRing, admin.did());
    assert.deepEqual(grants, [{ did: late.did(), versions: [1] }], "the dropped version is missing again");

    const lateRing = await ringOf(server.url, late);
    assert.deepEqual(lateRing.get(1), adminRing.get(1), "the newcomer now holds the room's key");
  });
});

// ---------------------------------------------------------------------------
// Paged snapshot, then tail (link-server README, "Paged snapshot, then tail")
// ---------------------------------------------------------------------------

/** A FetchTransport that records each GET path and can fail chosen requests. */
class RecordingTransport extends FetchTransport {
  gets: string[] = [];
  failIf: ((url: string) => boolean) | null = null;

  async fetch(url: string, method: string, headers: Record<string, string>, body: string): Promise<TransportResponse> {
    if (method === "GET") this.gets.push(new URL(url).pathname.replace(/^.*\/rooms\/[^/]+/, "") + new URL(url).search);
    if (this.failIf?.(url)) throw new Error("httpFetch GET timed out after 10000 ms");
    return super.fetch(url, method, headers, body);
  }
}

function linkOf(agent: RealAgent, source: string): LinkExpression {
  return {
    author: agent.did(),
    timestamp: new Date().toISOString(),
    data: { source, predicate: "test://p", target: "test://t" },
    proof: { signature: `sig-${source}`, key: `${agent.did()}#primary` },
  };
}

function sourcesOf(diffs: PerspectiveDiff[], kind: "additions" | "removals"): string[] {
  return diffs.flatMap((d) => d[kind]).map((l) => (l.data as { source: string }).source);
}

/** The link hashes the server holds active in `roomId`. */
function activeHashes(server: TestServerHandle, roomId: string): string[] {
  return [...server.built.db.activeLinksAfter(roomId, Number.MAX_SAFE_INTEGER, { sequence: 0, hash: "" })]
    .map((row) => row.link_hash)
    .sort();
}

/** The link hashes of the language's store. */
function localHashes(): string[] {
  return store.allLinks().links.map(wireLinkHash).sort();
}

/** The bytes of random text in each `bulky` link: five of them make a batch of
 *  more than half a server page (1 MB), so each such commit fills a page. */
const BULKY_BYTES = 110_000;

/** `count` links whose targets are random text: they barely compress, so their
 *  batch is about as large as their text. */
function bulky(agent: RealAgent, prefix: string, count = 5): LinkExpression[] {
  return Array.from({ length: count }, (_, i) => ({
    ...linkOf(agent, `${prefix}-${i}`),
    data: { source: `${prefix}-${i}`, predicate: "test://p", target: randomBytes(BULKY_BYTES * 3 / 4).toString("base64") },
  }));
}

describe("integration: paged render, then tail", () => {
  const noLimit = (gets: string[]) => assert.ok(gets.every((g) => !g.includes("limit")), "the server sizes pages");

  it("loads a room larger than a page page by page, each emitted as its own diff, then tails /sync", async () => {
    const server = await bootServer();
    const agentA = RealAgent.create();
    const roomId = "paged-render-room";
    wireClient(server.url, roomId, agentA);
    for (const prefix of ["a", "b", "c"]) await syncModule.commit({ additions: bulky(agentA, prefix), removals: [] });
    for (let i = 0; i < 2; i++) await syncModule.commit({ additions: [linkOf(agentA, `one-${i}`)], removals: [] });

    const agentB = RealAgent.create();
    const transport = new RecordingTransport();
    const { emittedDiffs } = wireClient(server.url, roomId, agentB, new MemoryStorage(), transport);
    await syncModule.bootstrap();

    assert.deepEqual(emittedDiffs.map((d) => d.additions.length), [5, 5, 7], "one emitted diff per page");
    assert.equal(new Set(sourcesOf(emittedDiffs, "additions")).size, 17, "each link emitted once");
    assert.deepEqual(localHashes(), activeHashes(server, roomId));
    assert.equal(store.getSequence(), 5);
    assert.equal(store.getRevision(), server.built.db.getRoomRevision(roomId));
    assert.equal(store.getRenderProgress(), null, "a finished render leaves no cursor");
    assert.equal(syncModule.render()?.links.length, 17, "the rendered store hashes to the server's revision");

    const renders = transport.gets.filter((g) => g.startsWith("/render"));
    assert.equal(renders.length, 3);
    assert.ok(!renders[0].includes("next=") && renders.slice(1).every((g) => g.includes("next=")));
    assert.deepEqual(transport.gets.filter((g) => g.startsWith("/sync")), ["/sync?since=5"]);
    noLimit(transport.gets);
  });

  it("a render cut off mid-way resumes at its stored cursor after a restart, and the tail brings what changed meanwhile", async () => {
    const server = await bootServer();
    const agentA = RealAgent.create();
    const roomId = "resume-render-room";
    wireClient(server.url, roomId, agentA);
    const initial = ["a", "b", "c"].flatMap((prefix) => bulky(agentA, prefix));
    for (let i = 0; i < 3; i++) await syncModule.commit({ additions: initial.slice(i * 5, i * 5 + 5), removals: [] });

    const agentB = RealAgent.create();
    const bStorage = new MemoryStorage();
    const transport = new RecordingTransport();
    wireClient(server.url, roomId, agentB, bStorage, transport);
    transport.failIf = (url) => url.includes("/render") && url.includes("next=");
    await assert.rejects(syncModule.bootstrap(), /timed out/);
    const progress = store.getRenderProgress();
    assert.equal(progress?.page, 1, "the first page is applied and its cursor stored");
    assert.equal(progress?.upto, 3);

    // Meanwhile A removes one link B already has and one it has not got yet, and adds two.
    const page1 = new Set(store.allLinks().links.map((l) => (l.data as { source: string }).source));
    const seenGone = initial.find((l) => page1.has(l.data.source))!;
    const unseenGone = initial.find((l) => !page1.has(l.data.source))!;
    wireClient(server.url, roomId, agentA);
    await syncModule.commit({ additions: [linkOf(agentA, "late-1")], removals: [] });
    await syncModule.commit({ additions: [linkOf(agentA, "late-2")], removals: [seenGone, unseenGone] });

    // B restarts on its storage and resumes.
    const restarted = new RecordingTransport();
    const { emittedDiffs } = wireClient(server.url, roomId, agentB, bStorage, restarted);
    await syncModule.bootstrap();

    const renders = restarted.gets.filter((g) => g.startsWith("/render"));
    assert.ok(renders[0].includes("next="), "the restart resumes at the stored cursor, not page one");
    assert.equal(renders.length, 2, "pages two and three only");
    assert.deepEqual(restarted.gets.filter((g) => g.startsWith("/sync")), ["/sync?since=3"], "the tail starts at upto");

    assert.deepEqual(localHashes(), activeHashes(server, roomId), "B ends with the server's link set");
    assert.deepEqual(sourcesOf(emittedDiffs, "removals"), [seenGone.data.source],
      "the tail removes the link B had; the other never reached B");
    assert.ok(!sourcesOf(emittedDiffs, "additions").includes(unseenGone.data.source));
    assert.equal(store.getSequence(), 5);
    assert.equal(store.getRenderProgress(), null);
    assert.deepEqual(bStorage.listKeys("render/"), [], "the render's bookkeeping is gone");
    noLimit(transport.gets.concat(restarted.gets));
  });

  it("catchUp does not tail while a render is pending; after the backoff it resumes the render, which then tails", async () => {
    const server = await bootServer();
    const agentA = RealAgent.create();
    const roomId = "catchup-resumes-render-room";
    wireClient(server.url, roomId, agentA);
    for (const prefix of ["a", "b"]) await syncModule.commit({ additions: bulky(agentA, prefix), removals: [] });

    const agentB = RealAgent.create();
    const transport = new RecordingTransport();
    wireClient(server.url, roomId, agentB, new MemoryStorage(), transport);
    mock.timers.enable({ apis: ["Date"], now: Date.now() });
    try {
      transport.failIf = (url) => url.includes("/render");
      await assert.rejects(syncModule.bootstrap());
      assert.equal(store.allLinks().links.length, 0);

      transport.failIf = null;
      transport.gets = [];
      await syncModule.catchUp();
      await syncModule._awaitRenderRetryForTests();
      assert.deepEqual(transport.gets, [], "inside the backoff: no render, and no /sync from cursor 0");

      mock.timers.tick(syncModule.RENDER_RETRY_BASE_MS);
      await syncModule.catchUp();
      await syncModule._awaitRenderRetryForTests();
      assert.equal(store.allLinks().links.length, 10);
      assert.equal(store.getSequence(), 2);
      assert.equal(store.getRenderProgress(), null);
      const renders = transport.gets.filter((g) => g.startsWith("/render"));
      assert.equal(renders.length, 2, "both pages, once each");
      assert.deepEqual(transport.gets.filter((g) => g.startsWith("/sync")), ["/sync?since=2"], "the tail starts at upto");
      assert.ok(transport.gets.indexOf("/sync?since=2") > transport.gets.indexOf(renders[1]), "after the last page");
    } finally {
      mock.timers.reset();
    }
  });

  it("a link committed or pushed during the render ends in the store, and nothing is removed", async () => {
    const server = await bootServer();
    const agentA = RealAgent.create();
    const roomId = "commit-during-render-room";
    wireClient(server.url, roomId, agentA);
    for (const prefix of ["a", "b"]) await syncModule.commit({ additions: bulky(agentA, prefix), removals: [] });

    const agentB = RealAgent.create();
    const bStorage = new MemoryStorage();
    const transport = new RecordingTransport();
    wireClient(server.url, roomId, agentB, bStorage, transport);
    transport.failIf = (url) => url.includes("/render") && url.includes("next=");
    await assert.rejects(syncModule.bootstrap());

    // B's own commit, and A's link arriving as a WebSocket push, while the render is unfinished.
    await syncModule.commit({ additions: [linkOf(agentB, "own")], removals: [] });
    const pushed = await sealBatch({ additions: [linkOf(agentA, "pushed")], removals: [] }, SHARED_RING.get(1)!, 1);
    const { sequence, revision } = server.built.db.applyDiffAndAppend(roomId, pushed, agentA.did());
    await syncModule.applyInboundCommit(pushed, sequence, revision);

    transport.failIf = null;
    const { emittedDiffs } = wireClient(server.url, roomId, agentB, bStorage, transport);
    await syncModule.bootstrap();

    assert.deepEqual(sourcesOf(emittedDiffs, "removals"), [], "nothing is removed and re-added");
    assert.equal(sourcesOf(emittedDiffs, "additions").filter((s) => s === "pushed").length, 1,
      "the push, left to the render, arrives once with its tail");
    assert.ok(!sourcesOf(emittedDiffs, "additions").includes("own"), "B's own commit is not emitted back");
    assert.deepEqual(localHashes(), activeHashes(server, roomId));
    const local = store.allLinks().links.map((l) => (l.data as { source: string }).source);
    assert.ok(local.includes("own") && local.includes("pushed"));
  });

  it("a restart with a cursor above 0 sends no /render: it tails /sync from its cursor", async () => {
    const server = await bootServer();
    const agentA = RealAgent.create();
    const roomId = "restart-tails-room";
    wireClient(server.url, roomId, agentA);
    const first = Array.from({ length: 12 }, (_, i) => linkOf(agentA, `first-${i}`));
    await syncModule.commit({ additions: first, removals: [] });

    const agentB = RealAgent.create();
    const bStorage = new MemoryStorage();
    wireClient(server.url, roomId, agentB, bStorage, new RecordingTransport());
    await syncModule.bootstrap();
    assert.equal(store.getSequence(), 1);

    // While B is down, A adds three diffs and removes a link B holds.
    wireClient(server.url, roomId, agentA);
    for (let i = 0; i < 3; i++) await syncModule.commit({ additions: [linkOf(agentA, `later-${i}`)], removals: [] });
    await syncModule.commit({ additions: [], removals: [first[0]] });

    const restarted = new RecordingTransport();
    const { emittedDiffs } = wireClient(server.url, roomId, agentB, bStorage, restarted);
    syncModule.needRender();
    await syncModule.bootstrap();

    assert.deepEqual(restarted.gets.filter((g) => g.startsWith("/render")), [], "no render");
    assert.deepEqual(restarted.gets.filter((g) => g.startsWith("/sync")), ["/sync?since=1"]);
    assert.deepEqual(sourcesOf(emittedDiffs, "additions"), ["later-0", "later-1", "later-2"]);
    assert.deepEqual(sourcesOf(emittedDiffs, "removals"), [first[0].data.source]);
    assert.deepEqual(localHashes(), activeHashes(server, roomId));
    assert.equal(store.getSequence(), 5);
    assert.equal(syncModule.render()?.links.length, 14, "the store hashes to the server's revision");
  });

  it("a restart with a cursor above 0 and a store short of the room renders the room again, then answers render()", async () => {
    // The staging state: the cursor is at the room's head, the store holds a
    // part of the room (a build before #1641 moved the cursor to every push).
    const server = await bootServer();
    const agentA = RealAgent.create();
    const roomId = "short-store-room";
    wireClient(server.url, roomId, agentA);
    const all = ["a", "b"].flatMap((prefix) => bulky(agentA, prefix));
    for (let i = 0; i < 2; i++) await syncModule.commit({ additions: all.slice(i * 5, i * 5 + 5), removals: [] });

    const agentB = RealAgent.create();
    const bStorage = new MemoryStorage();
    wireClient(server.url, roomId, agentB, bStorage, new RecordingTransport());
    await syncModule.bootstrap();
    assert.notEqual(syncModule.render(), null);
    for (const link of all.slice(0, 7)) store.removeLink(link);
    assert.equal(syncModule.render(), null, "a short store is not the room");

    const restarted = new RecordingTransport();
    const { emittedDiffs } = wireClient(server.url, roomId, agentB, bStorage, restarted);
    syncModule.needRender();
    await syncModule.bootstrap();
    await syncModule._awaitRenderRetryForTests();

    assert.equal(restarted.gets.filter((g) => g.startsWith("/render")).length, 2, "two batches of over half a page each");
    assert.equal(new Set(sourcesOf(emittedDiffs, "additions")).size, 7, "the links the store lacked, each once");
    assert.deepEqual(localHashes(), activeHashes(server, roomId));
    assert.equal(store.getSequence(), 2);
    assert.equal(syncModule.render()?.links.length, 10);

    await syncModule.catchUp();
    assert.equal(restarted.gets.filter((g) => g.startsWith("/render")).length, 2, "healed: no further render");
  });

  it("catchUp reads a long diff log a page at a time", async () => {
    const server = await bootServer();
    const agentA = RealAgent.create();
    const roomId = "paged-sync-room";
    wireClient(server.url, roomId, agentA);
    for (const prefix of ["a", "b", "c"]) await syncModule.commit({ additions: bulky(agentA, prefix), removals: [] });

    const agentB = RealAgent.create();
    const transport = new RecordingTransport();
    const { emittedDiffs } = wireClient(server.url, roomId, agentB, new MemoryStorage(), transport);
    await syncModule.catchUp();

    assert.deepEqual(transport.gets, ["/sync?since=0", "/sync?since=1", "/sync?since=2"], "one diff of over half a page per page");
    assert.equal(new Set(sourcesOf(emittedDiffs, "additions")).size, 15);
    assert.equal(store.getSequence(), 3);
    assert.equal(store.getRevision(), server.built.db.getRoomRevision(roomId));
  });
});

describe("integration: key grants do not wait for catch-up", () => {
  it("a member holding the key grants it to a joiner after a sync whose catch-up failed", async () => {
    const server = await bootServer();
    const roomId = "grants-when-catchup-fails-room";
    const config = { serverUrl: server.url, roomId };
    const admin = RealAgent.create();
    wireClient(server.url, roomId, admin);
    const adminToken = await auth.getValidToken();
    await rotateRoomKey(config, adminToken);
    const ring = buildKeyRing((await api.fetchRoomKeys(config, adminToken))?.keys ?? [], admin).ring;
    assert.equal(ring.size, 1);

    // A joiner signs in after the rotation: it holds no key.
    const joiner = RealAgent.create();
    wireClient(server.url, roomId, joiner);
    const joinerToken = await auth.getValidToken();
    assert.deepEqual(await api.fetchRoomKeys(config, joinerToken), { keys: [] });

    // The admin's sync: every /sync fails, and onPostSync grants as index.ts's performKeyGrants does.
    const transport = new RecordingTransport();
    transport.failIf = (url) => url.includes("/sync");
    const { syncStates } = wireClient(server.url, roomId, admin, new MemoryStorage(), transport, ring);
    // performSync calls onPostSync before it returns, so the grant run exists
    // once it has returned, or the test fails at once; a failed grant rejects it.
    let grants: Promise<Array<{ did: string; versions: number[] }>> | undefined;
    syncModule.initSync({
      config,
      getToken: () => auth.getValidToken(),
      emitDiff: () => {},
      emitSyncState: (state) => syncStates.push(state),
      getKeyRing: () => ring,
      onPostSync: async () => {
        grants = auth.getValidToken().then((token) => grantMissingRoomKeys(config, token, ring, admin.did()));
        await grants;
      },
    });

    await syncModule.performSync();
    assert.ok(syncStates.includes("LinkLanguageInstalledButNotSynced"), "the catch-up failed");
    assert.ok(grants, "onPostSync ran after the failed catch-up");
    assert.deepEqual(await grants, [{ did: joiner.did(), versions: [1] }]);

    wireClient(server.url, roomId, joiner);
    const joinerRing = buildKeyRing((await api.fetchRoomKeys(config, await auth.getValidToken()))?.keys ?? [], joiner).ring;
    assert.deepEqual(joinerRing.get(1), ring.get(1), "the joiner holds the room's key");
  });
});
