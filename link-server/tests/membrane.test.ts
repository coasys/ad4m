import assert from "node:assert/strict";
import { randomBytes } from "node:crypto";
import { mkdtempSync, readFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";
import Database from "better-sqlite3";
import { LinkServerDB } from "../src/db.js";
import { test } from "node:test";
import * as ed from "@noble/ed25519";
import { base58 } from "@scure/base";
import {
  MEMBRANE_HEADER,
  MembraneError,
  PASS_DOMAIN,
  REQUEST_DOMAIN,
  hashText,
  signingBytes,
  verifyMembrane,
} from "../src/membrane.js";
import { createTestAgent, signChallenge, startTestServer, type TestAgent } from "./helpers.js";

// ---- the vectors of the Rust reference ----

interface Vector {
  name: string;
  header: string;
  aud: string;
  method: string;
  path: string;
  body: string;
  now: number;
  storeKeys: string[];
  result: { pass?: { did: string; key: string; exp: number }; error?: string };
}

const vectors = JSON.parse(
  readFileSync(new URL("../../ad4m-identity-core/vectors/membrane.json", import.meta.url), "utf8")
).cases as Vector[];

for (const v of vectors) {
  test(`membrane vector: ${v.name}`, async () => {
    const expected = {
      aud: v.aud,
      method: v.method,
      path: v.path,
      body: Buffer.from(v.body, "utf8"),
      now: v.now,
      storeKeys: v.storeKeys,
    };
    if (v.result.pass) {
      assert.deepEqual(await verifyMembrane(v.header, expected), v.result.pass);
    } else {
      await assert.rejects(verifyMembrane(v.header, expected), (e: unknown) => {
        assert.ok(e instanceof MembraneError);
        assert.equal(e.reason, v.result.error);
        return true;
      });
    }
  });
}

// ---- a link server with the membrane on ----

const proof = (signature: Uint8Array) => `z${base58.encode(signature)}`;
const multikey = (publicKey: Uint8Array) => `z${base58.encode(Uint8Array.from([0xed, 0x01, ...publicKey]))}`;

type Identity = { did: string; deviceKey: Uint8Array; pass: object; passSig: string };

/** An identity store key, and the vouched identities (did:scid with a device key) it passes. */
class Store {
  readonly privateKey = ed.utils.randomPrivateKey();
  multikey = "";

  static async make(): Promise<Store> {
    const store = new Store();
    store.multikey = multikey(await ed.getPublicKeyAsync(store.privateKey));
    return store;
  }

  async identity(): Promise<Identity> {
    const deviceKey = ed.utils.randomPrivateKey();
    const did = `did:scid:coasys:1:${base58.encode(Uint8Array.from([0x12, 0x20, ...randomBytes(32)]))}`;
    const pass = { did, key: multikey(await ed.getPublicKeyAsync(deviceKey)), exp: Math.floor(Date.now() / 1000) + 3000 };
    const passSig = proof(await ed.signAsync(signingBytes(PASS_DOMAIN, pass), this.privateKey));
    return { did, deviceKey, pass, passSig };
  }
}

/** The membrane header of a POST to `/rooms/<room>/auth` with `body`, for `host`. */
async function header(
  who: Identity,
  host: string,
  room: string,
  body: string,
  overrides: Partial<{ aud: string; path: string; exp: number }> = {}
): Promise<string> {
  const req = {
    aud: overrides.aud ?? host,
    method: "POST",
    path: overrides.path ?? `/rooms/${room}/auth`,
    bodyHash: hashText(Buffer.from(body, "utf8")),
    exp: overrides.exp ?? Math.floor(Date.now() / 1000) + 60,
  };
  const sig = proof(await ed.signAsync(signingBytes(REQUEST_DOMAIN, req), who.deviceKey));
  return Buffer.from(JSON.stringify({ pass: who.pass, passSig: who.passSig, req, sig })).toString("base64url");
}

/** The two steps of `/rooms/<room>/auth`; step 2 carries `membrane` when given. */
async function signIn(url: string, room: string, agent: TestAgent, membrane?: (body: string) => Promise<string>) {
  const post = async (body: string, extra: Record<string, string> = {}) => {
    const res = await fetch(`${url}/rooms/${room}/auth`, {
      method: "POST",
      headers: { "content-type": "application/json", ...extra },
      body,
    });
    return { status: res.status, body: (await res.json()) as any };
  };
  const first = await post(JSON.stringify({ did: agent.did }));
  const signature = await signChallenge(agent, first.body.challenge);
  const body = JSON.stringify({ did: agent.did, challenge: first.body.challenge, signature });
  return post(body, membrane ? { [MEMBRANE_HEADER]: await membrane(body) } : {});
}

async function withMembrane(
  opts: { autoAdmit?: boolean },
  fn: (h: { url: string; host: string; store: Store; db: any }) => Promise<void>
) {
  const store = await Store.make();
  const server = await startTestServer({ ...opts, membraneStoreKeys: [store.multikey] });
  try {
    await fn({ url: server.url, host: new URL(server.url).host, store, db: server.built.db });
  } finally {
    await server.close();
  }
}

test("a room is created with a valid pass, and its owner_scid is the vouched identity", async () => {
  await withMembrane({}, async ({ url, host, store, db }) => {
    const who = await store.identity();
    const agent = await createTestAgent();
    const reply = await signIn(url, "r-ok", agent, (body) => header(who, host, "r-ok", body));
    assert.equal(reply.status, 200, JSON.stringify(reply.body));
    assert.ok(reply.body.token);
    assert.equal(db.getRoom("r-ok").owner_scid, who.did);
    assert.equal(db.getRoom("r-ok").admin_did, agent.did);
  });
});

test("room creation without a membrane is 401 membrane-required, reason missing, and makes no room", async () => {
  await withMembrane({}, async ({ url, db }) => {
    const reply = await signIn(url, "r-none", await createTestAgent());
    assert.equal(reply.status, 401);
    assert.deepEqual(reply.body, { error: "membrane-required", reason: "missing" });
    assert.equal(db.getRoom("r-none"), undefined);
  });
});

test("a membrane for another service, path or body, an expired one and one of another store are refused with their reason", async () => {
  await withMembrane({}, async ({ url, host, store, db }) => {
    const who = await store.identity();
    const other = await (await Store.make()).identity();
    const cases: Array<[string, string, (body: string) => Promise<string>]> = [
      ["audience", "r-aud", (b) => header(who, host, "r-aud", b, { aud: "link.example" })],
      ["path", "r-path", (b) => header(who, host, "r-path", b, { path: "/rooms/other/auth" })],
      ["body", "r-body", (b) => header(who, host, "r-body", b + " ")],
      ["request-expired", "r-exp", (b) => header(who, host, "r-exp", b, { exp: Math.floor(Date.now() / 1000) - 5 })],
      ["pass-signature", "r-store", (b) => header(other, host, "r-store", b)],
      ["malformed", "r-bad", async () => "not a header"],
    ];
    for (const [reason, room, make] of cases) {
      const reply = await signIn(url, room, await createTestAgent(), make);
      assert.equal(reply.status, 401, reason);
      assert.deepEqual(reply.body, { error: "membrane-required", reason });
      assert.equal(db.getRoom(room), undefined, reason);
    }
  });
});

test("a member the ACL lists signs in without a pass; a stranger joins by auto-admit only with one", async () => {
  await withMembrane({ autoAdmit: true }, async ({ url, host, store, db }) => {
    const who = await store.identity();
    const admin = await createTestAgent();
    assert.equal((await signIn(url, "r-join", admin, (b) => header(who, host, "r-join", b))).status, 200);
    // The admin is listed: no pass needed to sign in again.
    assert.equal((await signIn(url, "r-join", admin)).status, 200);

    const stranger = await createTestAgent();
    const refused = await signIn(url, "r-join", stranger);
    assert.equal(refused.status, 401);
    assert.equal(refused.body.reason, "missing");
    assert.equal(db.isMember("r-join", stranger.did), false);

    const joined = await signIn(url, "r-join", stranger, (b) => header(who, host, "r-join", b));
    assert.equal(joined.status, 200, JSON.stringify(joined.body));
    assert.equal(db.isMember("r-join", stranger.did), true);
    // Now listed: back in without a pass.
    assert.equal((await signIn(url, "r-join", stranger)).status, 200);
  });
});

test("without auto-admit a stranger is refused by the ACL, not by the membrane", async () => {
  await withMembrane({}, async ({ url, host, store }) => {
    const who = await store.identity();
    assert.equal((await signIn(url, "r-acl", await createTestAgent(), (b) => header(who, host, "r-acl", b))).status, 200);
    assert.equal((await signIn(url, "r-acl", await createTestAgent())).status, 403);
  });
});

test("a server without membrane keys behaves as before: no header, room created, owner_scid empty", async () => {
  const server = await startTestServer({ autoAdmit: true });
  try {
    const reply = await signIn(server.url, "r-free", await createTestAgent());
    assert.equal(reply.status, 200, JSON.stringify(reply.body));
    assert.equal(server.built.db.getRoom("r-free")!.owner_scid, null);
    assert.equal((await signIn(server.url, "r-free", await createTestAgent())).status, 200);
  } finally {
    await server.close();
  }
});

test("an auth body above 16 KiB is 413", async () => {
  const server = await startTestServer({});
  try {
    const res = await fetch(`${server.url}/rooms/r-big/auth`, {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({ did: "x".repeat(20 * 1024) }),
    });
    assert.equal(res.status, 413);
  } finally {
    await server.close();
  }
});

test("a database made before the membrane gets the owner_scid column when it opens", async () => {
  const dir = mkdtempSync(path.join(tmpdir(), "link-server-old-"));
  try {
    const file = path.join(dir, "data.sqlite");
    const old = new Database(file);
    old.exec("CREATE TABLE rooms (id TEXT PRIMARY KEY, admin_did TEXT NOT NULL, created_at TEXT NOT NULL)");
    old.prepare("INSERT INTO rooms VALUES ('old', 'did:key:z6MkAdmin', 'then')").run();
    old.close();
    const db = new LinkServerDB(file);
    assert.equal(db.getRoom("old")!.owner_scid, null);
    db.createRoom("new", "did:key:z6MkAdmin", "did:scid:coasys:1:Qm");
    assert.equal(db.getRoom("new")!.owner_scid, "did:scid:coasys:1:Qm");
    db.close();
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
