/**
 * Every room is end-to-end encrypted from creation.
 *
 * The commit route takes only sealed batches, in every room, before any key
 * exists: no member can commit a link in the clear while the admin has not
 * rotated in the first key yet. `GET /keys` answers a member without a key
 * with an empty list, never a "no E2E" 404.
 */

import assert from "node:assert/strict";
import { randomUUID } from "node:crypto";
import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";
import { test } from "node:test";
import Database from "better-sqlite3";
import { LinkServerDB } from "../src/db.js";
import {
  authenticateAgent,
  clientSideRotate,
  createTestAgent,
  getJson,
  makeBatchCommit,
  postJson,
  randomLinkHash,
  startTestServer,
  type CommitReply,
  type RenderReply,
  type SyncReply,
  type TestAgent,
  type TestServerHandle,
} from "./helpers.js";

async function withServer(fn: (server: TestServerHandle) => Promise<void>): Promise<void> {
  const server = await startTestServer();
  try {
    await fn(server);
  } finally {
    await server.close();
  }
}

/** A link in the clear, in the per-link body no current client sends: author, timestamp and data readable. */
function plaintextCommit(agent: TestAgent, source: string) {
  return {
    additions: [{ author: agent.did, timestamp: new Date().toISOString(), data: { source, predicate: "test://p", target: "test://t" } }],
    removals: [],
  };
}

/** Admin creates the room, admits `member`, and both sign in. */
async function roomWithMember(server: TestServerHandle) {
  const roomId = randomUUID();
  const admin = await createTestAgent();
  const member = await createTestAgent();
  const adminToken = await authenticateAgent(server.url, roomId, admin);
  const acl = await postJson(`${server.url}/rooms/${roomId}/acl`, { action: "add", did: member.did }, adminToken);
  assert.equal(acl.status, 200);
  const memberToken = await authenticateAgent(server.url, roomId, member);
  return { roomId, admin, member, adminToken, memberToken };
}

/** Asserts the room stored nothing: no live entry, no log entry. */
async function assertEmpty(server: TestServerHandle, roomId: string, token: string) {
  const render = await getJson<RenderReply>(`${server.url}/rooms/${roomId}/render`, token);
  assert.deepEqual(render.body.entries, [], "nothing was stored");
  const sync = await getJson<SyncReply>(`${server.url}/rooms/${roomId}/sync?since=0`, token);
  assert.deepEqual(sync.body.entries, []);
}

test("a room refuses links in the clear from its first commit, before any key exists", async () => {
  await withServer(async (server) => {
    const { roomId, admin, member, adminToken, memberToken } = await roomWithMember(server);

    // No rotation yet: no key exists in the room.
    for (const [agent, token] of [[member, memberToken], [admin, adminToken]] as const) {
      const res = await postJson<CommitReply>(`${server.url}/rooms/${roomId}/commit`, plaintextCommit(agent, "test://first"), token);
      assert.equal(res.status, 400, "a commit in the clear is refused");
      assert.match(res.body.error ?? "", /batch/);
    }
    await assertEmpty(server, roomId, memberToken);
  });
});

test("a room still refuses links in the clear after its admin rotates", async () => {
  await withServer(async (server) => {
    const { roomId, member, adminToken, memberToken } = await roomWithMember(server);
    await clientSideRotate(server.url, roomId, adminToken);
    const res = await postJson(`${server.url}/rooms/${roomId}/commit`, plaintextCommit(member, "test://after"), memberToken);
    assert.equal(res.status, 400);
    await assertEmpty(server, roomId, memberToken);
  });
});

test("a batch with links in the clear beside it, or a bad key_version, is refused", async () => {
  await withServer(async (server) => {
    const { roomId, member, adminToken, memberToken } = await roomWithMember(server);
    await clientSideRotate(server.url, roomId, adminToken);
    const commit = makeBatchCommit([randomLinkHash()]);
    for (const bad of [
      { ...commit, ...plaintextCommit(member, "test://leaked") },
      { ...commit, batch: { ...commit.batch, source: "test://leaked" } },
      { ...commit, batch: { ...commit.batch, key_version: 0 } },
      { ...commit, batch: { ...commit.batch, key_version: "never" } },
    ]) {
      const res = await postJson(`${server.url}/rooms/${roomId}/commit`, bad, memberToken);
      assert.equal(res.status, 400, JSON.stringify(Object.keys(bad)));
    }
    await assertEmpty(server, roomId, memberToken);
  });
});

test("GET /keys answers a member without a key with 200 and an empty list", async () => {
  await withServer(async (server) => {
    const { roomId, adminToken, memberToken } = await roomWithMember(server);

    for (const token of [adminToken, memberToken]) {
      const before = await getJson<{ keys: unknown[] }>(`${server.url}/rooms/${roomId}/keys`, token);
      assert.equal(before.status, 200, "no key yet is an empty list, not a 404");
      assert.deepEqual(before.body, { keys: [] });
    }
  });
});

test("after the admin's first rotation the room takes a sealed batch, and holds no author in the clear", async () => {
  await withServer(async (server) => {
    const { roomId, member, adminToken, memberToken } = await roomWithMember(server);

    const { version } = await clientSideRotate(server.url, roomId, adminToken);
    assert.equal(version, 1, "the admin's first rotation is key version 1");

    const sealed = makeBatchCommit([randomLinkHash()]);
    const commit = await postJson<CommitReply>(`${server.url}/rooms/${roomId}/commit`, sealed, memberToken);
    assert.equal(commit.status, 200);
    assert.equal(commit.body.sequence, 1);

    const render = await getJson<RenderReply>(`${server.url}/rooms/${roomId}/render`, adminToken);
    assert.equal(render.body.entries.length, 1);
    assert.deepEqual(render.body.entries[0].batch, sealed.batch, "the sealed batch, unchanged");
    const row = server.built.db.raw.prepare("SELECT author_did FROM diffs WHERE room_id = ?").get(roomId) as { author_did: string };
    assert.equal(row.author_did, member.did, "the server knows only who committed, for the ACL");
  });
});

test("a database file whose rooms table still has the e2e_enabled column opens and creates rooms", () => {
  // SCHEMA is CREATE TABLE IF NOT EXISTS: a file from the earlier schema keeps the column the INSERT no longer names.
  const dir = mkdtempSync(path.join(tmpdir(), "link-server-schema-"));
  try {
    const file = path.join(dir, "data.sqlite");
    const earlier = new Database(file);
    earlier.exec(`CREATE TABLE rooms (
      id TEXT PRIMARY KEY,
      admin_did TEXT NOT NULL,
      created_at TEXT NOT NULL,
      e2e_enabled INTEGER DEFAULT 0,
      revision TEXT
    )`);
    earlier.close();

    const db = new LinkServerDB(file);
    try {
      const roomId = randomUUID();
      db.createRoom(roomId, "did:key:z6MkAdmin");
      const room = db.getRoom(roomId);
      assert.equal(room?.admin_did, "did:key:z6MkAdmin");
      assert.equal(db.listRooms().length, 1);
    } finally {
      db.close();
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
