import assert from "node:assert/strict";
import { randomUUID } from "node:crypto";
import { test } from "node:test";
import type WebSocket from "ws";
import {
  authenticateAgent,
  collectMessages,
  createTestAgent,
  getJson,
  makeBatchCommit,
  openAuthenticatedWs,
  postJson,
  randomLinkHash,
  revisionOf,
  startTestServer,
  waitFor,
  type CommitReply,
  type MessageCollector,
  type RenderReply,
  type SyncReply,
  type TestServerHandle,
} from "./helpers.js";
import { MAX_MISSING_HASHES } from "../src/routes.js";
import { EMPTY_REVISION, type LogEntry } from "../src/types.js";

/** A room with an admin (who commits) and a member listening on a WebSocket. */
interface Room {
  server: TestServerHandle;
  roomId: string;
  token: string;
  listener: MessageCollector;
  commit: (body: unknown) => Promise<{ status: number; body: CommitReply }>;
  sync: (since?: number) => Promise<SyncReply>;
  render: () => Promise<RenderReply>;
  missing: (hashes: unknown) => Promise<{ status: number; body: { missing: string[]; sequence: number } }>;
}

async function withRoom(fn: (room: Room) => Promise<void>): Promise<void> {
  const server = await startTestServer();
  const sockets: WebSocket[] = [];
  try {
    await fn(await openRoom(server, sockets));
  } finally {
    for (const s of sockets) s.close();
    await server.close();
  }
}

async function openRoom(server: TestServerHandle, sockets: WebSocket[]): Promise<Room> {
  const roomId = randomUUID();
  const admin = await createTestAgent();
  const token = await authenticateAgent(server.url, roomId, admin);
  const member = await createTestAgent();
  await postJson(`${server.url}/rooms/${roomId}/acl`, { action: "add", did: member.did }, token);
  const memberToken = await authenticateAgent(server.url, roomId, member);
  const ws = await openAuthenticatedWs(server.wsUrl, roomId, memberToken);
  sockets.push(ws);
  const base = `${server.url}/rooms/${roomId}`;
  return {
    server,
    roomId,
    token,
    listener: collectMessages(ws),
    commit: (body) => postJson<CommitReply>(`${base}/commit`, body, token),
    sync: async (since = 0) => (await getJson<SyncReply>(`${base}/sync?since=${since}`, token)).body,
    render: async () => (await getJson<RenderReply>(`${base}/render`, token)).body,
    missing: (hashes) => postJson(`${base}/missing`, { hashes }, token),
  };
}

/** The entries the member received on its WebSocket. */
function pushed(listener: MessageCollector): LogEntry[] {
  return listener.messages.filter((m) => m.type === "diff").map((m) => m.entry as LogEntry);
}

async function waitForPush(listener: MessageCollector, sequence: number): Promise<LogEntry> {
  await waitFor(() => pushed(listener).some((e) => e.sequence === sequence));
  return pushed(listener).find((e) => e.sequence === sequence)!;
}

/** Commits a fresh batch and waits for its push: every commit before it has been pushed or never will be. */
async function sentinel(room: Room): Promise<number> {
  const sequence = (await room.commit(makeBatchCommit([randomLinkHash()]))).body.sequence!;
  await waitForPush(room.listener, sequence);
  return sequence;
}

test("a commit is logged, pushed with its sequence and revision, and rendered with its live hashes", async () => {
  await withRoom(async (room) => {
    const [h1, h2, h3] = [randomLinkHash(), randomLinkHash(), randomLinkHash()];
    const first = makeBatchCommit([h1, h2]);
    assert.deepEqual((await room.commit(first)).body, { sequence: 1, revision: revisionOf([h1, h2]) });
    const firstEntry = { ...first, sequence: 1, revision: revisionOf([h1, h2]) };
    assert.deepEqual(await waitForPush(room.listener, 1), firstEntry);
    assert.deepEqual((await room.sync()).entries, [firstEntry]);

    // The second batch adds h3 and removes h1, a link of the first: the render
    // sends the first batch naming h2 only.
    const second = makeBatchCommit([h3], [h1]);
    assert.deepEqual((await room.commit(second)).body, { sequence: 2, revision: revisionOf([h2, h3]) });
    assert.deepEqual(await waitForPush(room.listener, 2), { ...second, sequence: 2, revision: revisionOf([h2, h3]) });
    let render = await room.render();
    assert.deepEqual(render.entries, [
      { ...first, added: [h2], sequence: 1, revision: revisionOf([h1, h2]) },
      { ...second, removed: [], sequence: 2, revision: revisionOf([h2, h3]) },
    ]);
    assert.equal(render.revision, revisionOf([h2, h3]));

    // Once all its links are removed, a batch is no longer rendered.
    await room.commit(makeBatchCommit([], [h2]));
    render = await room.render();
    assert.deepEqual(render.entries.map((e) => e.sequence), [2]);
  });
});

test("a commit that changes nothing is not logged, not pushed, and its reply names no sequence", async () => {
  await withRoom(async (room) => {
    const hash = randomLinkHash();
    const first = makeBatchCommit([hash]);
    await room.commit(first);
    const resend = await room.commit(first);
    assert.equal(resend.status, 200);
    assert.deepEqual(resend.body, {});
    // Removing a link the room does not hold changes nothing either.
    assert.deepEqual((await room.commit(makeBatchCommit([], [randomLinkHash()]))).body, {});

    assert.equal(await sentinel(room), 2, "the no-ops took no sequence");
    assert.deepEqual(pushed(room.listener).map((e) => e.sequence), [1, 2]);
    assert.deepEqual((await room.sync()).entries.map((e) => e.sequence), [1, 2]);
  });
});

test("a commit that adds and removes the same absent hash changes nothing; for a live hash the removal wins", async () => {
  await withRoom(async (room) => {
    const absent = randomLinkHash();
    assert.deepEqual((await room.commit(makeBatchCommit([absent], [absent]))).body, {});
    assert.equal(await sentinel(room), 1, "the no-op took no sequence");

    const live = randomLinkHash();
    await room.commit(makeBatchCommit([live]));
    const reply = await room.commit(makeBatchCommit([live], [live]));
    assert.equal(reply.body.sequence, 3);
    assert.deepEqual((await room.sync(2)).entries.map((e) => [e.added, e.removed]), [[[], [live]]]);
  });
});

test("a partly new commit logs and pushes only the hashes it changed", async () => {
  await withRoom(async (room) => {
    const [h1, h2, h3, absent] = [randomLinkHash(), randomLinkHash(), randomLinkHash(), randomLinkHash()];
    await room.commit(makeBatchCommit([h1, h2]));
    const partial = makeBatchCommit([h2, h3], [h1, absent]);
    assert.deepEqual((await room.commit(partial)).body, { sequence: 2, revision: revisionOf([h2, h3]) });
    const expected = { batch: partial.batch, added: [h3], removed: [h1], sequence: 2, revision: revisionOf([h2, h3]) };
    assert.deepEqual((await room.sync(1)).entries, [expected]);
    assert.deepEqual(await waitForPush(room.listener, 2), expected);
    // h2 stays with the batch that first added it.
    assert.deepEqual((await room.render()).entries.map((e) => [e.sequence, e.added]), [[1, [h2]], [2, [h3]]]);
  });
});

test("a malformed commit is refused, a per-link one included", async () => {
  await withRoom(async (room) => {
    const good = makeBatchCommit([randomLinkHash()]);
    const bad: Array<[string, unknown]> = [
      ["a per-link commit", { additions: [{ data: { ciphertext: "AA==", nonce: "AA==" }, link_hash: randomLinkHash() }], removals: [] }],
      ["a field beside the batch", { ...good, note: "clear text" }],
      ["a field inside the batch", { ...good, batch: { ...good.batch, plaintext: "x" } }],
      ["no nonce", { ...good, batch: { ciphertext: good.batch.ciphertext, key_version: 1 } }],
      ["a ciphertext that is not base64", { ...good, batch: { ...good.batch, ciphertext: "not base64!" } }],
      ["a nonce without its padding", { ...good, batch: { ...good.batch, nonce: "AAAA" + good.batch.nonce.slice(0, 2) } }],
      ["a zero key version", { ...good, batch: { ...good.batch, key_version: 0 } }],
      ["a hash that is not 64 hex", { ...good, added: ["abc"] }],
      ["an upper-case hash", { ...good, added: [randomLinkHash().toUpperCase()] }],
      ["no removed list", { batch: good.batch, added: good.added }],
      ["nothing added or removed", { ...good, added: [] }],
      ["an array body", [good]],
    ];
    for (const [what, body] of bad) {
      assert.equal((await room.commit(body)).status, 400, what);
    }
    assert.deepEqual((await room.sync()).entries, []);
  });
});

test("/missing names the hashes that are not live, with the head they are of", async () => {
  await withRoom(async (room) => {
    const [a, b, c, never] = [randomLinkHash(), randomLinkHash(), randomLinkHash(), randomLinkHash()];
    await room.commit(makeBatchCommit([a, b]));
    await room.commit(makeBatchCommit([c], [a]));
    const reply = await room.missing([a, b, c, never]);
    assert.equal(reply.status, 200);
    assert.deepEqual(reply.body, { missing: [a, never], sequence: 2 });
    assert.deepEqual((await room.missing([])).body, { missing: [], sequence: 2 });
  });
});

test("/missing refuses a list that is not of hashes, or longer than its limit", async () => {
  await withRoom(async (room) => {
    for (const [what, hashes] of [
      ["no list", undefined],
      ["a hash that is not 64 hex", ["abc"]],
      ["too many", Array.from({ length: MAX_MISSING_HASHES + 1 }, randomLinkHash)],
    ] as const) {
      assert.equal((await room.missing(hashes)).status, 400, what);
    }
    assert.equal((await room.missing(Array.from({ length: MAX_MISSING_HASHES }, randomLinkHash))).status, 200);
  });
});

test("/missing has its own rate limit, apart from the other room routes", async () => {
  const server = await startTestServer({
    rateLimits: { roomJwt: { limit: 1, windowMs: 60_000 }, missingJwt: { limit: 2, windowMs: 60_000 } },
  });
  try {
    const roomId = randomUUID();
    const token = await authenticateAgent(server.url, roomId, await createTestAgent());
    const ask = () => postJson(`${server.url}/rooms/${roomId}/missing`, { hashes: [randomLinkHash()] }, token);
    assert.equal((await getJson(`${server.url}/rooms/${roomId}/revision`, token)).status, 200);
    assert.equal((await getJson(`${server.url}/rooms/${roomId}/revision`, token)).status, 429, "the room limit is spent");
    assert.equal((await ask()).status, 200);
    assert.equal((await ask()).status, 200);
    assert.equal((await ask()).status, 429);
  } finally {
    await server.close();
  }
});

test("the database keeps hashes as bytes, nonce and ciphertext as the base64 sent, and a revision with each entry", async () => {
  await withRoom(async (room) => {
    const [a, b] = [randomLinkHash(), randomLinkHash()];
    const commit = makeBatchCommit([a, b], [], 100);
    await room.commit(commit);
    const db = room.server.built.db.raw;
    assert.deepEqual(db.prepare("SELECT typeof(hash) AS t, length(hash) AS n FROM links WHERE room_id = ?").all(room.roomId), [
      { t: "blob", n: 32 },
      { t: "blob", n: 32 },
    ]);
    const row = db.prepare("SELECT * FROM diffs WHERE room_id = ?").get(room.roomId) as Record<string, unknown>;
    assert.equal((row.added as Buffer).length, 64, "two packed 32-byte hashes");
    assert.equal((row.removed as Buffer).length, 0);
    assert.equal(row.ciphertext, commit.batch.ciphertext);
    assert.equal(row.nonce, commit.batch.nonce);
    assert.equal(Buffer.from(row.ciphertext as string, "base64").length, 100);
    assert.equal((row.revision as Buffer).toString("hex"), revisionOf([a, b]));
    assert.notEqual(revisionOf([a, b]), EMPTY_REVISION);
  });
});
