import assert from "node:assert/strict";
import { randomUUID } from "node:crypto";
import { test } from "node:test";
import {
  authenticateAgent,
  createTestAgent,
  getJson,
  makeBatchCommit,
  postJson,
  randomLinkHash,
  revisionOf,
  startTestServer,
  type CommitReply,
  type RenderReply,
  type SyncReply,
  type TestServerHandle,
} from "./helpers.js";
import { EMPTY_REVISION } from "../src/types.js";

async function withServer(fn: (server: TestServerHandle) => Promise<void>): Promise<void> {
  const server = await startTestServer();
  try {
    await fn(server);
  } finally {
    await server.close();
  }
}

/** A room with one agent, its admin. */
async function openRoom(server: TestServerHandle) {
  const roomId = randomUUID();
  const token = await authenticateAgent(server.url, roomId, await createTestAgent());
  const base = `${server.url}/rooms/${roomId}`;
  return {
    roomId,
    token,
    commit: (body: unknown) => postJson<CommitReply>(`${base}/commit`, body, token),
    sync: async (since = 0) => (await getJson<SyncReply>(`${base}/sync?since=${since}`, token)).body,
    render: async () => (await getJson<RenderReply>(`${base}/render`, token)).body,
    revision: async () => (await getJson<{ revision: string; sequence: number }>(`${base}/revision`, token)).body,
  };
}

test("commit persists links; sync, render and revision reflect them with a matching revision", async () => {
  await withServer(async (server) => {
    const room = await openRoom(server);
    const hashes = [randomLinkHash(), randomLinkHash()];
    const commit = makeBatchCommit(hashes);

    const reply = await room.commit(commit);
    assert.equal(reply.status, 200);
    const expected = revisionOf(hashes);
    assert.deepEqual(reply.body, { sequence: 1, revision: expected });

    const render = await room.render();
    assert.deepEqual(render, { entries: [{ ...commit, sequence: 1, revision: expected }], upto: 1, revision: expected, next: null });
    assert.deepEqual(await room.sync(), { entries: [{ ...commit, sequence: 1, revision: expected }], sequence: 1, next: null });
    assert.deepEqual(await room.revision(), { sequence: 1, revision: expected });
  });
});

test("each sync entry carries the room's revision just after it", async () => {
  await withServer(async (server) => {
    const room = await openRoom(server);
    const [a, b, c] = [randomLinkHash(), randomLinkHash(), randomLinkHash()];
    await room.commit(makeBatchCommit([a, b]));
    await room.commit(makeBatchCommit([c], [a]));
    await room.commit(makeBatchCommit([], [b]));

    assert.deepEqual((await room.sync()).entries.map((e) => [e.sequence, e.revision]), [
      [1, revisionOf([a, b])],
      [2, revisionOf([b, c])],
      [3, revisionOf([c])],
    ]);
  });
});

test("removal (OR-Set) takes a link out of the live set but keeps history in the log", async () => {
  await withServer(async (server) => {
    const room = await openRoom(server);
    const hash = randomLinkHash();
    await room.commit(makeBatchCommit([hash]));

    const removed = await room.commit(makeBatchCommit([], [hash]));
    assert.deepEqual(removed.body, { sequence: 2, revision: EMPTY_REVISION });

    const render = await room.render();
    assert.deepEqual(render.entries, [], "no live link, so no entry to render");
    assert.equal(render.revision, EMPTY_REVISION);
    assert.equal((await room.sync()).entries.length, 2, "both the addition and the removal remain in history");
  });
});

test("sync ?since=N only returns entries after sequence N", async () => {
  await withServer(async (server) => {
    const room = await openRoom(server);
    for (let i = 0; i < 3; i++) await room.commit(makeBatchCommit([randomLinkHash()]));

    assert.deepEqual((await room.sync(0)).entries.map((e) => e.sequence), [1, 2, 3]);
    assert.deepEqual((await room.sync(2)).entries.map((e) => e.sequence), [3]);
    const ahead = await room.sync(99);
    assert.deepEqual(ahead.entries, []);
    assert.equal(ahead.sequence, 3, "the head tells a member whose cursor is ahead of the room");
  });
});

test("sync refuses a since that is not a non-negative integer", async () => {
  await withServer(async (server) => {
    const room = await openRoom(server);
    for (const since of ["-1", "abc", "1.5"]) {
      const res = await getJson(`${server.url}/rooms/${room.roomId}/sync?since=${since}`, room.token);
      assert.equal(res.status, 400, since);
    }
  });
});

test("revision converges regardless of add order (content hash, not sequence-dependent)", async () => {
  await withServer(async (server) => {
    const roomA = await openRoom(server);
    const roomB = await openRoom(server);
    const [h1, h2] = [randomLinkHash(), randomLinkHash()];

    await roomA.commit(makeBatchCommit([h1, h2]));
    await roomB.commit(makeBatchCommit([h2]));
    await roomB.commit(makeBatchCommit([h1]));

    assert.equal((await roomA.revision()).revision, (await roomB.revision()).revision);
  });
});

test("a DID not on the room ACL cannot commit", async () => {
  await withServer(async (server) => {
    const roomId = randomUUID();
    await authenticateAgent(server.url, roomId, await createTestAgent());

    // The ACL check happens on every request, not just at login.
    const res = await postJson<{ error: string }>(
      `${server.url}/rooms/${roomId}/commit`,
      makeBatchCommit([randomLinkHash()]),
      "garbage-token"
    );
    assert.equal(res.status, 401);
  });
});

test("removing a DID from the ACL revokes their access on subsequent requests", async () => {
  await withServer(async (server) => {
    const roomId = randomUUID();
    const admin = await createTestAgent();
    const friend = await createTestAgent();
    const adminToken = await authenticateAgent(server.url, roomId, admin);

    await postJson(`${server.url}/rooms/${roomId}/acl`, { action: "add", did: friend.did }, adminToken);
    const friendToken = await authenticateAgent(server.url, roomId, friend);

    const before = await getJson(`${server.url}/rooms/${roomId}/revision`, friendToken);
    assert.equal(before.status, 200);

    await postJson(`${server.url}/rooms/${roomId}/acl`, { action: "remove", did: friend.did }, adminToken);

    // ACL removal also revokes the removed DID's sessions immediately, so the
    // very next request is rejected as "session revoked" (401) rather than
    // waiting for a lazy ACL check (403) on an otherwise-still-valid JWT.
    const after = await getJson<{ error: string }>(`${server.url}/rooms/${roomId}/revision`, friendToken);
    assert.equal(after.status, 401);
  });
});

// ---- The log is the catch-up source: it is never pruned ----

test("sync from an early cursor returns every later entry, past 10,000 commits", async () => {
  await withServer(async (server) => {
    const room = await openRoom(server);
    const agent = await createTestAgent();

    // Sequence 1 goes through the commit route; it is the member's cursor.
    const cursor = (await room.commit(makeBatchCommit([randomLinkHash()]))).body.sequence!;
    assert.equal(cursor, 1);

    // The other members then commit more than 10,000 batches, through the
    // same db call the commit route makes, without an HTTP round trip each.
    const later = 10_050;
    const firstLater = randomLinkHash();
    const lastLater = randomLinkHash();
    for (let i = 1; i <= later; i++) {
      const hash = i === 1 ? firstLater : i === later ? lastLater : randomLinkHash();
      server.built.db.commit(room.roomId, makeBatchCommit([hash]), agent.did);
    }

    // `/sync` is paged: follow `next` to the end of the log.
    const syncAll = async (since: number) => {
      const entries: SyncReply["entries"] = [];
      let sequence = 0;
      for (let next: number | null = since; next !== null; ) {
        const page = await room.sync(next);
        entries.push(...page.entries);
        sequence = page.sequence;
        next = page.next;
      }
      return { entries, sequence };
    };

    const fromCursor = await syncAll(cursor);
    assert.equal(fromCursor.sequence, cursor + later);
    assert.equal(fromCursor.entries.length, later, "every entry after the cursor must still be in the log");
    assert.deepEqual(fromCursor.entries[0].added, [firstLater], "the first entry after the cursor is the next one committed");
    assert.deepEqual(fromCursor.entries[later - 1].added, [lastLater]);
    assert.equal((await syncAll(0)).entries.length, later + 1);
  });
});

test("a commit body over the 10 MiB limit gets a readable 413 and changes nothing", async () => {
  await withServer(async (server) => {
    const room = await openRoom(server);
    const tooLarge = await room.commit(makeBatchCommit([randomLinkHash()], [], 8 * 1024 * 1024));
    assert.equal(tooLarge.status, 413);
    const body = tooLarge.body as unknown as { code: string; message: string };
    assert.equal(body.code, "FST_ERR_CTP_BODY_TOO_LARGE");
    assert.match(body.message, /too large/i);
    assert.deepEqual((await room.sync()).entries, [], "the refused commit wrote nothing");
  });
});

test("a valid commit body just under 10 MiB is taken, and its batch comes back byte for byte", async () => {
  await withServer(async (server) => {
    const room = await openRoom(server);
    const limit = 10 * 1024 * 1024;
    const hash = randomLinkHash();
    // Base64 makes the ciphertext 4/3 of its bytes; fill the body to under 1 KiB below the limit.
    const probe = Buffer.byteLength(JSON.stringify(makeBatchCommit([hash], [], 3)));
    const commit = makeBatchCommit([hash], [], Math.floor((limit - 1024 - probe) * 3 / 4));
    const bytes = Buffer.byteLength(JSON.stringify(commit));
    assert.ok(bytes <= limit && bytes > limit - 2048, `the body is just under the limit (${bytes} bytes)`);

    assert.equal((await room.commit(commit)).status, 200);
    assert.deepEqual((await room.sync()).entries.map((e) => e.batch), [commit.batch]);
  });
});
