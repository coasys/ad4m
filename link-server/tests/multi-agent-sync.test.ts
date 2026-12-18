/**
 * Multi-agent sync tests.
 *
 * Each test boots a real link-server and exercises the full sync contract
 * with two (or more) agents: auth, commit, HTTP sync, WebSocket push,
 * render for a late joiner, catch-up after disconnect, and OR-Set
 * convergence. The server sees sealed batches and link hashes only; the
 * hashes stand for the links here.
 */

import { test } from "node:test";
import assert from "node:assert/strict";
import { randomUUID } from "node:crypto";
import type WebSocket from "ws";

import {
  startTestServer,
  createTestAgent,
  authenticateAgent,
  openAuthenticatedWs,
  collectMessages,
  makeBatchCommit,
  postJson,
  getJson,
  randomLinkHash,
  revisionOf,
  waitFor,
  type CommitReply,
  type RenderReply,
  type SyncReply,
  type TestServerHandle,
} from "./helpers.js";
import type { BatchCommit, LogEntry } from "../src/types.js";

// ---------------------------------------------------------------------------
// Harness
// ---------------------------------------------------------------------------

async function withServer(fn: (s: TestServerHandle) => Promise<void>): Promise<void> {
  const server = await startTestServer({ autoAdmit: true });
  try {
    await fn(server);
  } finally {
    await server.close();
  }
}

function closeAll(...sockets: WebSocket[]): void {
  for (const ws of sockets) ws.close();
}

/** An agent signed in to `roomId` (autoAdmit handles the ACL), with the calls a member makes. */
async function member(server: TestServerHandle, roomId: string) {
  const token = await authenticateAgent(server.url, roomId, await createTestAgent());
  const base = `${server.url}/rooms/${roomId}`;
  return {
    token,
    commit: async (body: BatchCommit) => {
      const res = await postJson<CommitReply>(`${base}/commit`, body, token);
      assert.equal(res.status, 200);
      return res.body;
    },
    sync: async (since = 0) => (await getJson<SyncReply>(`${base}/sync?since=${since}`, token)).body,
    render: async () => (await getJson<RenderReply>(`${base}/render`, token)).body,
    revision: async () => (await getJson<{ revision: string; sequence: number }>(`${base}/revision`, token)).body,
    ws: () => openAuthenticatedWs(server.wsUrl, roomId, token),
  };
}

const liveHashes = (render: RenderReply) => render.entries.flatMap((e) => e.added).sort();
const pushed = (msg: Record<string, unknown>) => (msg as { entry: LogEntry }).entry;

// ---------------------------------------------------------------------------

test("late joiner receives all prior links via /render", async () => {
  await withServer(async (server) => {
    const roomId = randomUUID();
    const a = await member(server, roomId);
    const hashes = [randomLinkHash(), randomLinkHash(), randomLinkHash()];
    const commit = makeBatchCommit(hashes);
    const reply = await a.commit(commit);
    assert.equal(reply.sequence, 1);

    // B signs in later: no WebSocket, the render a fresh member's language makes.
    const b = await member(server, roomId);
    const render = await b.render();
    assert.deepEqual(liveHashes(render), [...hashes].sort(), "B must see all 3 of A's links");
    assert.deepEqual(render.entries[0].batch, commit.batch, "with the batch that opens them");
    assert.equal(render.revision, reply.revision);
    assert.equal(render.upto, reply.sequence);
  });
});

test("real-time WS push: A commits, B receives the entry with its sequence and revision", async () => {
  await withServer(async (server) => {
    const roomId = randomUUID();
    const a = await member(server, roomId);
    const b = await member(server, roomId);
    const wsB = await b.ws();
    const collector = collectMessages(wsB);

    const commit = makeBatchCommit([randomLinkHash()]);
    const reply = await a.commit(commit);

    const entry = pushed(await collector.waitForType("diff"));
    assert.deepEqual(entry, { ...commit, sequence: reply.sequence, revision: reply.revision });
    closeAll(wsB);
  });
});

test("bidirectional sync: both agents commit and receive each other's batches", async () => {
  await withServer(async (server) => {
    const roomId = randomUUID();
    const a = await member(server, roomId);
    const b = await member(server, roomId);
    const [wsA, wsB] = [await a.ws(), await b.ws()];
    const [collectorA, collectorB] = [collectMessages(wsA), collectMessages(wsB)];

    const fromA = randomLinkHash();
    await a.commit(makeBatchCommit([fromA]));
    assert.deepEqual(pushed(await collectorB.waitForType("diff")).added, [fromA]);

    const fromB = randomLinkHash();
    await b.commit(makeBatchCommit([fromB]));
    assert.deepEqual(pushed(await collectorA.waitForType("diff")).added, [fromB]);

    assert.deepEqual(liveHashes(await a.render()), [fromA, fromB].sort());
    closeAll(wsA, wsB);
  });
});

test("offline catch-up: B disconnects, A commits, B catches up via /sync?since=N", async () => {
  await withServer(async (server) => {
    const roomId = randomUUID();
    const a = await member(server, roomId);
    const b = await member(server, roomId);
    const cursor = (await a.commit(makeBatchCommit([randomLinkHash()]))).sequence!;

    const wsB = await b.ws();
    wsB.close();
    await waitFor(() => wsB.readyState === wsB.CLOSED, 2000);

    const offline = [randomLinkHash(), randomLinkHash()];
    for (const hash of offline) await a.commit(makeBatchCommit([hash]));

    const caughtUp = await b.sync(cursor);
    assert.deepEqual(caughtUp.entries.map((e) => e.added[0]), offline, "B gets the 2 entries committed while offline");
    assert.equal(caughtUp.sequence, cursor + 2);
  });
});

test("OR-Set convergence: interleaved adds/removes from both agents yield the same revision", async () => {
  await withServer(async (server) => {
    const roomId = randomUUID();
    const a = await member(server, roomId);
    const b = await member(server, roomId);
    const [x, y, z] = [randomLinkHash(), randomLinkHash(), randomLinkHash()];

    await a.commit(makeBatchCommit([x, y]));
    await b.commit(makeBatchCommit([z]));
    // B removes a link A added: the server matches the hash, never the author.
    await b.commit(makeBatchCommit([], [x]));

    const [revA, revB] = [await a.revision(), await b.revision()];
    assert.deepEqual(revA, revB, "revisions must converge");
    assert.equal(revA.revision, revisionOf([y, z]));
    assert.deepEqual(liveHashes(await a.render()), [y, z].sort());
  });
});

test("WS push and HTTP sync return identical entries", async () => {
  await withServer(async (server) => {
    const roomId = randomUUID();
    const a = await member(server, roomId);
    const b = await member(server, roomId);
    const wsB = await b.ws();
    const collector = collectMessages(wsB);

    await a.commit(makeBatchCommit([randomLinkHash()], [], 500));
    const entry = pushed(await collector.waitForType("diff"));
    assert.deepEqual(entry, (await b.sync()).entries[0]);
    closeAll(wsB);
  });
});

test("room isolation: commits in room-1 do not leak into room-2", async () => {
  await withServer(async (server) => {
    const [roomA, roomB] = [randomUUID(), randomUUID()];
    const a1 = await member(server, roomA);
    const a2 = await member(server, roomB);
    const [h1, h2] = [randomLinkHash(), randomLinkHash()];
    await a1.commit(makeBatchCommit([h1]));
    await a2.commit(makeBatchCommit([h2]));

    assert.deepEqual(liveHashes(await a1.render()), [h1]);
    assert.deepEqual(liveHashes(await a2.render()), [h2]);
  });
});

test("WS push reaches all connected agents except the committer", async () => {
  await withServer(async (server) => {
    const roomId = randomUUID();
    const [a, b, c] = [await member(server, roomId), await member(server, roomId), await member(server, roomId)];
    const [wsA, wsB, wsC] = [await a.ws(), await b.ws(), await c.ws()];
    const [cA, cB, cC] = [collectMessages(wsA), collectMessages(wsB), collectMessages(wsC)];

    const fromB = await b.commit(makeBatchCommit([randomLinkHash()]));
    await cA.waitForType("diff");
    await cC.waitForType("diff");

    // A sentinel from A on B's socket: pushes keep their order, so B would
    // have had its own entry before this one.
    const sentinel = await a.commit(makeBatchCommit([randomLinkHash()]));
    await waitFor(() => cB.messages.some((m) => m.type === "diff"));
    assert.deepEqual(
      cB.messages.filter((m) => m.type === "diff").map((m) => pushed(m).sequence),
      [sentinel.sequence],
      `the committer gets no push of its own entry ${fromB.sequence}`
    );
    closeAll(wsA, wsB, wsC);
  });
});

test("burst commit: a batch of 50 links arrives whole via render", async () => {
  await withServer(async (server) => {
    const roomId = randomUUID();
    const a = await member(server, roomId);
    const b = await member(server, roomId);
    const hashes = Array.from({ length: 50 }, randomLinkHash);
    await a.commit(makeBatchCommit(hashes));
    assert.deepEqual(liveHashes(await b.render()), [...hashes].sort(), "all 50 links must arrive via render");
  });
});

test("sequence numbers are dense across interleaved commits from both agents", async () => {
  await withServer(async (server) => {
    const roomId = randomUUID();
    const a = await member(server, roomId);
    const b = await member(server, roomId);

    const sequences: number[] = [];
    for (let i = 0; i < 6; i++) {
      sequences.push((await (i % 2 === 0 ? a : b).commit(makeBatchCommit([randomLinkHash()]))).sequence!);
    }
    assert.deepEqual(sequences, [1, 2, 3, 4, 5, 6]);

    const partial = await a.sync(3);
    assert.deepEqual(partial.entries.map((e) => e.sequence), [4, 5, 6]);
    assert.equal(partial.sequence, 6);
  });
});

test("WS reconnect: catch-up returns the gap, and the new socket receives later entries live", async () => {
  await withServer(async (server) => {
    const roomId = randomUUID();
    const a = await member(server, roomId);
    const b = await member(server, roomId);
    const cursor = (await a.commit(makeBatchCommit([randomLinkHash()]))).sequence!;

    const ws1 = await b.ws();
    ws1.close();
    await waitFor(() => ws1.readyState === ws1.CLOSED, 2000);

    const gap = randomLinkHash();
    await a.commit(makeBatchCommit([gap]));

    // B reconnects, then catches up over HTTP, as the language does on open.
    const ws2 = await b.ws();
    const collector = collectMessages(ws2);
    const catchUp = await b.sync(cursor);
    assert.deepEqual(catchUp.entries.map((e) => e.added), [[gap]], "catch-up returns the 1 missed entry");

    const live = randomLinkHash();
    await a.commit(makeBatchCommit([live]));
    assert.deepEqual(pushed(await collector.waitForType("diff")).added, [live]);
    closeAll(ws2);
  });
});
