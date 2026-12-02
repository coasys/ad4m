import assert from "node:assert/strict";
import { randomUUID } from "node:crypto";
import { test } from "node:test";
import type WebSocket from "ws";
import {
  authenticateAgent,
  collectMessages,
  createSignedLink,
  createTestAgent,
  getJson,
  linkHashOf,
  makeBatchCommit,
  openAuthenticatedWs,
  postJson,
  randomLinkHash,
  startTestServer,
  waitFor,
  type MessageCollector,
  type TestServerHandle,
} from "./helpers.js";
import {
  EMPTY_REVISION,
  xorHex,
  type BatchCommit,
  type EncryptedBatch,
  type LinkExpression,
  type PerspectiveDiff,
} from "../src/types.js";

interface CommitReply {
  sequence?: number;
  revision: string;
  error?: string;
}
interface SyncReply {
  diffs: Array<Record<string, unknown> & { sequence: number }>;
  revision: string;
  sequence: number;
  next: number | null;
}
interface RenderReply {
  links: LinkExpression[];
  batches: Array<{ sequence: number; batch: EncryptedBatch; hashes: string[] }>;
  revision: string;
  sequence: number;
  next: string | null;
}

function revisionOf(hashes: string[]): string {
  return hashes.reduce(xorHex, EMPTY_REVISION);
}

/** A room with an admin (who commits) and a member listening on a WebSocket. */
interface Room {
  server: TestServerHandle;
  roomId: string;
  token: string;
  listener: MessageCollector;
  commit: (body: unknown) => Promise<{ status: number; body: CommitReply }>;
  sync: (since?: number) => Promise<SyncReply>;
  render: () => Promise<RenderReply>;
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
  };
}

function diffsSeen(listener: MessageCollector): Array<Record<string, unknown>> {
  return listener.messages.filter((m) => m.type === "diff");
}

/** Commits a fresh batch and waits for its broadcast: every commit before it has been broadcast or never will be. */
async function sentinel(room: Room): Promise<number> {
  const reply = await room.commit(makeBatchCommit([randomLinkHash()]));
  const sequence = reply.body.sequence!;
  await waitFor(() => diffsSeen(room.listener).some((m) => m.sequence === sequence));
  return sequence;
}

test("a per-link commit that changes nothing is not logged, not broadcast, and its reply names no sequence", async () => {
  await withRoom(async (room) => {
    const agent = await createTestAgent();
    const link = await createSignedLink(agent, { source: "a", predicate: "p", target: "b" });
    const first = await room.commit({ additions: [link], removals: [] });
    assert.deepEqual(first.body, { sequence: 1, revision: revisionOf([linkHashOf(link)]) });

    const resend = await room.commit({ additions: [link], removals: [] });
    assert.equal(resend.status, 200);
    assert.deepEqual(resend.body, { revision: revisionOf([linkHashOf(link)]) });

    // Removing a link the room does not hold changes nothing either.
    const stranger = await createSignedLink(agent, { source: "x", predicate: "p", target: "y" });
    assert.deepEqual((await room.commit({ additions: [], removals: [stranger] })).body, {
      revision: revisionOf([linkHashOf(link)]),
    });

    const sentinelSequence = await sentinel(room);
    assert.equal(sentinelSequence, 2, "the no-ops took no sequence");
    assert.deepEqual(diffsSeen(room.listener).map((m) => m.sequence), [1, 2]);
    assert.deepEqual((await room.sync()).diffs.map((d) => d.sequence), [1, 2]);
  });
});

test("a commit that adds and removes the same absent hash changes nothing and is not logged; for an active hash the removal wins", async () => {
  await withRoom(async (room) => {
    const agent = await createTestAgent();
    const link = await createSignedLink(agent, { source: "a", predicate: "p", target: "b" });
    const absent = randomLinkHash();
    assert.deepEqual((await room.commit({ additions: [link], removals: [link] })).body, { revision: EMPTY_REVISION });
    assert.deepEqual((await room.commit(makeBatchCommit([absent], [absent]))).body, { revision: EMPTY_REVISION });
    assert.equal(await sentinel(room), 1, "the no-ops took no sequence");
    assert.deepEqual(diffsSeen(room.listener).map((m) => m.sequence), [1]);

    const active = randomLinkHash();
    await room.commit(makeBatchCommit([active]));
    const reply = await room.commit(makeBatchCommit([active], [active]));
    assert.equal(reply.body.sequence, 3);
    assert.deepEqual((await room.sync(2)).diffs.map((d) => [d.added, d.removed]), [[[], [active]]]);
  });
});

test("a partly new per-link commit logs and broadcasts only the part that changed", async () => {
  await withRoom(async (room) => {
    const agent = await createTestAgent();
    const [a, b, c] = await Promise.all(
      ["a", "b", "c"].map((t) => createSignedLink(agent, { source: "s", predicate: "p", target: t })),
    );
    const stranger = await createSignedLink(agent, { source: "x", predicate: "p", target: "y" });
    await room.commit({ additions: [a, b], removals: [] });
    const reply = await room.commit({ additions: [b, c], removals: [a, stranger] });
    assert.deepEqual(reply.body, { sequence: 2, revision: revisionOf([linkHashOf(b), linkHashOf(c)]) });

    const logged = (await room.sync(1)).diffs[0] as unknown as PerspectiveDiff;
    assert.deepEqual(logged.additions.map(linkHashOf), [linkHashOf(c)]);
    assert.deepEqual(logged.removals.map(linkHashOf), [linkHashOf(a)]);
    const broadcast = await waitForDiff(room.listener, 2);
    assert.deepEqual((broadcast.payload as PerspectiveDiff).additions.map(linkHashOf), [linkHashOf(c)]);
    assert.deepEqual((broadcast.payload as PerspectiveDiff).removals.map(linkHashOf), [linkHashOf(a)]);
  });
});

async function waitForDiff(listener: MessageCollector, sequence: number): Promise<Record<string, unknown>> {
  await waitFor(() => diffsSeen(listener).some((m) => m.sequence === sequence));
  return diffsSeen(listener).find((m) => m.sequence === sequence)!;
}

test("a batch commit is logged, broadcast and rendered with its hashes in the clear and its links sealed", async () => {
  await withRoom(async (room) => {
    const [h1, h2, h3] = [randomLinkHash(), randomLinkHash(), randomLinkHash()];
    const first = makeBatchCommit([h1, h2]);
    const reply = await room.commit(first);
    assert.deepEqual(reply.body, { sequence: 1, revision: revisionOf([h1, h2]) });
    assert.deepEqual((await waitForDiff(room.listener, 1)).payload, first);
    assert.deepEqual((await room.sync()).diffs, [{ ...first, sequence: 1 }]);

    // The second batch adds h3 and removes h1: the render sends the first batch with h2 only.
    const second = makeBatchCommit([h3], [h1]);
    assert.deepEqual((await room.commit(second)).body, { sequence: 2, revision: revisionOf([h2, h3]) });
    let render = await room.render();
    assert.deepEqual(render.links, []);
    assert.deepEqual(render.batches, [
      { sequence: 1, batch: first.batch, hashes: [h2] },
      { sequence: 2, batch: second.batch, hashes: [h3] },
    ]);
    assert.equal(render.revision, revisionOf([h2, h3]));

    // Once all its links are removed, a batch is no longer rendered.
    await room.commit(makeBatchCommit([], [h2]));
    render = await room.render();
    assert.deepEqual(render.batches.map((b) => b.sequence), [2]);
  });
});

test("a resent batch is a no-op and a partly new one keeps only its new hashes", async () => {
  await withRoom(async (room) => {
    const [h1, h2, h3, absent] = [randomLinkHash(), randomLinkHash(), randomLinkHash(), randomLinkHash()];
    const first = makeBatchCommit([h1, h2]);
    await room.commit(first);
    assert.deepEqual((await room.commit(first)).body, { revision: revisionOf([h1, h2]) });

    const partial = makeBatchCommit([h2, h3], [absent]);
    assert.deepEqual((await room.commit(partial)).body, { sequence: 2, revision: revisionOf([h1, h2, h3]) });
    const expected = { batch: partial.batch, added: [h3], removed: [] };
    assert.deepEqual((await room.sync(1)).diffs, [{ ...expected, sequence: 2 }]);
    assert.deepEqual((await waitForDiff(room.listener, 2)).payload, expected);
    // h2 stays with the batch that first added it.
    assert.deepEqual((await room.render()).batches.map((b) => [b.sequence, b.hashes.sort()]), [
      [1, [h1, h2].sort()],
      [2, [h3]],
    ]);
    assert.equal(await sentinel(room), 3);
    assert.deepEqual(diffsSeen(room.listener).map((m) => m.sequence), [1, 2, 3]);
  });
});

test("a malformed batch commit is refused", async () => {
  await withRoom(async (room) => {
    const good = makeBatchCommit([randomLinkHash()]);
    const bad: Array<[string, unknown]> = [
      ["a field beside the batch", { ...good, note: "clear text" }],
      ["a field inside the batch", { ...good, batch: { ...good.batch, plaintext: "x" } }],
      ["no nonce", { ...good, batch: { ciphertext: good.batch.ciphertext, key_version: 1 } }],
      ["a zero key version", { ...good, batch: { ...good.batch, key_version: 0 } }],
      ["a hash that is not 64 hex", { ...good, added: ["abc"] }],
      ["an upper-case hash", { ...good, added: [randomLinkHash().toUpperCase()] }],
      ["no removed list", { batch: good.batch, added: good.added }],
      ["nothing added or removed", { ...good, added: [] }],
      ["an array body", [good]],
    ];
    for (const [what, body] of bad) {
      const reply = await room.commit(body);
      assert.equal(reply.status, 400, what);
    }
    assert.deepEqual((await room.sync()).diffs, []);
  });
});

test("one server keeps a per-link room and a batch room side by side", async () => {
  const server = await startTestServer();
  const sockets: WebSocket[] = [];
  try {
    const perLink = await openRoom(server, sockets);
    const batched = await openRoom(server, sockets);
    const agent = await createTestAgent();
    const link = await createSignedLink(agent, { source: "a", predicate: "p", target: "b" });
    const batch: BatchCommit = makeBatchCommit([randomLinkHash()]);

    assert.equal((await perLink.commit({ additions: [link], removals: [] })).body.sequence, 1);
    assert.equal((await batched.commit(batch)).body.sequence, 1);

    const perLinkRender = await perLink.render();
    assert.deepEqual(perLinkRender.links, [link]);
    assert.deepEqual(perLinkRender.batches, []);
    const batchRender = await batched.render();
    assert.deepEqual(batchRender.links, []);
    assert.deepEqual(batchRender.batches, [{ sequence: 1, batch: batch.batch, hashes: batch.added }]);

    assert.deepEqual((await perLink.sync()).diffs, [{ additions: [link], removals: [], sequence: 1 }]);
    assert.deepEqual((await batched.sync()).diffs, [{ ...batch, sequence: 1 }]);
    assert.deepEqual((await waitForDiff(perLink.listener, 1)).payload, { additions: [link], removals: [] });
    assert.deepEqual((await waitForDiff(batched.listener, 1)).payload, batch);
  } finally {
    for (const s of sockets) s.close();
    await server.close();
  }
});
