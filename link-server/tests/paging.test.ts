/**
 * Paged /render (the entries in `(after, upto]` that still add a live link,
 * a snapshot pinned at `upto`), paged /sync, and compressed answers. The
 * server sizes every page by bytes (PAGE_BYTES) and link hashes
 * (MAX_PAGE_ITEMS); a client's `limit` is ignored.
 */
import assert from "node:assert/strict";
import { randomUUID } from "node:crypto";
import { get as httpGet } from "node:http";
import { test } from "node:test";
import { gunzipSync } from "node:zlib";
import {
  authenticateAgent,
  createTestAgent,
  getJson,
  makeBatchCommit,
  randomLinkHash,
  revisionOf,
  startTestServer,
  type RenderReply,
  type SyncReply,
  type TestAgent,
  type TestServerHandle,
} from "./helpers.js";
import { MAX_PAGE_ITEMS, PAGE_BYTES } from "../src/routes.js";
import type { BatchCommit } from "../src/types.js";

async function withRoom(
  fn: (ctx: { server: TestServerHandle; roomId: string; agent: TestAgent; token: string }) => Promise<void>
): Promise<void> {
  const server = await startTestServer();
  try {
    const roomId = randomUUID();
    const agent = await createTestAgent();
    const token = await authenticateAgent(server.url, roomId, agent);
    await fn({ server, roomId, agent, token });
  } finally {
    await server.close();
  }
}

/** Commits straight into the DB: the commit rate limit would make 60 HTTP commits take a minute. */
function commit(server: TestServerHandle, roomId: string, did: string, entry: BatchCommit): number {
  return server.built.db.commit(roomId, entry, did)!.sequence;
}

/** Every page of a render, from `after` (or 0), sending `query` (such as a `limit`) with each request. */
async function renderAll(server: TestServerHandle, roomId: string, token: string, query = ""): Promise<RenderReply[]> {
  const pages: RenderReply[] = [];
  let after = 0;
  let upto: number | null = null;
  for (;;) {
    const params: string = [query, `after=${after}`, upto === null ? "" : `upto=${upto}`].filter(Boolean).join("&");
    const res: { status: number; body: RenderReply } = await getJson<RenderReply>(`${server.url}/rooms/${roomId}/render?${params}`, token);
    assert.equal(res.status, 200);
    pages.push(res.body);
    upto = res.body.upto;
    if (res.body.next === null) return pages;
    after = res.body.next;
  }
}

/** Every page of the log after `since`, sending `query` with each request. */
async function syncAll(server: TestServerHandle, roomId: string, token: string, since = 0, query = ""): Promise<SyncReply[]> {
  const pages: SyncReply[] = [];
  for (;;) {
    const params = [`since=${since}`, query].filter(Boolean).join("&");
    const res = await getJson<SyncReply>(`${server.url}/rooms/${roomId}/sync?${params}`, token);
    assert.equal(res.status, 200);
    pages.push(res.body);
    if (res.body.next === null) return pages;
    since = res.body.next;
  }
}

/** The bytes of the JSON a page's entries take. */
function entryBytes(entries: unknown[]): number {
  return entries.reduce<number>((sum, entry) => sum + Buffer.byteLength(JSON.stringify(entry), "utf8"), 0);
}

/** A raw GET, so the test decides the Accept-Encoding header (fetch always sends one). */
function rawGet(url: string, headers: Record<string, string>): Promise<{ headers: Record<string, unknown>; body: Buffer }> {
  return new Promise((resolve, reject) => {
    httpGet(url, { headers }, (res) => {
      const chunks: Buffer[] = [];
      res.on("data", (c: Buffer) => chunks.push(c));
      res.on("end", () => resolve({ headers: res.headers, body: Buffer.concat(chunks) }));
      res.on("error", reject);
    }).on("error", reject);
  });
}

test("render and sync pages are sized by bytes, whatever limit the client sends", async () => {
  await withRoom(async ({ server, roomId, agent, token }) => {
    // About 7 batches of 130 kB in base64 fit a page.
    const commits = Array.from({ length: 20 }, () => makeBatchCommit([randomLinkHash()], [], 97_500));
    for (const c of commits) commit(server, roomId, agent.did, c);

    const pages = await renderAll(server, roomId, token);
    assert.deepEqual(Object.keys(pages[0]).sort(), ["entries", "next", "revision", "upto"]);
    assert.ok(pages.length >= 3, `20 batches of 130 kB take several pages, got ${pages.length}`);
    for (const page of pages) {
      assert.ok(page.entries.length > 1, "a page holds every entry that fits, not one");
      assert.ok(entryBytes(page.entries) <= PAGE_BYTES, "no page passes PAGE_BYTES");
      assert.equal(page.upto, 20);
    }
    assert.deepEqual(pages.flatMap((p) => p.entries.map((e) => e.batch)), commits.map((c) => c.batch), "every batch once, in order");

    for (const limit of ["limit=1", "limit=500", "limit=0", "limit=abc"]) {
      assert.deepEqual(await renderAll(server, roomId, token, limit), pages, limit);
    }

    const syncPages = await syncAll(server, roomId, token);
    assert.ok(syncPages.length >= 3);
    for (const page of syncPages) {
      assert.ok(page.entries.length > 1);
      assert.ok(entryBytes(page.entries) <= PAGE_BYTES);
      assert.equal(page.sequence, 20, "sequence is still the room's latest");
    }
    assert.deepEqual(syncPages.flatMap((p) => p.entries.map((d) => d.sequence)), commits.map((_, i) => i + 1));
    assert.deepEqual(syncPages.map((p) => p.next), [...syncPages.slice(1).map((p) => p.entries[0].sequence - 1), null]);
    assert.deepEqual(await syncAll(server, roomId, token, 0, "limit=100"), syncPages);
  });
});

test("an entry larger than a page goes alone and whole, in render and sync", async () => {
  await withRoom(async ({ server, roomId, agent, token }) => {
    const small = makeBatchCommit([randomLinkHash(), randomLinkHash()]);
    // 1.2 MB of ciphertext, 1.6 MB in base64: more than a page.
    const big = makeBatchCommit([randomLinkHash(), randomLinkHash(), randomLinkHash()], [], 1_200_000);
    const after = makeBatchCommit([randomLinkHash()]);
    for (const c of [small, big, after]) commit(server, roomId, agent.did, c);

    const pages = await renderAll(server, roomId, token);
    assert.deepEqual(pages.map((p) => p.entries.map((e) => e.sequence)), [[1], [2], [3]]);
    assert.deepEqual(pages[1].entries[0].batch, big.batch, "the batch arrives whole");
    assert.deepEqual(pages[1].entries[0].added, big.added);

    const syncPages = await syncAll(server, roomId, token);
    assert.deepEqual(syncPages.map((p) => p.entries.map((d) => d.sequence)), [[1], [2], [3]]);
    assert.deepEqual(syncPages[1].entries[0].batch, big.batch);
  });
});

test("a page carries at most MAX_PAGE_ITEMS link hashes, however small its entries", async () => {
  await withRoom(async ({ server, roomId, agent, token }) => {
    // Entries of 100 hashes and 8 ciphertext bytes: about 7 kB each, so the
    // hash budget, not PAGE_BYTES, ends the first page.
    const perEntry = 100;
    const entries = MAX_PAGE_ITEMS / perEntry + 1;
    server.built.db.raw.transaction(() => {
      for (let i = 0; i < entries; i++) {
        commit(server, roomId, agent.did, makeBatchCommit(Array.from({ length: perEntry }, randomLinkHash), [], 8));
      }
    })();

    const perPage = [MAX_PAGE_ITEMS / perEntry, 1];
    assert.deepEqual((await renderAll(server, roomId, token)).map((p) => p.entries.length), perPage);
    assert.deepEqual((await syncAll(server, roomId, token)).map((p) => p.entries.length), perPage);
  });
});

const hashes = (n: number) => Array.from({ length: n }, randomLinkHash);

/** The number of live hashes of each entry, page by page. */
async function hashCounts(server: TestServerHandle, roomId: string, token: string): Promise<number[][]> {
  return (await renderAll(server, roomId, token)).map((p) => p.entries.map((e) => e.added.length));
}

test("render counts every live hash of an entry against the page budgets before it admits the entry", async () => {
  await withRoom(async ({ server, roomId, agent, token }) => {

    // Two batches of 3,000 hashes each fit MAX_PAGE_ITEMS alone, not together.
    for (const c of [makeBatchCommit(hashes(3000)), makeBatchCommit(hashes(3000))]) commit(server, roomId, agent.did, c);
    assert.deepEqual(await hashCounts(server, roomId, token), [[3000], [3000]]);

    // A batch with more hashes than MAX_PAGE_ITEMS goes alone, on a page of its own.
    commit(server, roomId, agent.did, makeBatchCommit(hashes(MAX_PAGE_ITEMS + 1)));
    assert.deepEqual(await hashCounts(server, roomId, token), [[3000], [3000], [MAX_PAGE_ITEMS + 1]]);
  });

  await withRoom(async ({ server, roomId, agent, token }) => {
    // 800 kB of base64 and 4,000 hashes (about 270 kB) pass PAGE_BYTES together, not MAX_PAGE_ITEMS.
    commit(server, roomId, agent.did, makeBatchCommit([randomLinkHash()], [], 600_000));
    commit(server, roomId, agent.did, makeBatchCommit(hashes(4000)));
    assert.deepEqual(await hashCounts(server, roomId, token), [[1], [4000]]);
  });

  await withRoom(async ({ server, roomId, agent, token }) => {
    // Only the live hashes count: a batch of 6,000 with 3,000 removed shares a page with one of 2,000.
    const first = hashes(6000);
    commit(server, roomId, agent.did, makeBatchCommit(first));
    commit(server, roomId, agent.did, makeBatchCommit(hashes(2000), first.slice(0, 3000)));
    assert.deepEqual(await hashCounts(server, roomId, token), [[3000, 2000]]);
  });
});

test("render pages only the entries that still add a live link, by sequence", async () => {
  await withRoom(async ({ server, roomId, agent, token }) => {
    // Entries of 130 kB, so a page holds about 7. Every second one loses its only link later.
    const hashes = Array.from({ length: 30 }, randomLinkHash);
    for (const hash of hashes) commit(server, roomId, agent.did, makeBatchCommit([hash], [], 97_500));
    const dead = hashes.filter((_, i) => i % 2 === 1);
    commit(server, roomId, agent.did, makeBatchCommit([], dead));

    const pages = await renderAll(server, roomId, token);
    assert.ok(pages.length >= 2, "the live entries take more than one page");
    const sequences = pages.flatMap((p) => p.entries.map((e) => e.sequence));
    assert.deepEqual(sequences, hashes.map((_, i) => i + 1).filter((s) => s % 2 === 1), "the live entries, once each, in order");
    assert.ok(pages.every((p) => p.entries.every((e) => e.removed.length === 0)), "a render entry removes nothing");
    assert.deepEqual(pages.slice(0, -1).map((p) => p.next), pages.slice(0, -1).map((p) => p.entries[p.entries.length - 1].sequence));
    assert.equal(pages[0].revision, revisionOf(hashes.filter((_, i) => i % 2 === 0)), "the revision at upto");
    assert.equal(pages[0].upto, 31);
  });
});

/**
 * Counts the log rows (`diffs` rows with their ciphertext) every statement of
 * `raw` reads while `fn` runs.
 */
async function logRowsRead(raw: TestServerHandle["built"]["db"]["raw"], fn: () => Promise<void>): Promise<number> {
  const proto = Object.getPrototypeOf(raw.prepare("SELECT 1"));
  const { get, iterate } = proto;
  const readsLog = (stmt: { source: string }) => /ciphertext\s+FROM diffs/.test(stmt.source);
  let rows = 0;
  proto.get = function (this: { source: string }, ...args: unknown[]) {
    const row = get.apply(this, args);
    if (row !== undefined && readsLog(this)) rows++;
    return row;
  };
  proto.iterate = function* (this: { source: string }, ...args: unknown[]) {
    for (const row of iterate.apply(this, args)) {
      if (readsLog(this)) rows++;
      yield row;
    }
  };
  try {
    await fn();
  } finally {
    proto.get = get;
    proto.iterate = iterate;
  }
  return rows;
}

test("render reads only the log rows of entries that still add a live link, not the removed history", async () => {
  await withRoom(async ({ server, roomId, agent, token }) => {
    // 2,000 entries whose links one later entry removes, then 3 live ones.
    const dead = hashes(2000);
    server.built.db.raw.transaction(() => {
      for (const hash of dead) commit(server, roomId, agent.did, makeBatchCommit([hash]));
      commit(server, roomId, agent.did, makeBatchCommit([], dead));
    })();
    const live = hashes(3);
    for (const hash of live) commit(server, roomId, agent.did, makeBatchCommit([hash]));

    let pages: RenderReply[] = [];
    const rows = await logRowsRead(server.built.db.raw, async () => {
      pages = await renderAll(server, roomId, token);
    });

    assert.deepEqual(pages.map((p) => p.entries.map((e) => [e.sequence, e.added])), [[[2002, [live[0]]], [2003, [live[1]]], [2004, [live[2]]]]]);
    assert.equal(pages[0].next, null);
    assert.equal(rows, live.length, "one log row per live entry");
  });
});

test("a paged render stays a snapshot under concurrent writes, and the tail from upto completes it", async () => {
  await withRoom(async ({ server, roomId, agent, token }) => {
    const initial = Array.from({ length: 30 }, randomLinkHash);
    for (const hash of initial) commit(server, roomId, agent.did, makeBatchCommit([hash], [], 97_500));

    const first = (await getJson<RenderReply>(`${server.url}/rooms/${roomId}/render`, token)).body;
    assert.equal(first.upto, 30);
    assert.notEqual(first.next, null);
    const sent = new Set(first.entries.flatMap((e) => e.added));
    const notYetSent = initial.find((h) => !sent.has(h))!;
    const alreadySent = first.entries[0].added[0];

    // Writes between pages: one add, a removal of a link the next pages would
    // have carried, and a removal of one already sent.
    const late = randomLinkHash();
    commit(server, roomId, agent.did, makeBatchCommit([late]));
    commit(server, roomId, agent.did, makeBatchCommit([], [notYetSent]));
    commit(server, roomId, agent.did, makeBatchCommit([], [alreadySent]));

    const pages = [first];
    for (let next = first.next; next !== null; ) {
      const page: RenderReply = (await getJson<RenderReply>(`${server.url}/rooms/${roomId}/render?after=${next}&upto=${first.upto}`, token)).body;
      assert.equal(page.upto, 30, "later pages keep the first page's upto");
      assert.equal(page.revision, first.revision, "and its revision");
      pages.push(page);
      next = page.next;
    }
    const later = pages.slice(1).flatMap((p) => p.entries.flatMap((e) => e.added));
    assert.ok(!later.includes(late), "a link added after upto is not in the snapshot");
    assert.ok(!later.includes(notYetSent), "a link removed before its page was read is not sent");

    // Client view: snapshot, then the log after upto.
    const state = new Set(pages.flatMap((p) => p.entries.flatMap((e) => e.added)));
    const [tail] = await syncAll(server, roomId, token, first.upto);
    for (const entry of tail.entries) {
      for (const h of entry.added) state.add(h);
      for (const h of entry.removed) state.delete(h);
    }
    const live = [...initial.filter((h) => h !== notYetSent && h !== alreadySent), late];
    assert.deepEqual([...state].sort(), live.sort());
    assert.equal(tail.next, null);
    assert.equal(tail.entries[tail.entries.length - 1].revision, revisionOf(live));
  });
});

test("render pins upto at the head, and refuses an unusable after or upto", async () => {
  await withRoom(async ({ server, roomId, agent, token }) => {
    commit(server, roomId, agent.did, makeBatchCommit([randomLinkHash()]));
    const ahead = await getJson<RenderReply>(`${server.url}/rooms/${roomId}/render?upto=99`, token);
    assert.equal(ahead.body.upto, 1, "an upto past the head is the head");
    for (const query of ["after=-1", "after=abc", "upto=1.5", "upto=-3"]) {
      const res = await getJson(`${server.url}/rooms/${roomId}/render?${query}`, token);
      assert.equal(res.status, 400, query);
    }
  });
});

test("JSON answers are compressed for a client that accepts it, and plain for one that does not", async () => {
  await withRoom(async ({ server, roomId, agent, token }) => {
    // Text-like ciphertext, so the base64 compresses.
    const commitBody = makeBatchCommit(Array.from({ length: 50 }, randomLinkHash));
    commitBody.batch.ciphertext = Buffer.alloc(20_000, "a").toString("base64");
    commit(server, roomId, agent.did, commitBody);
    const url = `${server.url}/rooms/${roomId}/render`;
    const auth = { authorization: `Bearer ${token}` };

    const plain = await rawGet(url, auth);
    assert.equal(plain.headers["content-encoding"], undefined);
    const plainBody = JSON.parse(plain.body.toString("utf8"));
    assert.equal(plainBody.entries[0].added.length, 50);

    const gz = await rawGet(url, { ...auth, "accept-encoding": "gzip" });
    assert.equal(gz.headers["content-encoding"], "gzip");
    assert.ok(gz.body.length < plain.body.length, "the gzip body is smaller");
    assert.deepEqual(JSON.parse(gunzipSync(gz.body).toString("utf8")), plainBody);
  });
});
