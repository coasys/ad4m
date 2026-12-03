/**
 * Paged /render (a snapshot pinned at `upto`, keyset-paged on
 * (sequence, link_hash)), paged /sync, and compressed answers. The server
 * sizes every page by bytes (PAGE_BYTES) and items (MAX_PAGE_ITEMS); a
 * client's `limit` is ignored.
 */
import assert from "node:assert/strict";
import { randomUUID } from "node:crypto";
import { get as httpGet } from "node:http";
import { test } from "node:test";
import { gunzipSync } from "node:zlib";
import {
  authenticateAgent,
  createSignedLink,
  createTestAgent,
  getJson,
  linkHashOf,
  makeBatchCommit,
  randomLinkHash,
  startTestServer,
  type TestAgent,
  type JsonResponse,
  type TestServerHandle,
} from "./helpers.js";
import { MAX_PAGE_ITEMS, PAGE_BYTES } from "../src/routes.js";
import type { BatchCommit, CommitEntry, EncryptedBatch, LinkExpression } from "../src/types.js";

interface RenderPage {
  links: LinkExpression[];
  batches: Array<{ sequence: number; batch: EncryptedBatch; hashes: string[] }>;
  revision: string;
  sequence: number;
  upto: number;
  next: string | null;
}

interface SyncPage {
  diffs: Array<CommitEntry & { sequence: number }>;
  revision: string;
  sequence: number;
  next: number | null;
}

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
function commit(server: TestServerHandle, roomId: string, did: string, entry: CommitEntry): number {
  return server.built.db.applyDiffAndAppend(roomId, entry, did).sequence;
}

/** `n` links whose encrypted JSON is about `bytes` long each. */
async function makeLinks(agent: TestAgent, n: number, tag: string, bytes = 0): Promise<LinkExpression[]> {
  const links: LinkExpression[] = [];
  for (let i = 0; i < n; i++) {
    // Base64 makes the ciphertext 4/3 of the plaintext.
    const target = "t".repeat(Math.floor((bytes * 3) / 4));
    links.push(await createSignedLink(agent, { source: `${tag}-${i}`, predicate: "p", target }));
  }
  return links;
}

/** Every page of a render, sending `query` (such as a `limit`) with each request. */
async function renderAll(server: TestServerHandle, roomId: string, token: string, query = ""): Promise<RenderPage[]> {
  const pages: RenderPage[] = [];
  let next: string | null = null;
  do {
    const params: string = [query, next === null ? "" : `next=${encodeURIComponent(next)}`].filter(Boolean).join("&");
    const res: JsonResponse<RenderPage> = await getJson<RenderPage>(`${server.url}/rooms/${roomId}/render?${params}`, token);
    assert.equal(res.status, 200);
    pages.push(res.body);
    next = res.body.next;
  } while (next !== null);
  return pages;
}

/** Every page of the diff log after `since`, sending `query` with each request. */
async function syncAll(server: TestServerHandle, roomId: string, token: string, since = 0, query = ""): Promise<SyncPage[]> {
  const pages: SyncPage[] = [];
  for (;;) {
    const params = [`since=${since}`, query].filter(Boolean).join("&");
    const res = await getJson<SyncPage>(`${server.url}/rooms/${roomId}/sync?${params}`, token);
    assert.equal(res.status, 200);
    pages.push(res.body);
    if (res.body.next === null) return pages;
    since = res.body.next;
  }
}

/** The UTF-8 bytes of the JSON a page's items take, as the server counts them. */
function itemBytes(items: unknown[]): number {
  return items.reduce<number>((sum, item) => sum + Buffer.byteLength(JSON.stringify(item), "utf8"), 0);
}

/** The hashes of the room's active links, read straight from the DB. */
function activeHashes(server: TestServerHandle, roomId: string): string[] {
  return [...server.built.db.activeLinksAfter(roomId, Number.MAX_SAFE_INTEGER, { sequence: 0, hash: "" })]
    .map((row) => row.link_hash);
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
    // About 7 links of 130 kB fit a page.
    const links = await makeLinks(agent, 20, "big", 130_000);
    for (const link of links) commit(server, roomId, agent.did, { additions: [link], removals: [] });

    const pages = await renderAll(server, roomId, token);
    assert.deepEqual(Object.keys(pages[0]).sort(), ["batches", "links", "next", "revision", "sequence", "upto"]);
    assert.ok(pages.length >= 3, `20 links of 130 kB take several pages, got ${pages.length}`);
    for (const page of pages) {
      assert.ok(page.links.length > 1, "a page holds every link that fits, not one");
      assert.ok(itemBytes(page.links) <= PAGE_BYTES, "no page passes PAGE_BYTES");
      assert.equal(page.upto, 20);
    }
    assert.deepEqual(pages.flatMap((p) => p.links.map(linkHashOf)), links.map(linkHashOf), "every link once, in order");

    // The bundle in use asks for 500 links per render page and 100 diffs per sync page; any limit is ignored.
    for (const limit of ["limit=1", "limit=500", "limit=0", "limit=abc"]) {
      assert.deepEqual(await renderAll(server, roomId, token, limit), pages, limit);
    }

    const syncPages = await syncAll(server, roomId, token);
    assert.ok(syncPages.length >= 3);
    for (const page of syncPages) {
      assert.ok(page.diffs.length > 1);
      assert.ok(itemBytes(page.diffs.map(({ sequence: _, ...entry }) => entry)) <= PAGE_BYTES);
      assert.equal(page.sequence, 20, "sequence is still the room's latest");
    }
    assert.deepEqual(syncPages.flatMap((p) => p.diffs.map((d) => d.sequence)), links.map((_, i) => i + 1));
    assert.deepEqual(syncPages.map((p) => p.next), [...syncPages.slice(1).map((p) => p.diffs[0].sequence - 1), null]);
    assert.deepEqual(await syncAll(server, roomId, token, 0, "limit=100"), syncPages);
  });
});

test("pages count UTF-8 bytes, not characters", async () => {
  await withRoom(async ({ server, roomId, agent, token }) => {
    // 200,000 three-byte characters: 600 kB each, so two never share a page,
    // though their 400,000 characters would.
    const wide = "€".repeat(200_000);
    const links = [
      await createSignedLink(agent, { source: "wide-0", predicate: "p", target: wide }),
      await createSignedLink(agent, { source: "wide-1", predicate: "p", target: wide }),
    ];
    for (const link of links) commit(server, roomId, agent.did, { additions: [link], removals: [] });
    for (let i = 0; i < 2; i++) {
      commit(server, roomId, agent.did, {
        batch: { ciphertext: wide, nonce: `n${i}`, key_version: 1 },
        added: [randomLinkHash()],
        removed: [],
      });
    }

    const pages = await renderAll(server, roomId, token);
    assert.equal(pages.length, 4, "each wide link or batch takes a page of its own");
    for (const page of pages) assert.ok(itemBytes([...page.links, ...page.batches]) <= PAGE_BYTES);

    const syncPages = await syncAll(server, roomId, token);
    assert.deepEqual(syncPages.map((p) => p.diffs.map((d) => d.sequence)), [[1], [2], [3], [4]]);
  });
});

test("a diff or batch larger than a page goes alone and whole, in render and sync", async () => {
  await withRoom(async ({ server, roomId, agent, token }) => {
    const small = makeBatchCommit([randomLinkHash(), randomLinkHash()]);
    // 1.2 MB of ciphertext, 1.6 MB in base64: more than a page.
    const big = makeBatchCommit([randomLinkHash(), randomLinkHash(), randomLinkHash()], [], 1_200_000);
    const after = makeBatchCommit([randomLinkHash()]);
    for (const entry of [small, big, after]) commit(server, roomId, agent.did, entry);

    const pages = await renderAll(server, roomId, token);
    const batchesOf = (page: RenderPage) => page.batches.map((b) => ({ sequence: b.sequence, hashes: b.hashes }));
    assert.deepEqual(pages.map(batchesOf), [
      [{ sequence: 1, hashes: [...small.added].sort() }],
      [{ sequence: 2, hashes: [...big.added].sort() }],
      [{ sequence: 3, hashes: after.added }],
    ]);
    assert.deepEqual(pages[1].batches[0].batch, big.batch, "the batch arrives whole");
    assert.ok(pages.every((p) => p.links.length === 0));

    const syncPages = await syncAll(server, roomId, token);
    assert.deepEqual(syncPages.map((p) => p.diffs.map((d) => d.sequence)), [[1], [2], [3]]);
    assert.deepEqual((syncPages[1].diffs[0] as BatchCommit).batch, big.batch);

    // A per-link diff larger than a page goes alone too.
    const [huge] = await makeLinks(agent, 1, "huge", 1_100_000);
    commit(server, roomId, agent.did, { additions: [huge], removals: [] });
    const tail = await syncAll(server, roomId, token, 1);
    assert.deepEqual(tail.map((p) => p.diffs.map((d) => d.sequence)), [[2], [3], [4]]);
    const renderTail = (await renderAll(server, roomId, token)).slice(-1)[0];
    assert.deepEqual(renderTail.links.map(linkHashOf), [linkHashOf(huge)]);
  });
});

test("a page carries at most MAX_PAGE_ITEMS links or diffs, however small", async () => {
  await withRoom(async ({ server, roomId, agent, token }) => {
    const db = server.built.db;
    db.raw.transaction(() => {
      for (let i = 0; i <= MAX_PAGE_ITEMS; i++) commit(server, roomId, agent.did, makeBatchCommit([randomLinkHash()], [], 8));
    })();

    const pages = await renderAll(server, roomId, token);
    assert.deepEqual(pages.map((p) => p.batches.length), [MAX_PAGE_ITEMS, 1]);
    const syncPages = await syncAll(server, roomId, token);
    assert.deepEqual(syncPages.map((p) => p.diffs.length), [MAX_PAGE_ITEMS, 1]);
  });
});

test("render counts every hash of a batch against the page budgets before it admits the batch", async () => {
  await withRoom(async ({ server, roomId, agent, token }) => {
    const hashes = (n: number) => Array.from({ length: n }, randomLinkHash);
    const hashCounts = async () =>
      (await renderAll(server, roomId, token)).map((p) => p.batches.map((b) => b.hashes.length));

    // Two batches of 3,000 hashes each fit MAX_PAGE_ITEMS alone, not together.
    for (const entry of [makeBatchCommit(hashes(3000)), makeBatchCommit(hashes(3000))]) {
      commit(server, roomId, agent.did, entry);
    }
    assert.deepEqual(await hashCounts(), [[3000], [3000]]);

    // A batch with more hashes than MAX_PAGE_ITEMS goes alone, on a page of its own.
    commit(server, roomId, agent.did, makeBatchCommit(hashes(MAX_PAGE_ITEMS + 1)));
    assert.deepEqual(await hashCounts(), [[3000], [3000], [MAX_PAGE_ITEMS + 1]]);
  });

  await withRoom(async ({ server, roomId, agent, token }) => {
    // 800 kB of base64 and 4,000 hashes (about 270 kB) pass PAGE_BYTES together, not MAX_PAGE_ITEMS.
    commit(server, roomId, agent.did, makeBatchCommit([randomLinkHash()], [], 600_000));
    commit(server, roomId, agent.did, makeBatchCommit(Array.from({ length: 4000 }, randomLinkHash)));
    const pages = await renderAll(server, roomId, token);
    assert.deepEqual(pages.map((p) => p.batches.map((b) => b.hashes.length)), [[1], [4000]]);
  });
});

test("a paged render stays a snapshot under concurrent writes, and the tail from upto completes it", async () => {
  await withRoom(async ({ server, roomId, agent, token }) => {
    const initial = await makeLinks(agent, 30, "init", 130_000);
    for (const link of initial) commit(server, roomId, agent.did, { additions: [link], removals: [] });

    const first = await getJson<RenderPage>(`${server.url}/rooms/${roomId}/render`, token);
    assert.equal(first.body.upto, 30);
    assert.ok(first.body.next !== null);
    const sentFirst = new Set(first.body.links.map(linkHashOf));
    const notYetSent = initial.find((l) => !sentFirst.has(linkHashOf(l)))!;
    const alreadySent = first.body.links[0];

    // Writes between pages: one add, a removal of a link the next pages would
    // have carried, and a removal of one already sent.
    const [added] = await makeLinks(agent, 1, "late");
    commit(server, roomId, agent.did, { additions: [added], removals: [] });
    commit(server, roomId, agent.did, { additions: [], removals: [notYetSent] });
    commit(server, roomId, agent.did, { additions: [], removals: [alreadySent] });

    const pages = [first.body];
    let next: string | null = first.body.next;
    while (next !== null) {
      const res: JsonResponse<RenderPage> = await getJson<RenderPage>(`${server.url}/rooms/${roomId}/render?next=${encodeURIComponent(next)}`, token);
      assert.equal(res.body.upto, 30, "later pages keep the first page's upto");
      pages.push(res.body);
      next = res.body.next;
    }
    const later = pages.slice(1).flatMap((p) => p.links.map(linkHashOf));
    assert.ok(!later.includes(linkHashOf(added)), "a link added after upto is not in the snapshot");
    assert.ok(!later.includes(linkHashOf(notYetSent)), "a link removed before its page was read is not sent");

    // Client view: snapshot, then the diff log after upto.
    const state = new Map<string, LinkExpression>();
    for (const page of pages) for (const l of page.links) state.set(linkHashOf(l), l);
    const [tail] = await syncAll(server, roomId, token, 30);
    for (const d of tail.diffs) {
      if (!("additions" in d)) throw new Error("a per-link room's log holds per-link diffs");
      for (const l of d.additions) state.set(linkHashOf(l), l);
      for (const l of d.removals) state.delete(linkHashOf(l));
    }
    assert.deepEqual(new Set(state.keys()), new Set(activeHashes(server, roomId)));
    assert.equal(tail.next, null);
    assert.equal(tail.revision, server.built.db.getRoomRevision(roomId));
  });
});

test("render refuses an unusable cursor", async () => {
  await withRoom(async ({ server, roomId, token }) => {
    for (const next of ["garbage", Buffer.from("[1,2]").toString("base64url"), Buffer.from('["a",1,"h"]').toString("base64url")]) {
      const res = await getJson(`${server.url}/rooms/${roomId}/render?next=${next}`, token);
      assert.equal(res.status, 400, next);
    }
  });
});

test("JSON answers are compressed for a client that accepts it, and plain for one that does not", async () => {
  await withRoom(async ({ server, roomId, agent, token }) => {
    const links = await makeLinks(agent, 50, "big");
    commit(server, roomId, agent.did, { additions: links, removals: [] });
    const url = `${server.url}/rooms/${roomId}/render`;
    const auth = { authorization: `Bearer ${token}` };

    const plain = await rawGet(url, auth);
    assert.equal(plain.headers["content-encoding"], undefined);
    const plainBody = JSON.parse(plain.body.toString("utf8"));
    assert.equal(plainBody.links.length, 50);

    const gz = await rawGet(url, { ...auth, "accept-encoding": "gzip" });
    assert.equal(gz.headers["content-encoding"], "gzip");
    assert.ok(gz.body.length < plain.body.length, "the gzip body is smaller");
    assert.deepEqual(JSON.parse(gunzipSync(gz.body).toString("utf8")), plainBody);
  });
});
