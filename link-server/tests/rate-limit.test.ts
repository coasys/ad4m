import assert from "node:assert/strict";
import { randomUUID } from "node:crypto";
import { test } from "node:test";
import { SlidingWindowLimiter } from "../src/rate-limit.js";
import {
  authenticateAgent,
  createTestAgent,
  getJson,
  makeBatchCommit,
  postJson,
  randomLinkHash,
  startTestServer,
  type TestServerHandle,
} from "./helpers.js";

async function withServer(
  overrides: Parameters<typeof startTestServer>[0],
  fn: (server: TestServerHandle) => Promise<void>
): Promise<void> {
  const server = await startTestServer(overrides);
  try {
    await fn(server);
  } finally {
    await server.close();
  }
}

// ---- unit tests for the limiter itself ----

test("SlidingWindowLimiter allows up to the limit, then rejects with a positive retryAfterSec", () => {
  const limiter = new SlidingWindowLimiter(3, 10_000);
  try {
    assert.equal(limiter.check("k").allowed, true);
    assert.equal(limiter.check("k").allowed, true);
    assert.equal(limiter.check("k").allowed, true);
    const fourth = limiter.check("k");
    assert.equal(fourth.allowed, false);
    assert.ok(fourth.retryAfterSec >= 1);
  } finally {
    limiter.close();
  }
});

test("SlidingWindowLimiter tracks keys independently", () => {
  const limiter = new SlidingWindowLimiter(1, 10_000);
  try {
    assert.equal(limiter.check("a").allowed, true);
    assert.equal(limiter.check("a").allowed, false);
    assert.equal(limiter.check("b").allowed, true, "a different key has its own budget");
  } finally {
    limiter.close();
  }
});

test("SlidingWindowLimiter allows again once the window has elapsed", async () => {
  const limiter = new SlidingWindowLimiter(1, 100);
  try {
    assert.equal(limiter.check("k").allowed, true);
    assert.equal(limiter.check("k").allowed, false);
    await new Promise((resolve) => setTimeout(resolve, 130));
    assert.equal(limiter.check("k").allowed, true);
  } finally {
    limiter.close();
  }
});

test("SlidingWindowLimiter with costs: a burst under the budget passes, the cost that would pass it is refused until the window frees enough, and nothing passes ahead of it", (t) => {
  t.mock.timers.enable({ apis: ["Date"], now: 1_000_000 });
  const limiter = new SlidingWindowLimiter(1000, 60_000);
  try {
    assert.equal(limiter.check("k", 400).allowed, true);
    t.mock.timers.tick(10_000);
    assert.equal(limiter.check("k", 400).allowed, true);
    assert.equal(limiter.check("k", 150).remaining, 50, "the budget left is the limit less the window's costs");

    // 400 more needs the first 400 out of the window: 50 s from now.
    const refused = limiter.check("k", 400);
    assert.equal(refused.allowed, false);
    assert.equal(refused.retryAfterSec, 50);
    const after = limiter.check("k", 50);
    assert.equal(after.allowed, false, "a cost that fits does not pass ahead of the refused one");
    assert.equal(after.retryAfterSec, 50);

    t.mock.timers.tick(50_000);
    assert.equal(limiter.check("k", 400).remaining, 50, "the first cost has left the window; the refused ones spent nothing");
    assert.equal(limiter.check("other", 1000).allowed, true, "a different key has its own budget");
  } finally {
    limiter.close();
  }
});

test("SlidingWindowLimiter lets a cost above the whole limit into an empty window only", (t) => {
  t.mock.timers.enable({ apis: ["Date"], now: 1_000_000 });
  const limiter = new SlidingWindowLimiter(1000, 60_000);
  try {
    assert.equal(limiter.check("k", 1500).allowed, true, "alone in its window");
    t.mock.timers.tick(1_000);
    const refused = limiter.check("k", 1);
    assert.equal(refused.allowed, false);
    assert.equal(refused.retryAfterSec, 59);
    t.mock.timers.tick(59_000);
    assert.equal(limiter.check("k", 1500).allowed, true, "the window is empty again");
  } finally {
    limiter.close();
  }
});

// ---- wired into the HTTP layer ----

test("auth endpoint enforces the per-IP limiter and returns 429 with Retry-After", async () => {
  await withServer({ rateLimits: { authIp: { limit: 3, windowMs: 60_000 } } }, async (server) => {
    const roomId = randomUUID();
    let lastStatus = 0;
    let retryAfterHeader: string | null = null;
    for (let i = 0; i < 4; i++) {
      const agent = await createTestAgent();
      const res = await fetch(`${server.url}/rooms/${roomId}/auth`, {
        method: "POST",
        headers: { "content-type": "application/json" },
        body: JSON.stringify({ did: agent.did }),
      });
      lastStatus = res.status;
      retryAfterHeader = res.headers.get("retry-after");
    }
    assert.equal(lastStatus, 429);
    assert.ok(retryAfterHeader && Number(retryAfterHeader) >= 1);
  });
});

test("room endpoints enforce the per-JWT limiter, independently per agent", async () => {
  await withServer({ rateLimits: { roomJwt: { limit: 3, windowMs: 60_000 } } }, async (server) => {
    const roomId = randomUUID();
    const admin = await createTestAgent();
    const member = await createTestAgent();
    const adminToken = await authenticateAgent(server.url, roomId, admin);
    await postJson(`${server.url}/rooms/${roomId}/acl`, { action: "add", did: member.did }, adminToken);
    const memberToken = await authenticateAgent(server.url, roomId, member);

    // admin's earlier acl POST already used one slot of the shared preHandler
    // limiter; drive admin to exhaustion, then confirm member is unaffected.
    let adminLastStatus = 0;
    for (let i = 0; i < 4; i++) {
      const res = await getJson(`${server.url}/rooms/${roomId}/revision`, adminToken);
      adminLastStatus = res.status;
    }
    assert.equal(adminLastStatus, 429);

    const memberRes = await getJson(`${server.url}/rooms/${roomId}/revision`, memberToken);
    assert.equal(memberRes.status, 200, "a different agent's JWT has its own budget");
  });
});

test("a chunked commit body (no Content-Length) spends the bytes the server received, whitespace included", async () => {
  // Valid JSON whose trailing whitespace is most of the body.
  const padded = () => JSON.stringify(makeBatchCommit([randomLinkHash()])) + " ".repeat(20_000);
  const received = Buffer.byteLength(padded());
  await withServer({ rateLimits: { commitBytes: { limit: 2 * received - 1, windowMs: 60_000 } } }, async (server) => {
    const roomId = randomUUID();
    const token = await authenticateAgent(server.url, roomId, await createTestAgent());
    const chunked = (body: string) =>
      fetch(`${server.url}/rooms/${roomId}/commit`, {
        method: "POST",
        headers: { "content-type": "application/json", authorization: `Bearer ${token}` },
        body: new Blob([body]).stream(),
        duplex: "half",
      } as RequestInit);

    assert.equal((await chunked(padded())).status, 200);
    assert.equal((await chunked(padded())).status, 429, "two bodies of the received size pass the budget");
  });
});

test("commits spend a per-JWT budget of body bytes: a burst under it passes, the commit past it gets 429 with retryAfterSec and holds back the later ones, the window frees it", async (t) => {
  // Date only: the limiter's clock moves when the test says, the sockets keep real timers.
  t.mock.timers.enable({ apis: ["Date"], now: Date.now() });
  const commit = () => makeBatchCommit([randomLinkHash(), randomLinkHash()], [], 20_000);
  const bodyBytes = Buffer.byteLength(JSON.stringify(commit()));
  await withServer(
    { rateLimits: { commitBytes: { limit: 3 * bodyBytes + bodyBytes / 2, windowMs: 60_000 } } },
    async (server) => {
      const roomId = randomUUID();
      const token = await authenticateAgent(server.url, roomId, await createTestAgent());
      const url = `${server.url}/rooms/${roomId}/commit`;

      for (let i = 0; i < 3; i++) {
        assert.equal((await postJson(url, commit(), token)).status, 200, `commit ${i + 1} is under the budget`);
      }
      const small = () => makeBatchCommit([randomLinkHash()]);
      assert.equal((await postJson(url, small(), token)).status, 200, "a fourth, small commit passes: the budget counts bytes, not commits");

      t.mock.timers.tick(20_000);
      const refused = await fetch(url, {
        method: "POST",
        headers: { "content-type": "application/json", authorization: `Bearer ${token}` },
        body: JSON.stringify(commit()),
      });
      assert.equal(refused.status, 429);
      const body = (await refused.json()) as { error: string; retryAfterSec: number };
      assert.equal(body.retryAfterSec, 40, "the burst leaves the window 60 s after it began");
      assert.equal(refused.headers.get("retry-after"), "40");
      assert.equal((await postJson(url, small(), token)).status, 429, "a small commit does not pass ahead of the refused one");

      // The budget is the commit's alone: reads still pass.
      assert.equal((await getJson(`${server.url}/rooms/${roomId}/revision`, token)).status, 200);

      t.mock.timers.tick(40_000);
      assert.equal((await postJson(url, commit(), token)).status, 200, "the window has freed the burst's bytes");
    }
  );
});
