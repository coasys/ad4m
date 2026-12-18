/**
 * Large-room benchmark for the paged /render and /sync: bytes and time for
 * the whole room and for its largest and slowest page, with and without
 * compression, and the bytes the server stores per link, at BATCH links per
 * commit and at BULK_BATCH (a sync or a publish sends batches of about that
 * many).
 *
 *   pnpm run bench                 # 30 000 links, one link per commit
 *   LINKS=10000 BATCH=100 pnpm run bench
 *
 * With PERF_RESULTS_DIR set it also writes <dir>/link-server-bench.json for the nightly
 * history (scripts/perf/perf.mjs): each number below as `link_scale.bench.*`, params
 * {links, batch, encoding, page_bytes, page_items} (`server_bytes_per_link` without
 * encoding and page limits): the server's page limits (PAGE_BYTES, MAX_PAGE_ITEMS in
 * src/routes.ts), so other limits make another series. The nightly link-scale job runs it.
 *
 * Each commit is a batch as the language seals it: the brotli-compressed JSON
 * `{additions, removals}` of BATCH links of ~575 bytes (the mean size of a
 * team-room link), AES-256-GCM, in base64. One link per commit is a chat
 * room's worst case: a batch's overhead for each link. Requests go over
 * loopback HTTP, so times are the server's work plus local transfer, not a
 * WAN round trip.
 */
import { createCipheriv, createHash, randomBytes } from "node:crypto";
import { mkdirSync, writeFileSync } from "node:fs";
import { request } from "node:http";
import { join } from "node:path";
import { performance } from "node:perf_hooks";
import { brotliCompressSync, brotliDecompressSync, gunzipSync } from "node:zlib";
import { MAX_PAGE_ITEMS, PAGE_BYTES } from "../src/routes.js";
import { authenticateAgent, createTestAgent, startTestServer, type TestServerHandle } from "../tests/helpers.js";
import type { BatchCommit } from "../src/types.js";

/** The positive integer in environment variable `name`, or `fallback` when it is unset; exits on anything else. */
function positiveInteger(name: string, fallback: number): number {
  const raw = process.env[name];
  if (raw === undefined) return fallback;
  const value = Number(raw);
  if (raw.trim() === "" || !Number.isSafeInteger(value) || value < 1) {
    console.error(`${name} must be a positive integer, got "${raw}"`);
    process.exit(2);
  }
  return value;
}

const LINKS = positiveInteger("LINKS", 30_000);
/** Links per commit. */
const BATCH = positiveInteger("BATCH", 1);
/** Links per commit of a bulk send: the server bytes per link are also measured at this size. */
const BULK_BATCH = 1000;
/** Mean decrypted link size in the team room (DEFECTS PERF-48). */
const PLAINTEXT_BYTES = 575;

function plaintextLink(i: number) {
  const did = "did:key:z6Mk" + createHash("sha256").update(`agent-${i % 7}`).digest("base64url").slice(0, 44);
  const link = {
    author: did,
    timestamp: new Date(Date.UTC(2026, 9, 1) + i * 1000).toISOString(),
    proof: { signature: randomBytes(64).toString("hex"), key: `${did}#primary` },
    data: {
      source: `ad4m://self/space/${createHash("sha1").update(`s${i % 300}`).digest("hex")}`,
      predicate: "flux://has_message",
      target: `literal://string:message-${i}-`,
    },
  };
  const pad = PLAINTEXT_BYTES - JSON.stringify(link).length;
  link.data.target += "lorem-ipsum-dolor-sit-amet-".repeat(Math.ceil(pad / 27)).slice(0, Math.max(pad, 0));
  return link;
}

/** The commit of links `from` to `from + count - 1`, sealed as the language seals a batch. */
function sealedCommit(from: number, count: number, key: Buffer): BatchCommit {
  const additions = Array.from({ length: count }, (_, k) => plaintextLink(from + k));
  const nonce = randomBytes(12);
  const cipher = createCipheriv("aes-256-gcm", key, nonce);
  const compressed = brotliCompressSync(JSON.stringify({ additions, removals: [] }));
  const ct = Buffer.concat([cipher.update(compressed), cipher.final(), cipher.getAuthTag()]);
  return {
    batch: { ciphertext: ct.toString("base64"), nonce: nonce.toString("base64"), key_version: 1 },
    added: additions.map((_, k) => createHash("sha256").update(`link-${from + k}`).digest("hex")),
    removed: [],
  };
}

interface Measured {
  bytes: number;
  ms: number;
  body: Buffer;
  encoding: string;
}

function get(url: string, token: string, acceptEncoding?: string): Promise<Measured> {
  return new Promise((resolve, reject) => {
    const started = performance.now();
    const headers: Record<string, string> = { authorization: `Bearer ${token}` };
    if (acceptEncoding) headers["accept-encoding"] = acceptEncoding;
    const req = request(url, { headers }, (res) => {
      const chunks: Buffer[] = [];
      res.on("data", (c: Buffer) => chunks.push(c));
      res.on("end", () => {
        const body = Buffer.concat(chunks);
        if (res.statusCode !== 200) return reject(new Error(`${url}: ${res.statusCode} ${body}`));
        resolve({ bytes: body.length, ms: performance.now() - started, body, encoding: String(res.headers["content-encoding"] ?? "identity") });
      });
      res.on("error", reject);
    });
    req.on("error", reject);
    req.end();
  });
}

const mb = (n: number) => `${(n / 1e6).toFixed(2)} MB`;
const kb = (n: number) => `${(n / 1e3).toFixed(0)} kB`;
const ms = (n: number) => `${n.toFixed(0)} ms`;

async function seedRoom(server: TestServerHandle, batch: number): Promise<{ roomId: string; token: string }> {
  const roomId = "bench";
  const agent = await createTestAgent();
  const token = await authenticateAgent(server.url, roomId, agent);
  const key = randomBytes(32);
  const db = server.built.db;
  const seed = db.raw.transaction(() => {
    for (let from = 0; from < LINKS; from += batch) {
      db.commit(roomId, sealedCommit(from, Math.min(batch, LINKS - from), key), agent.did);
    }
  });
  seed();
  return { roomId, token };
}

/** The bytes of the server's database file per link, after a checkpoint, free pages left out. */
function serverBytesPerLink(server: TestServerHandle): number {
  const db = server.built.db.raw;
  db.pragma("wal_checkpoint(TRUNCATE)");
  const used = (db.pragma("page_count", { simple: true }) as number) - (db.pragma("freelist_count", { simple: true }) as number);
  return (used * (db.pragma("page_size", { simple: true }) as number)) / LINKS;
}

function decoded(res: Measured): Buffer {
  if (res.encoding === "gzip") return gunzipSync(res.body);
  if (res.encoding === "br") return brotliDecompressSync(res.body);
  return res.body;
}

/** Pages a route to its end: `path(next)` is the page's path and query, `next` null for the first. */
async function paged(server: TestServerHandle, token: string, path: (next: number | null) => string, acceptEncoding?: string) {
  let next: number | null = null;
  let pages = 0, maxBytes = 0, maxMs = 0, totalBytes = 0;
  const started = performance.now();
  do {
    const res = await get(`${server.url}${path(next)}`, token, acceptEncoding);
    next = (JSON.parse(decoded(res).toString("utf8")) as { next: number | null }).next;
    pages++;
    totalBytes += res.bytes;
    maxBytes = Math.max(maxBytes, res.bytes);
    maxMs = Math.max(maxMs, res.ms);
  } while (next !== null);
  return { pages, maxBytes, maxMs, totalBytes, totalMs: performance.now() - started };
}

async function main(): Promise<void> {
  // A high rate limit: the bench sends far more requests than a member would.
  const server = await startTestServer({
    rateLimits: { roomJwt: { limit: 100_000, windowMs: 60_000 } },
  });
  try {
    console.log(
      `room: ${LINKS} encrypted links of ${JSON.stringify(plaintextLink(0)).length} plaintext bytes, ${BATCH} per commit; ` +
      `pages of up to ${PAGE_BYTES} bytes or ${MAX_PAGE_ITEMS} items\n`,
    );
    const rows: string[][] = [];
    const metrics: { metric: string; value: number; unit: string; better: "lower"; params: Record<string, number | string> }[] = [];
    const { roomId, token } = await seedRoom(server, BATCH);
    const perLink = new Map([[BATCH, serverBytesPerLink(server)]]);
    if (BATCH !== BULK_BATCH) {
      const bulk = await startTestServer();
      try {
        await seedRoom(bulk, BULK_BATCH);
        perLink.set(BULK_BATCH, serverBytesPerLink(bulk));
      } finally {
        await bulk.close();
      }
    }
    for (const [batch, value] of perLink) {
      metrics.push({ metric: "link_scale.bench.server_bytes_per_link", value, unit: "bytes", better: "lower", params: { links: LINKS, batch } });
    }
    // The snapshot every render page of one pass reads.
    const upto = (JSON.parse(decoded(await get(`${server.url}/rooms/${roomId}/revision`, token)).toString("utf8")) as { sequence: number }).sequence;
    for (const accept of [undefined, "gzip", "br"]) {
      const pr = await paged(server, token, (next) => `/rooms/${roomId}/render?after=${next ?? 0}&upto=${upto}`, accept);
      const ps = await paged(server, token, (next) => `/rooms/${roomId}/sync?since=${next ?? 0}`, accept);
      rows.push([
        accept ?? "none",
        `${pr.pages}`, mb(pr.totalBytes), ms(pr.totalMs), kb(pr.maxBytes), ms(pr.maxMs),
        `${ps.pages}`, mb(ps.totalBytes), ms(ps.totalMs), kb(ps.maxBytes), ms(ps.maxMs),
      ]);
      // Other page limits are another workload: a series of their own.
      const params = { links: LINKS, batch: BATCH, encoding: accept ?? "none", page_bytes: PAGE_BYTES, page_items: MAX_PAGE_ITEMS };
      for (const [kind, p] of [["render", pr], ["sync", ps]] as const) {
        metrics.push(
          { metric: `link_scale.bench.${kind}.total_ms`, value: p.totalMs, unit: "ms", better: "lower", params },
          { metric: `link_scale.bench.${kind}.total_bytes`, value: p.totalBytes, unit: "bytes", better: "lower", params },
          { metric: `link_scale.bench.${kind}.max_page_ms`, value: p.maxMs, unit: "ms", better: "lower", params },
          { metric: `link_scale.bench.${kind}.max_page_bytes`, value: p.maxBytes, unit: "bytes", better: "lower", params },
        );
      }
    }
    const header = [
      "accept-encoding",
      "render pages", "render bytes", "render time", "max render page", "max render page time",
      "sync pages", "sync bytes", "sync time", "max sync page", "max sync page time",
    ];
    for (const [batch, value] of perLink) console.log(`server database at ${batch} links per commit: ${value.toFixed(0)} bytes per link`);
    console.log();
    console.log(`| ${header.join(" | ")} |`);
    console.log(`|${header.map(() => "---").join("|")}|`);
    for (const r of rows) console.log(`| ${r.join(" | ")} |`);
    const dir = process.env.PERF_RESULTS_DIR;
    if (dir) {
      mkdirSync(dir, { recursive: true });
      const file = join(dir, "link-server-bench.json");
      writeFileSync(file, JSON.stringify({ metrics }, null, 2) + "\n");
      console.log(`\nWrote ${file}`);
    }
  } finally {
    await server.close();
  }
}

await main();
