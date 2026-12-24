/**
 * Link-scale wind tunnel: how the server link language and the link server hold up as a room
 * grows, over a fast and a slow network. A link server this file starts, two executors in
 * multi-user mode (no Holochain), one user each (Alice and Bob). Under a shaped profile both
 * executors reach the server through the throttling proxy (helpers/throttle-proxy.ts), each
 * TCP connection shaped on its own.
 *
 * For each profile in LINK_SCALE_PROFILES (default loopback,wan) and each N in LINK_SCALE_COUNTS
 * (default 1000,5000,20000), on fresh executors:
 *
 *   1 publish   Alice writes N links to a private perspective and publishes it. Time until the
 *               link server holds all N (its database), in one commit or several.
 *   2 join      Bob joins. Time to Bob holding the room key, to his first query that finds a
 *               link, and to his holding all N; meanwhile Bob makes a small language call again
 *               and again (`otherAgents`), and its end-to-end time is `small_call_latency_ms`
 *               (calls started before a count that still found links missing; left out when
 *               there is none). A call that does not answer in time, or that fails after Bob
 *               holds all N, fails the case.
 *   3 commits   20 one-link commits, Alice and Bob in turn: time until the other side sees each.
 *   4 catch-up  Bob stops; Alice commits N/4 links and the server holds them; Bob starts again.
 *               Time from his executor ready to his holding every link.
 *
 * Then a breaking-point ramp per profile (LINK_SCALE_RAMP, default 2000,5000,10000,15000):
 * Alice adds ever larger diffs in one call, each to a room of its own that Bob has joined.
 * `max_received_diff_links` is the largest diff Bob holds whole within the deadline. The ramp
 * ends without failing only on a clean refusal: the server answers a commit with 4xx and none
 * with 5xx, the language makes at most `RAMP_MAX_ATTEMPTS` commits of the diff, and no commit is
 * left unanswered. A diff that does not arrive in time fails the step. The ramp expects an executor that commits a large
 * diff in batches; one that sends it in a single commit can fail the ramp on a large diff.
 *
 * Then, for each N in LINK_SCALE_LARGE (unset: none; the nightly job sets 100000), a large room
 * over loopback with three executors: Alice publishes N links; Bob and Carol join at the same
 * time, each until it holds all N; Bob restarts while Alice commits N/10 more and catches up
 * from his cursor, and Carol gets them live. Per member (params {links, profile, member}): time
 * to hold all links, Bob's catch-up from his executor's restart, each executor's peak resident
 * memory (VmHWM) and the bytes of its directory of the room's language. The case fails when a
 * link never arrives, an executor exits, or a language directory holds 1 MB or more: the
 * language keeps a cursor, never the room's links, so its storage does not grow with N.
 * 100000 is five times the largest default room and fifty times the ramp's first diff: large
 * enough that a store holding links (some 600 bytes each, 60 MB) or a render that does not page
 * shows, small enough for one executor to publish within the nightly job's time.
 *
 * The link server's request log counts every commit attempt; the executors log the language's
 * console at debug, where the key ring line is.
 *
 * Writes $PERF_RESULTS_DIR/link-scale.json (when set) for the nightly history, params
 * {links, profile}; `scripts/perf/check` judges the numbers (rules `link-scale` in
 * scripts/perf/thresholds.json). The test fails only on a functional error: a link that never
 * arrives, a key that is never granted, a commit retried without end, a ramp step that hangs,
 * and in the large room an executor that exits or a language directory of 1 MB or more.
 *
 * Needs the local test languages (`pnpm run prepare-test-local`) and the built link server
 * (link-server/dist); run it with `pnpm run test:link-scale`.
 */

import { ChildProcess } from "node:child_process";
import { readdirSync, readFileSync, rmSync, statSync } from "node:fs";
import { createRequire } from "node:module";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as chai from "chai";
import { Ad4mClient, Link, Perspective, PerspectiveProxy } from "@coasys/ad4m";
import { baseUrl, executorDataPath, gracefulShutdown, pollUntil, sleep, spawnExecutor, startExecutor } from "../utils/utils";
import { TenantFactory } from "../helpers/tenants";
import { deregisterPorts, getFreePorts, registerPorts } from "../helpers/ports.js";
import { parseCounts, parseStatus, percentile, writeResultsFile, type HistoryMetric } from "../helpers/agent-scale.js";
import { LOOPBACK, NET_PROFILES, parseProfiles, startThrottleProxy, type ThrottleProxy } from "../helpers/throttle-proxy.js";
import { startLinkServer, type LinkServerHandle } from "../utils/linkServer";
import { serverLinkLang, type LinkLangConfig } from "../utils/linkLangConfig";

/** The part of node:sqlite (Node 22.5+) used here: this package's @types/node predates it. */
interface SqliteDb {
  prepare(sql: string): { get(...params: unknown[]): unknown };
  close(): void;
}
const { DatabaseSync } = createRequire(import.meta.url)("node:sqlite") as {
  DatabaseSync: new (file: string, options: { readOnly: boolean }) => SqliteDb;
};

const expect = chai.expect;
const __dirname = path.dirname(fileURLToPath(import.meta.url));
const BOOTSTRAP_SEED = path.join(__dirname, "..", "bootstrapSeed.json");
const SERVER_LINK_HASH_PATH = path.join(__dirname, "..", "scripts", "server-link-language-hash");
const ADMIN_CREDENTIAL = "link-scale-admin";

const COUNTS = parseCounts(process.env.LINK_SCALE_COUNTS, "1000,5000,20000", "LINK_SCALE_COUNTS");
const PROFILES = parseProfiles(process.env.LINK_SCALE_PROFILES, "loopback,wan", "LINK_SCALE_PROFILES");
const RAMP = parseCounts(process.env.LINK_SCALE_RAMP, "2000,5000,10000,15000", "LINK_SCALE_RAMP");
/** The large rooms (LINK_SCALE_LARGE): none unless set. The nightly job sets 100000. */
const LARGE = process.env.LINK_SCALE_LARGE?.trim() ? parseCounts(process.env.LINK_SCALE_LARGE, "", "LINK_SCALE_LARGE") : [];
/**
 * The most bytes a member's language directory may hold, at any room size: the bundle (about
 * 160 kB) and a store of a cursor and the entries held for a key, never a link.
 */
const LANGUAGE_DIR_MAX_BYTES = 1_000_000;
const SMALL_COMMITS = 20;
/** At most 120 small calls a minute: the link server allows 300 room requests a minute per token. */
const SMALL_CALL_SPACING_MS = 500;
/** Links written per addLinks call while Alice fills her private perspective. */
const FILL_BATCH = 1000;
/** Commit attempts of one diff past which its failure is a retry loop, not a clean failure. */
const RAMP_MAX_ATTEMPTS = 3;
/**
 * The bytes of one link on the wire, an over-estimate, for the deadlines only: a wait gives up
 * after 2 minutes plus 4 times the transfer time of its links at the profile's slower rate.
 */
const WIRE_BYTES_PER_LINK = 1500;

/**
 * The language's console goes to the executor's log at debug (`console.log` is debug in
 * utils_extension.rs); the key ring line is the signal that a member holds the room key.
 */
/** The tenants of the nodes join through the identity-store of this factory (started by the suite). */
let tenants: TenantFactory | null = null;
const executorEnv = () => ({ ...EXECUTOR_ENV, ...tenants!.executorEnv() });
const EXECUTOR_ENV = { RUST_LOG: "rust_executor=info,warp::server=info,holochain=warn,rust_executor::js_core::utils_extension=debug" };
const KEY_RING_LINE = /E2E key ring acquired/;

const PRED = "link-scale://has";
const COUNT_QUERY = `SELECT (COUNT(*) AS ?n) WHERE { ?s <${PRED}> ?o }`;
/** Pads a link's target so its signed form is near the team room's mean link of 575 bytes. */
const PAD = "lorem-ipsum-dolor-sit-amet-".repeat(6);

const now = () => performance.now();

function signalTimeout(links: number, profile: string): number {
  const shaped = NET_PROFILES[profile];
  const rate = shaped ? Math.min(shaped.upBytesPerS, shaped.downBytesPerS) : 10_000_000;
  return 120_000 + Math.ceil(((4 * links * WIRE_BYTES_PER_LINK) / rate) * 1000);
}

function links(tag: string, from: number, count: number): Link[] {
  return Array.from({ length: count }, (_, k) => new Link({
    source: `link-scale://${tag}/item-${from + k}`,
    predicate: PRED,
    target: `literal://string:${tag}-${from + k}-${PAD}`,
  }));
}

/** The count a COUNT query returns, whatever shape the row has. */
function countOf(result: unknown): number {
  const row = Array.isArray(result) ? result[0] : result;
  const raw = row && typeof row === "object" ? Object.values(row as object)[0] : row;
  return Number(String(raw).replace(/^"?(-?\d+)"?.*$/s, "$1"));
}

/** Calls `onLine` with each whole line of a process's stdout and stderr. */
function eachLine(proc: ChildProcess, onLine: (line: string) => void): void {
  for (const stream of [proc.stdout, proc.stderr]) {
    let rest = "";
    stream?.on("data", (chunk: Buffer | string) => {
      const lines = (rest + chunk.toString()).split("\n");
      rest = lines.pop()!;
      for (const line of lines) onLine(line);
    });
  }
}

/** The time of the first line matching `pattern` after `watch` is called. */
class LineWatch {
  private watches: { pattern: RegExp; at: number | null }[] = [];

  follow(proc: ChildProcess): void {
    eachLine(proc, (line) => {
      for (const w of this.watches) if (w.at === null && w.pattern.test(line)) w.at = now();
    });
  }

  watch(pattern: RegExp): { at: number | null } {
    const w = { pattern, at: null as number | null };
    this.watches.push(w);
    return w;
  }
}

interface CommitAttempt {
  at: number;
  /** The room id of the commit URL: the language's UID template parameter. */
  room: string;
  /** The HTTP status, once the server answered; null while it has not. */
  status: number | null;
}

/** Every POST /rooms/<id>/commit the link server logged (Fastify's pino lines on stdout). */
class CommitLog {
  readonly attempts: CommitAttempt[] = [];
  private byReqId = new Map<string, CommitAttempt>();
  private sentinels = 0;
  private sentinel: { url: string; reqId: string | null; logged: boolean } | null = null;

  constructor(server: ChildProcess) {
    eachLine(server, (line) => {
      if (!line.startsWith("{")) return;
      let entry: { msg?: string; reqId?: string; req?: { method?: string; url?: string }; res?: { statusCode?: number } };
      try {
        entry = JSON.parse(line);
      } catch {
        return;
      }
      if (!entry.reqId) return;
      const s = this.sentinel;
      if (s && entry.msg === "incoming request" && entry.req?.url === s.url) s.reqId = entry.reqId;
      else if (s && entry.msg === "request completed" && entry.reqId === s.reqId) s.logged = true;
      const room = entry.req?.method === "POST" ? /^\/rooms\/([^/]+)\/commit/.exec(entry.req.url ?? "")?.[1] : undefined;
      if (entry.msg === "incoming request" && room) {
        const attempt = { at: now(), room, status: null };
        this.attempts.push(attempt);
        this.byReqId.set(entry.reqId, attempt);
      } else if (entry.msg === "request completed" && entry.res?.statusCode !== undefined) {
        const attempt = this.byReqId.get(entry.reqId);
        if (attempt) attempt.status = entry.res.statusCode;
      }
    });
  }

  /**
   * Resolves once the server has logged its answer to a request sent now. Its stdout keeps
   * order, so every answer it logged before (a commit's status) has been read too.
   */
  async readUpToNow(serverUrl: string): Promise<void> {
    const s = { url: `/health?sentinel=${++this.sentinels}`, reqId: null, logged: false };
    this.sentinel = s;
    const res = await fetch(serverUrl + s.url);
    expect(res.status, "the link server answers the sentinel request").to.equal(200);
    await pollUntil(() => s.logged, { timeoutMs: 30_000, intervalMs: 20, label: "the link server logs the sentinel request" });
  }

  /** The commits to `room` made at or after `t`. */
  since(t: number, room: string): CommitAttempt[] {
    return this.attempts.filter((a) => a.at >= t && a.room === room);
  }
}

/** One executor in multi-user mode with one signed-in user. */
interface Node {
  name: string;
  port: number;
  ports: number[];
  dataPath: string;
  executor: ChildProcess;
  token: string;
  user: Ad4mClient;
  lines: LineWatch;
  clients: Ad4mClient[];
}

/** What `stopNode` releases: the ports, data, clients and process of a node, from its first step on. */
type Started = Pick<Node, "name" | "ports" | "dataPath" | "clients"> & { executor: ChildProcess | null };

/**
 * Every node not stopped yet. The suite's afterEach stops them: a failed setup, a failed case
 * and a case past its timeout (which Mocha does not cancel) all release their executors there.
 */
const running = new Set<Started>();

async function startNode(name: string): Promise<Node> {
  const ports = await getFreePorts(3);
  registerPorts(ports);
  const [port, hcAdmin, hcApp] = ports;
  const dataPath = path.join(__dirname, "..", "tst-tmp", "agents", `link-scale-${name}`);
  const started: Started = { name, ports, dataPath, executor: null, clients: [] };
  running.add(started);
  const executor = await startExecutor(
    dataPath, BOOTSTRAP_SEED, port, hcAdmin, hcApp,
    false, ADMIN_CREDENTIAL, undefined, undefined, undefined, false, undefined, undefined,
    false, // runHolochain
    true, // sharedStores: Bob finds the language and the neighbourhood Alice published
    executorEnv(),
  );
  started.executor = executor;
  if (!running.has(started)) {
    // The cleanup ran while the executor started, so it had no executor to stop.
    await gracefulShutdown(executor, `link-scale ${name}`, 60_000);
    throw new Error(`link-scale ${name}: stopped during its start`);
  }
  const lines = new LineWatch();
  lines.follow(executor);
  const admin = new Ad4mClient(baseUrl(port), ADMIN_CREDENTIAL);
  started.clients.push(admin);
  await admin.agent.generate("passphrase");
  await admin.runtime.setMultiUserEnabled(true);
  const tenant = await tenants!.mint({ admin, port }, name);
  await admin.runtime.setUserFreeAccess(tenant.did, true);
  const { token, client: user } = tenant;
  started.clients.push(user);
  return Object.assign(started, { port, executor, token, user, lines });
}

/**
 * Stop the node's executor and start it again on the same data; the user signs in again.
 * Returns the time the new executor reported ready.
 */
async function restartNode(node: Node, stop: () => Promise<void> = async () => {}): Promise<number> {
  for (const client of node.clients.splice(0)) client.close();
  await gracefulShutdown(node.executor, `link-scale ${node.name}`, 60_000);
  await stop();
  // The same arguments, without the init that would wipe the data.
  node.executor = await spawnExecutor(node.executor.spawnargs.slice(1), node.port, { env: executorEnv() });
  const readyAt = now();
  if (!running.has(node)) {
    // The cleanup ran while the new executor started, so it stopped the old one only.
    await gracefulShutdown(node.executor, `link-scale ${node.name}`, 60_000);
    throw new Error(`link-scale ${node.name}: stopped during its restart`);
  }
  node.lines = new LineWatch();
  node.lines.follow(node.executor);
  const admin = new Ad4mClient(baseUrl(node.port), ADMIN_CREDENTIAL);
  await admin.agent.unlock("passphrase", true);
  node.user = new Ad4mClient(baseUrl(node.port), node.token);
  node.clients.push(admin, node.user);
  return readyAt;
}

async function stopNode(node: Started): Promise<void> {
  if (!running.delete(node)) return;
  for (const client of node.clients) client.close();
  await gracefulShutdown(node.executor, `link-scale ${node.name}`, 60_000);
  deregisterPorts(node.ports);
  rmSync(executorDataPath(node.dataPath), { recursive: true, force: true });
  rmSync(node.dataPath, { recursive: true, force: true });
}

async function count(perspective: PerspectiveProxy): Promise<number> {
  return countOf(await perspective.querySparql(COUNT_QUERY));
}

/** Alice's private perspective of `n` links, published as a neighbourhood with a room (and a link language) of its own. */
async function publishRoom(alice: Node, config: LinkLangConfig, name: string, n: number): Promise<{ perspective: PerspectiveProxy; url: string; roomId: string; languageAddress: string }> {
  const perspective = await alice.user.perspective.add(name);
  for (let from = 0; from < n; from += FILL_BATCH) {
    await perspective.addLinks(links("alice", from, Math.min(FILL_BATCH, n - from)));
  }
  const templateParams = config.buildTemplateParams(name);
  const language = await alice.user.languages.applyTemplateAndPublish(config.languageHash, templateParams);
  const url = await alice.user.neighbourhood.publishFromPerspective(perspective.uuid, language.address, new Perspective([]));
  return { perspective, url, roomId: JSON.parse(templateParams).UID, languageAddress: language.address };
}

/** The peak resident memory (VmHWM, MiB) of the node's executor process since it started. */
function peakRssMib(node: Node): number {
  return parseStatus(readFileSync(`/proc/${node.executor.pid}/status`, "utf8")).peakRssMib;
}

/** The bytes of every file under `dir`. */
/**
 * The bytes of the files under `dir`, without SQLite's write-ahead log and shared-memory files
 * (`-wal`, `-shm`): the log holds recent writes, not the store, and SQLite bounds it at its
 * checkpoint (about 4 MB), however many links the room holds.
 */
function dirBytes(dir: string): number {
  let bytes = 0;
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    const file = path.join(dir, entry.name);
    if (entry.isDirectory()) bytes += dirBytes(file);
    else if (!entry.name.endsWith("-wal") && !entry.name.endsWith("-shm")) bytes += statSync(file).size;
  }
  return bytes;
}

/**
 * The node's directory of the language: its bundle, its settings and its key-value store
 * (`language-kv.sqlite`, rust-executor/src/js_core/language_kv.rs), the language's own storage
 * (`language_storage_directory` in rust-executor/src/utils.rs). Missing is an error: the
 * language is not installed there.
 */
function languageDirBytes(node: Node, languageAddress: string): number {
  return dirBytes(path.join(executorDataPath(node.dataPath), "ad4m", "languages", languageAddress));
}

/** True while the node's executor process has not exited. */
const alive = (node: Node): boolean => node.executor.exitCode === null && node.executor.signalCode === null;

describe("Link scale: the server link language over a growing room", function () {
  const metrics: HistoryMetric[] = [];
  let server: LinkServerHandle | null = null;
  let commits: CommitLog;
  let serverDb: SqliteDb | null = null;
  const proxies = new Map<string, ThrottleProxy>();
  let languageHash = "";

  /** The links the link server holds in the room: its active set, read from its database. */
  const serverLinks = (roomId: string): number =>
    (serverDb!.prepare("SELECT COUNT(*) AS n FROM links WHERE room_id = ?").get(roomId) as { n: number }).n;

  /**
   * Resolves once the server holds `n` links in the room, however many commits carry them; the
   * error lists the commits made since `t`.
   */
  const serverHolds = (t: number, roomId: string, n: number, timeoutMs: number, label: string): Promise<void> =>
    pollUntil(() => serverLinks(roomId) === n, { timeoutMs, intervalMs: 100, label }).catch((err) => {
      const statuses = commits.since(t, roomId).map((a) => a.status ?? "no answer");
      throw new Error(`${err.message}; the server holds ${serverLinks(roomId)}; commit attempts since: ${statuses.length === 0 ? "none" : statuses.join(", ")}`);
    });

  /** The language config whose SERVER_URL is the profile's way to the server. */
  const configFor = (profile: string): LinkLangConfig =>
    serverLinkLang(languageHash, profile === LOOPBACK ? server!.url : proxies.get(profile)!.url);

  before(async () => {
    languageHash = readFileSync(SERVER_LINK_HASH_PATH, "utf8").trim();
    expect(languageHash, `${SERVER_LINK_HASH_PATH}: run pnpm run prepare-test-local`).to.not.equal("");
    tenants = await TenantFactory.start("link-scale");
    server = await startLinkServer();
    commits = new CommitLog(server.process);
    serverDb = new DatabaseSync(path.join(server.dataDir, "data.sqlite"), { readOnly: true });
    for (const profile of PROFILES) {
      if (profile !== LOOPBACK) proxies.set(profile, await startThrottleProxy({ host: "127.0.0.1", port: server.port }, NET_PROFILES[profile]));
    }
  });

  afterEach(async () => {
    for (const node of [...running]) await stopNode(node);
  });

  after(async () => {
    for (const node of [...running]) await stopNode(node);
    for (const proxy of proxies.values()) await proxy.close();
    serverDb?.close();
    await server?.kill();
    await tenants?.stop();
    // Print and write what was measured, also when a case failed half way.
    if (metrics.length === 0) return;
    console.log("\nLink scale:");
    for (const m of metrics) console.log(`  ${m.metric} ${JSON.stringify(m.params)}: ${Math.round(m.value * 10) / 10} ${m.unit}`);
    if (process.env.PERF_RESULTS_DIR) console.log(`Wrote ${writeResultsFile(process.env.PERF_RESULTS_DIR, "link-scale.json", metrics)}`);
  });

  for (const profile of PROFILES) {
    for (const n of COUNTS) {
      it(`syncs a room of ${n} links over ${profile}`, async function () {
        const timeoutMs = signalTimeout(n, profile);
        this.timeout(12 * timeoutMs);
        const params = { links: n, profile };
        const put = (metric: string, value: number, unit: string, better: "lower" | "higher" = "lower") =>
          metrics.push({ metric: `link_scale.${metric}`, value, unit, better, params });
        const putCalls = (metric: string, ms: number[]) => {
          put(`${metric}.p50`, percentile(ms, 50), "ms");
          put(`${metric}.p95`, percentile(ms, 95), "ms");
        };
        const caseStart = now();
        const alice = await startNode(`alice-${profile}-${n}`);
        const bob = await startNode(`bob-${profile}-${n}`);

        // 1. Alice publishes a room holding n links: the server holds all of them, in one
        // commit or several.
        const publishStart = now();
        const room = await publishRoom(alice, configFor(profile), `link-scale ${profile} ${n}`, n);
        await serverHolds(publishStart, room.roomId, n, timeoutMs, `the server holds Alice's ${n} links`);
        put("publish.accepted_ms", now() - publishStart, "ms");

        // 2. Bob joins.
        const key = bob.lines.watch(KEY_RING_LINE);
        const joinStart = now();
        const joined = await bob.user.neighbourhood.joinFromUrl(room.url);
        const bobRoom = (await bob.user.perspective.byUUID(joined.uuid))!;
        expect(bobRoom, "Bob has the joined perspective").to.not.equal(null);
        const neighbourhood = bobRoom.getNeighbourhoodProxy();
        let firstSeen = NaN;
        let allSeen = NaN;
        /** When the last count that found fewer than n links was asked: Bob was still missing links then. */
        let lastShortAt = NaN;
        const smallCalls: { start: number; ms: number }[] = [];
        let stopCalls = false;
        let lastCallError = "none";
        // A small language call, again and again, until Bob holds every link: its time is the
        // whole call (RPC, the language's queue behind the render, GET /peers). Each is a GET
        // /peers on Bob's token, so they start SMALL_CALL_SPACING_MS apart: back to back they use
        // up the server's per-token limit and Bob's own key fetch gets a 429. Each call has a time
        // bound from its start. Once Bob holds every link the call still in flight is awaited: it
        // started during the render and is the one most likely to wait behind it.
        const calls = (async () => {
          while (!stopCalls) {
            const t0 = now();
            let bound: NodeJS.Timeout | undefined;
            const late = new Error(`a small call did not answer in ${timeoutMs} ms`);
            try {
              await Promise.race([
                neighbourhood.otherAgents(),
                new Promise<never>((_, reject) => {
                  bound = setTimeout(() => reject(late), timeoutMs);
                }),
              ]);
              smallCalls.push({ start: t0, ms: now() - t0 });
            } catch (err) {
              // A call past its bound always fails the case. Once the language answered a
              // call it is installed, so any failed call does.
              if (err === late || smallCalls.length > 0) throw err;
              // Before, the link language may not be installed yet: its init() emits the
              // links it renders, so Bob can hold every link before the executor installs it.
              lastCallError = String(err);
            } finally {
              clearTimeout(bound);
            }
            await sleep(Math.max(0, SMALL_CALL_SPACING_MS - (now() - t0)));
          }
        })();
        // The case can fail before it awaits the calls; their failure then is not a second one.
        calls.catch(() => {});
        try {
          await pollUntil(async () => {
            const askedAt = now();
            const seen = await count(bobRoom);
            if (seen > 0 && Number.isNaN(firstSeen)) firstSeen = now();
            if (seen < n) lastShortAt = askedAt;
            return seen === n;
          }, { timeoutMs, intervalMs: 100, label: `Bob holds all ${n} links` });
          allSeen = now();
          // A small room can be whole before the language answers its first call.
          await Promise.race([
            calls,
            pollUntil(() => smallCalls.length > 0, { timeoutMs, intervalMs: 100, label: "Bob's language answers a small call" }).catch((err) => {
              throw new Error(`${err.message}; last error: ${lastCallError}`);
            }),
          ]);
          stopCalls = true;
          await calls;
        } finally {
          stopCalls = true;
        }
        expect(key.at, "Bob holds the room key").to.not.equal(null);
        put("join.key_ms", key.at! - joinStart, "ms");
        put("join.first_query_ms", firstSeen - joinStart, "ms");
        put("join.all_links_ms", allSeen - joinStart, "ms");
        // Only a call started before a count that found links missing certainly ran during the render.
        const duringRender = smallCalls.filter((c) => c.start < lastShortAt).map((c) => c.ms);
        if (duringRender.length > 0) putCalls("join.small_call_latency_ms", duringRender);

        // 3. Small commits, Alice and Bob in turn, each seen by the other.
        const seenAt = new Map<string, number>();
        for (const p of [room.perspective, bobRoom]) {
          p.on("link-added", ({ link }) => {
            if (!seenAt.has(`${p.uuid} ${link.data.target}`)) seenAt.set(`${p.uuid} ${link.data.target}`, now());
          });
        }
        // The listeners are registered on the executors before the first write.
        await Promise.all([alice.user.perspective.all(), bob.user.perspective.all()]);
        const latencies: number[] = [];
        for (let i = 0; i < SMALL_COMMITS; i++) {
          const [writer, reader] = i % 2 === 0 ? [room.perspective, bobRoom] : [bobRoom, room.perspective];
          const [link] = links(`small-${i}`, 0, 1);
          const sentAt = now();
          await writer.add(link);
          const seenKey = `${reader.uuid} ${link.target}`;
          await pollUntil(() => seenAt.has(seenKey), { timeoutMs: signalTimeout(1, profile), intervalMs: 20, label: `small commit ${i} reaches the other side` });
          latencies.push(seenAt.get(seenKey)! - sentAt);
        }
        putCalls("commit.latency_ms", latencies);

        // 4. Bob offline while Alice commits n/4 links; time for Bob to catch up after his start.
        const diff = Math.ceil(n / 4);
        const total = n + SMALL_COMMITS + diff;
        const readyAt = await restartNode(bob, async () => {
          const diffAt = now();
          await room.perspective.addLinks(links("offline", 0, diff));
          await serverHolds(diffAt, room.roomId, total, signalTimeout(diff, profile), `the server holds Alice's ${diff}-link diff`);
        });
        let catchUpRoom: PerspectiveProxy | null = null;
        await pollUntil(async () => {
          catchUpRoom ??= await bob.user.perspective.byUUID(joined.uuid);
          if (catchUpRoom === null) return false;
          return (await count(catchUpRoom)) >= total;
        }, { timeoutMs: signalTimeout(diff, profile), intervalMs: 100, label: `Bob holds all ${total} links after his restart` });
        put("catchup.all_links_ms", now() - readyAt, "ms");
        expect(await count(catchUpRoom!), "Bob's links of the room after the catch-up").to.equal(total);

        // Every commit the server saw in this case: duplicates and retries show here.
        put("server.commit_attempts", commits.since(caseStart, room.roomId).length, "count");
      });
    }
  }

  for (const n of LARGE) {
    it(`holds a large room of ${n} links over loopback`, async function () {
      const timeoutMs = signalTimeout(n, LOOPBACK);
      this.timeout(8 * timeoutMs);
      const put = (metric: string, member: string, value: number, unit: string) =>
        metrics.push({ metric: `link_scale.large.${metric}`, value, unit, better: "lower", params: { links: n, profile: LOOPBACK, member } });
      const alice = await startNode(`alice-large-${n}`);
      const bob = await startNode(`bob-large-${n}`);
      const carol = await startNode(`carol-large-${n}`);

      // 1. Alice publishes the room.
      const publishStart = now();
      const room = await publishRoom(alice, configFor(LOOPBACK), `link-scale large ${n}`, n);
      await serverHolds(publishStart, room.roomId, n, timeoutMs, `the server holds Alice's ${n} links`);
      put("publish.accepted_ms", "alice", now() - publishStart, "ms");

      // 2. Bob and Carol join at the same time; each until it holds all n.
      const join = async (node: Node, member: string): Promise<string> => {
        const start = now();
        const joined = await node.user.neighbourhood.joinFromUrl(room.url);
        const perspective = (await node.user.perspective.byUUID(joined.uuid))!;
        expect(perspective, `${node.name} has the joined perspective`).to.not.equal(null);
        await pollUntil(async () => (await count(perspective)) === n, { timeoutMs, intervalMs: 100, label: `${node.name} holds all ${n} links` });
        put("join.all_links_ms", member, now() - start, "ms");
        return joined.uuid;
      };
      const [bobUuid, carolUuid] = await Promise.all([join(bob, "bob"), join(carol, "carol")]);

      // 3. Bob restarts while Alice commits a tenth of n more; he catches up from his cursor.
      const diff = Math.ceil(n / 10);
      const total = n + diff;
      const bobPeakBefore = peakRssMib(bob);
      const readyAt = await restartNode(bob, async () => {
        const diffAt = now();
        await room.perspective.addLinks(links("offline", 0, diff));
        await serverHolds(diffAt, room.roomId, total, signalTimeout(diff, LOOPBACK), `the server holds Alice's ${diff}-link diff`);
      });
      let bobRoom: PerspectiveProxy | null = null;
      await pollUntil(async () => {
        bobRoom ??= await bob.user.perspective.byUUID(bobUuid);
        return bobRoom !== null && (await count(bobRoom)) >= total;
      }, { timeoutMs: signalTimeout(diff, LOOPBACK), intervalMs: 100, label: `Bob holds all ${total} links after his restart` });
      put("catchup.all_links_ms", "bob", now() - readyAt, "ms");
      expect(await count(bobRoom!), "Bob's links of the room after the catch-up").to.equal(total);
      // Carol stayed online: the diff reaches her live.
      const carolRoom = (await carol.user.perspective.byUUID(carolUuid))!;
      await pollUntil(async () => (await count(carolRoom)) === total, { timeoutMs: signalTimeout(diff, LOOPBACK), intervalMs: 100, label: `Carol holds all ${total} links` });

      // 4. What each executor needed: its peak memory, and its language directory on disk.
      const peaks = { alice: peakRssMib(alice), bob: Math.max(bobPeakBefore, peakRssMib(bob)), carol: peakRssMib(carol) };
      for (const [member, node] of [["alice", alice], ["bob", bob], ["carol", carol]] as const) {
        expect(alive(node), `${member}'s executor is still running`).to.equal(true);
        put("peak_rss_mib", member, peaks[member], "MiB");
        const bytes = languageDirBytes(node, room.languageAddress);
        put("language_dir_bytes", member, bytes, "bytes");
        expect(bytes, `${member}'s language directory holds no links`).to.be.below(LANGUAGE_DIR_MAX_BYTES);
      }
    });
  }

  for (const profile of PROFILES) {
    it(`finds the largest diff Bob receives over ${profile}`, async function () {
      this.timeout(RAMP.reduce((sum, s) => sum + 2 * signalTimeout(s, profile), 10 * 60_000));
      const alice = await startNode(`alice-ramp-${profile}`);
      const bob = await startNode(`bob-ramp-${profile}`);
      let largest = 0;
      let failure: string | null = null;
      for (const size of RAMP) {
        // A room per size, so a retry of a refused commit never counts for the next size.
        const key = alice.lines.watch(KEY_RING_LINE);
        const room = await publishRoom(alice, configFor(profile), `link-scale ramp ${profile} ${size}`, 0);
        await pollUntil(() => key.at !== null, { timeoutMs: signalTimeout(0, profile), intervalMs: 100, label: "Alice mints the room key" });
        const joined = await bob.user.neighbourhood.joinFromUrl(room.url);
        const bobRoom = (await bob.user.perspective.byUUID(joined.uuid))!;
        expect(bobRoom, "Bob has the joined perspective").to.not.equal(null);
        const start = now();
        await room.perspective.addLinks(links(`ramp-${size}`, 0, size));
        const attempts = () => commits.since(start, room.roomId);
        const refusals = () => attempts().filter((a) => a.status !== null && a.status >= 400);
        // Bob holds the whole diff, or the language is in a retry loop of refused commits.
        let held = 0;
        const timedOut = await pollUntil(async () => {
          held = await count(bobRoom);
          return held === size || refusals().length > RAMP_MAX_ATTEMPTS;
        }, { timeoutMs: signalTimeout(size, profile), intervalMs: 100, label: `Bob holds the ${size}-link diff` }).then(() => null, (err: Error) => err.message);
        // Removing the room ends the language's retries of it. The verdict reads the attempts
        // after it and after the server's log of a later request, so it counts a retry that
        // started during the removal and every answer the server logged.
        await alice.user.perspective.remove(room.perspective.uuid);
        await bob.user.perspective.remove(bobRoom.uuid);
        await commits.readUpToNow(server!.url);
        const made = attempts();
        const refused = refusals().length;
        const statuses = made.map((a) => a.status ?? "no answer").join(", ") || "none";
        console.log(`link-scale ramp ${profile}: ${size} links, Bob holds ${held}, commit attempts: ${statuses}`);
        if (held === size) {
          largest = size;
          continue;
        }
        // The ramp ends without failing only where the server refused the diff and the language
        // gave up cleanly: a 4xx refusal, at most RAMP_MAX_ATTEMPTS commits, each answered and
        // none with a server error (5xx). A diff that just does not arrive in time fails the step.
        const clean = refused > 0 && made.length <= RAMP_MAX_ATTEMPTS && made.every((a) => a.status !== null && a.status < 500);
        if (!clean) failure = `the ${size}-link diff: Bob holds ${held}; commit attempts: ${statuses}${timedOut ? `; ${timedOut}` : ""}`;
        break;
      }
      // The history gets the number also when a step failed: the steps below it were held.
      metrics.push({ metric: "link_scale.max_received_diff_links", value: largest, unit: "links", better: "higher", params: { profile } });
      expect(failure, "each ramp step is held by Bob or cleanly refused by the server").to.equal(null);
      expect(largest, "Bob holds the smallest ramp step").to.be.greaterThan(0);
    });
  }
});
