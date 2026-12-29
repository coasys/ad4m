/**
 * Pieces of the svc-sweep scenario (tests/svc-sweep.test.ts): a multi-user host that the scenario
 * can stop and start again over the same data folder, the size of a data folder, the sampler of
 * the whole run (RSS, threads, CPU every second, with a stop line for RSS) and the point file.
 *
 * The baseline harness (topology.ts, tenants.ts) is not changed; this file starts the same
 * multi-user host the same way (`startSharedProcess` in topology.ts) but keeps what the sweep
 * needs and the baseline throws away: the tenants' tokens, the host's data folder, its start
 * arguments.
 */

import { ChildProcess } from "node:child_process";
import { lstatSync, readdirSync, readFileSync, readlinkSync, rmSync, writeFileSync, mkdirSync } from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { Ad4mClient, type LanguageMetaInput } from "@coasys/ad4m";
import WebSocket from "ws";
import { baseUrl, pollUntil, executorDataPath, gracefulShutdown, spawnExecutor, startExecutor } from "../../utils/utils";
import { deregisterPorts, getFreePorts, registerPorts } from "../ports.js";
import { Tenant, TenantFactory } from "../tenants";
import { countOf } from "./tenants";
import { ADMIN_CREDENTIAL, sampleProcs, type ProcSample, type Topology } from "./topology";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const BOOTSTRAP_SEED = path.join(__dirname, "..", "..", "bootstrapSeed.json");
const PASSPHRASE = "passphrase";
/** The Holochain p2p link language (perspective-diff-sync), built by `bootstrap-languages/p-diff-sync`. */
const HC_LINK_BUNDLE = path.join(__dirname, "..", "..", "..", "..", "bootstrap-languages", "p-diff-sync", "build", "bundle.js");

/**
 * SVC_SWEEP_HOLOCHAIN=1: the host runs Holochain (with the local bootstrap and proxy services that
 * `startExecutor` starts) and the shared spaces use the Holochain link language. Off by default.
 */
export const HOLOCHAIN = process.env.SVC_SWEEP_HOLOCHAIN === "1";

/** A multi-user executor with its tenants, which the scenario can restart over its data folder. */
export interface SweepHost {
  tenants: Tenant[];
  port: number;
  /** The folder the executor keeps its data in (the shortened path the executor really uses). */
  dataPath: string;
  pid(): number;
  /** The link language template the shared spaces use: the Holochain one when `HOLOCHAIN`, else null (the local one). */
  linkLanguage: string | null;
  /** The environment that points another executor at the host's identity store (the host members' key logs). */
  identityEnv: Record<string, string>;
  /** Milliseconds from the start of `startSweepHost` until every tenant answered a call. */
  readyMs: number;
  /** Stops the host, starts it again over the same data folder; returns the timings. */
  restart(): Promise<RestartTiming>;
  /** Stops host, factory and clients, and removes the data folders of the run. */
  stop(): Promise<void>;
}

export interface RestartTiming {
  /** Process start until the RPC port listens. */
  listenMs: number;
  /** Process start until the operator's unlock succeeded. */
  unlockMs: number;
  /** Process start until tenant 0 listed its perspectives and queried the first one, with the token it had before the stop. */
  firstTenantMs: number;
  /** Process start until every tenant listed its perspectives, all at once. */
  allTenantsMs: number;
  /** How many tenants listed the perspectives they had; fewer than all is a failure. */
  tenantsAnswered: number;
  rssMibAfter: number;
  /** The first error a tenant met while it waited, if any (a tenant that is answered later is not a failure). */
  /** What the operator's own list holds after the restart (not the tenants'). */
  adminPerspectives: number;
  notAnswered: { tenant: number; perspectives: number; error: string }[];
  firstError: string | null;
  /** The last error a tenant met; set for a tenant that was never answered. */
  lastError: string | null;
}

/** How long a restarted host may take before a tenant counts as not answered; a bound, not a wait. */
const RESTART_DEADLINE_MS = Number(process.env.SVC_SWEEP_RESTART_DEADLINE_MS ?? 60_000);

const TEST_DIR = path.join(__dirname, "..", "..", "tst-tmp");
const runDataPath = (name: string, leaf: string) => path.join(TEST_DIR, "agents", name, leaf);

function hostArgs(dataPath: string, port: number): string[] {
  return [
    "run", "--app-data-path", dataPath, "--port", String(port),
    "--language-language-only", "false", "--run-dapp-server", "false",
    "--run-holochain", "false", "--admin-credential", ADMIN_CREDENTIAL,
  ];
}

/** Total bytes a folder holds: `apparent` is the sum of file sizes, `onDisk` the blocks they take. */
export function folderSize(dir: string): { apparent: number; onDisk: number; files: number } {
  const sum = { apparent: 0, onDisk: 0, files: 0 };
  const walk = (p: string) => {
    const st = lstatSync(p);
    if (st.isDirectory()) {
      for (const entry of readdirSync(p)) walk(path.join(p, entry));
    } else if (st.isFile()) {
      sum.apparent += st.size;
      sum.onDisk += st.blocks * 512;
      sum.files++;
    }
  };
  walk(dir);
  return sum;
}

/**
 * Starts one multi-user host (with Holochain when `HOLOCHAIN`) and mints `topology.tenants` tenants on it, `mintConcurrency`
 * at a time. `name` keeps the run's folders apart from another run's.
 */
export async function startSweepHost(topology: Topology, name: string, mintConcurrency: number): Promise<SweepHost> {
  const started = performance.now();
  const ports = await getFreePorts(3);
  registerPorts(ports);
  const factory = await TenantFactory.start(name);
  const clients: Ad4mClient[] = [];
  const logicalPath = runDataPath(name, "host");
  const dataPath = executorDataPath(logicalPath);
  let host: ChildProcess | null = null;
  let tenants: Tenant[] = [];
  let linkLanguage: string | null = null;
  let stopped = false;

  const stop = async () => {
    if (stopped) return;
    stopped = true;
    for (const client of clients) client.close();
    await factory.stop();
    await gracefulShutdown(host, "multi-user executor", 120_000);
    deregisterPorts(ports);
    rmSync(dataPath, { recursive: true, force: true });
    rmSync(`${dataPath}.seed.json`, { force: true });
    rmSync(path.dirname(logicalPath), { recursive: true, force: true });
    // The executors that minted the tenants (each stopped again right after) leave their folders.
    for (let i = 0; i < topology.tenants; i++) {
      const person = executorDataPath(path.join(TEST_DIR, "agents", `tenants-${factory.name}-${i}`));
      rmSync(person, { recursive: true, force: true });
      rmSync(path.join(TEST_DIR, "agents", `tenants-${factory.name}-${i}`), { force: true });
      rmSync(`${person}.seed.json`, { force: true });
    }
    rmSync(path.join(TEST_DIR, `identity-store-${name}`), { recursive: true, force: true });
    rmSync(path.join(TEST_DIR, `tenants-${name}-seed.json`), { force: true });
  };

  try {
    host = await startExecutor(
      logicalPath, BOOTSTRAP_SEED, ports[0], ports[1], ports[2],
      false, ADMIN_CREDENTIAL, undefined, undefined, undefined, false, undefined, undefined,
      HOLOCHAIN, true, factory.executorEnv(),
    );
    const admin = new Ad4mClient(baseUrl(ports[0]), ADMIN_CREDENTIAL);
    clients.push(admin);
    await admin.agent.generate(PASSPHRASE);
    if (HOLOCHAIN) {
      const meta: LanguageMetaInput = { name: "perspective-diff-sync", description: "", possibleTemplateParams: ["uid", "name", "description"] } as LanguageMetaInput;
      linkLanguage = (await admin.languages.publish(HC_LINK_BUNDLE, meta)).address;
    }
    await admin.runtime.setMultiUserEnabled(true);
    tenants = await factory.mintMany({ admin, port: ports[0] }, name, topology.tenants, mintConcurrency);
    await Promise.all(tenants.map((t) => admin.runtime.setUserFreeAccess(t.did, true)));
    await Promise.all(tenants.map((t) => t.client.agent.status()));
  } catch (e) {
    await stop();
    throw e;
  }
  const readyMs = performance.now() - started;

  const restart = async (): Promise<RestartTiming> => {
    for (const client of clients) client.close();
    for (const t of tenants) t.client.close();
    clients.length = 0;
    await gracefulShutdown(host, "multi-user executor", 120_000);
    const t0 = performance.now();
    host = await spawnExecutor(hostArgs(dataPath, ports[0]), ports[0], { env: factory.executorEnv() });
    const listenMs = performance.now() - t0;
    // A restarted executor is locked until the operator gives the passphrase.
    const admin = new Ad4mClient(baseUrl(ports[0]), ADMIN_CREDENTIAL);
    clients.push(admin);
    await pollUntil(async () => {
      await admin.agent.unlock(PASSPHRASE, false);
      return true;
    }, { timeoutMs: 300_000, intervalMs: 100, label: "unlock after restart" });
    const unlockMs = performance.now() - t0;
    // The tokens the tenants hold are the ones minted before the stop.
    const again = tenants.map((t) => new Ad4mClient(baseUrl(ports[0]), t.token));
    clients.push(...again);
    let answered = 0;
    let firstTenantMs = NaN;
    let firstError: string | null = null;
    let lastError: string | null = null;
    // The port listens before the executor answers calls: a tenant asks again every 100 ms until it is answered.
    const notAnswered: { tenant: number; perspectives: number; error: string }[] = [];
    await Promise.all(again.map(async (client, i) => {
      let listed = -1;
      for (;;) {
        try {
          const perspectives = await client.perspective.all();
          listed = perspectives.length;
          // The first query of the tenant's own data, not only the list of its perspectives.
          const held = countOf(await perspectives[0].querySparql("SELECT (COUNT(*) AS ?n) WHERE { ?s <svc-scale://has> ?o }"));
          if (held < 1) throw new Error(`${perspectives.length} perspectives, first holds ${held} links`);
          answered++;
          if (i === 0) firstTenantMs = performance.now() - t0;
          return;
        } catch (e) {
          firstError ??= (e as Error).message;
          lastError = (e as Error).message;
          if (performance.now() - t0 > RESTART_DEADLINE_MS) {
            const status = await client.agent.status().then((s) => `did ${s.did}, unlocked ${s.isUnlocked}, initialized ${s.isInitialized}`, (se) => `status failed: ${(se as Error).message}`);
            notAnswered.push({ tenant: i, perspectives: listed, error: `${(e as Error).message}; ${status}; token did ${tenants[i].did}` });
            return;
          }
          await new Promise((r) => setTimeout(r, 100));
        }
      }
    }));
    const adminPerspectives = (await admin.perspective.all()).length;
    return { adminPerspectives, notAnswered, firstError, lastError, listenMs, unlockMs, firstTenantMs, allTenantsMs: performance.now() - t0, tenantsAnswered: answered, rssMibAfter: sampleProcs([host.pid!]).rssMib };
  };

  return {
    get tenants() {
      return tenants;
    },
    port: ports[0],
    dataPath,
    pid: () => host!.pid!,
    linkLanguage,
    identityEnv: factory.executorEnv(),
    readyMs,
    restart,
    stop,
  };
}

/** Reads the host's /proc every second for the whole run; keeps the peak and the latest sample. */
export class RunSampler {
  private timer: NodeJS.Timeout | null = null;
  peak: ProcSample = { rssMib: 0, threads: 0, fds: 0, fdTable: 0, cpuTicks: 0 };
  last: ProcSample = { rssMib: 0, threads: 0, fds: 0, fdTable: 0, cpuTicks: 0 };

  /** `onStop` runs once, when a sample passes `stopMib`. */
  constructor(private readonly pid: () => number, private readonly stopMib: number, private readonly onStop: (rssMib: number) => void) {}

  start(): void {
    this.take();
    this.timer = setInterval(() => this.take(), 1000);
  }

  stop(): void {
    if (this.timer) clearInterval(this.timer);
    this.timer = null;
  }

  private take(): void {
    const s = sampleProcs([this.pid()]);
    this.last = s;
    this.peak = { ...s, rssMib: Math.max(this.peak.rssMib, s.rssMib), threads: Math.max(this.peak.threads, s.threads) };
    if (s.rssMib > this.stopMib && this.timer) {
      this.stop();
      this.onStop(s.rssMib);
    }
  }
}

/** Writes one point's numbers to `<dir>/<point>.json`; returns the path. */
export function writePoint(dir: string, point: string, body: unknown): string {
  mkdirSync(dir, { recursive: true });
  const file = path.join(dir, `${point}.json`);
  writeFileSync(file, JSON.stringify(body, null, 2) + "\n");
  return file;
}

/** CPU ticks (utime + stime) of every thread of a process, by thread id, with the thread's name. */
export function sampleThreads(pid: number): Map<number, { name: string; ticks: number }> {
  const threads = new Map<number, { name: string; ticks: number }>();
  for (const tid of readdirSync(`/proc/${pid}/task`)) {
    try {
      const stat = readFileSync(`/proc/${pid}/task/${tid}/stat`, "utf8");
      // The name sits in parentheses and may hold spaces; the fields after the last ")" are fixed.
      const close = stat.lastIndexOf(")");
      const fields = stat.slice(close + 2).split(" ");
      // Field 3 of stat is fields[0]; utime is field 14, stime field 15.
      threads.set(Number(tid), { name: stat.slice(stat.indexOf("(") + 1, close), ticks: Number(fields[11]) + Number(fields[12]) });
    } catch {
      // The thread ended between the listing and the read.
    }
  }
  return threads;
}

export interface ThreadGroup {
  name: string;
  threads: number;
  /** CPU of the group over the window, in percent of one core. */
  cpuPct: number;
  /** CPU of the busiest threads of the group, largest first (at most 6): a few threads or many? */
  top: number[];
}

/**
 * Samples the threads of `pid` every `intervalMs` for `seconds` and returns the CPU of each thread
 * name over the window, largest first. Threads that ended during the window count with what they used.
 */
export async function threadCpuWindow(pid: number, seconds: number, intervalMs: number, ticksPerSecond = 100): Promise<ThreadGroup[]> {
  const first = sampleThreads(pid);
  const ticks = new Map<number, number>();
  const names = new Map<number, string>();
  for (const [tid, t] of first) {
    ticks.set(tid, 0);
    names.set(tid, t.name);
  }
  let previous = first;
  const start = performance.now();
  while (performance.now() - start < seconds * 1000) {
    await new Promise((r) => setTimeout(r, intervalMs));
    const now = sampleThreads(pid);
    for (const [tid, t] of now) {
      const before = previous.get(tid)?.ticks ?? 0;
      ticks.set(tid, (ticks.get(tid) ?? 0) + t.ticks - before);
      names.set(tid, t.name);
    }
    previous = now;
  }
  const elapsed = (performance.now() - start) / 1000;
  const groups = new Map<string, ThreadGroup>();
  for (const [tid, n] of ticks) {
    const name = names.get(tid)!;
    const g = groups.get(name) ?? { name, threads: 0, cpuPct: 0, top: [] };
    const pct = (n / ticksPerSecond / elapsed) * 100;
    g.threads++;
    g.cpuPct += pct;
    g.top = [...g.top, pct].sort((a, b) => b - a).slice(0, 6);
    groups.set(name, g);
  }
  return [...groups.values()].sort((a, b) => b.cpuPct - a.cpuPct);
}

/**
 * How many TCP connections are established to a local port, read from /proc/net/tcp (the executor's
 * /proc/<pid>/fd is not readable: it is not dumpable). Counts the connections of every process, so
 * the port must be the executor's own.
 */
export function sampleEstablished(port: number): number {
  let n = 0;
  for (const file of ["/proc/net/tcp", "/proc/net/tcp6"]) {
    for (const line of readFileSync(file, "utf8").split("\n").slice(1)) {
      const cols = line.trim().split(/\s+/);
      // cols[1] is local address:port in hex, cols[3] the state; 01 is ESTABLISHED.
      if (cols.length > 3 && cols[3] === "01" && parseInt(cols[1].split(":")[1], 16) === port) n++;
    }
  }
  return n;
}

/** The wire names of the executor's event types (`Topic::as_str` in rust-executor/src/events.rs). */
const EVENT_TYPES = [
  "ai-session-changed", "agent-status-changed", "agent-updated", "apps-changed", "hosting-user-info-changed",
  "perspective-added", "perspective-removed", "perspective-updated", "sync-state-change", "link-added",
  "link-removed", "link-updated", "signal", "notification-triggered", "exception-occurred",
  "transcription-text", "model-status", "ai-endpoint-status", "ai-local-progress", "query-subscription-update",
  "auto-processor-event", "auto-processor-neighbourhood-state", "sfu-call-renegotiation-offer", "sfu-migrate",
  "sfu-data", "sfu-room-roster", "sfu-session-replaced", "flow-state-changed", "identity-fork", "config-changed",
  "link-ticket", "inbox-message", "tenant-usage-changed", "tenant-joined", "tenant-left", "host-policy-changed",
];

/**
 * Counts the events one socket receives over `seconds` when it watches every event type: events per
 * type, per second. The socket sees what its token may see, so the count is a lower bound of what the
 * executor publishes.
 */
export async function eventCensus(port: number, token: string, seconds: number): Promise<Record<string, number>> {
  const counts: Record<string, number> = {};
  const ws = new WebSocket(`ws://127.0.0.1:${port}/api/v1/ws?token=${encodeURIComponent(token)}`);
  let watching = false;
  ws.on("message", (data) => {
    const frame = JSON.parse(data.toString());
    if (typeof frame.type === "string") counts[frame.type] = (counts[frame.type] ?? 0) + 1;
    else watching = true;
  });
  await new Promise<void>((resolve, reject) => {
    ws.once("open", () => resolve());
    ws.once("error", reject);
  });
  ws.send(JSON.stringify({ id: "census", type: "events.watch", params: Object.fromEntries(EVENT_TYPES.map((t) => [t, null])) }));
  await pollUntil(async () => watching, { timeoutMs: 30_000, intervalMs: 50, label: "the events.watch reply" });
  for (const k of Object.keys(counts)) delete counts[k];
  await new Promise((r) => setTimeout(r, seconds * 1000));
  ws.close();
  return Object.fromEntries(Object.entries(counts).map(([k, n]) => [k, n / seconds]));
}

/**
 * How many established TCP connections this process holds to `port` (the client side), by the
 * socket inodes of its own /proc/self/fd. Tells which side still holds a connection after a close.
 */
export function sampleOwnConnections(port: number): number {
  const own = new Set<string>();
  for (const fd of readdirSync("/proc/self/fd")) {
    try {
      const m = /^socket:\[(\d+)\]$/.exec(readlinkSync(`/proc/self/fd/${fd}`));
      if (m) own.add(m[1]);
    } catch {
      // the fd closed while we listed
    }
  }
  let n = 0;
  for (const file of ["/proc/net/tcp", "/proc/net/tcp6"]) {
    for (const line of readFileSync(file, "utf8").split("\n").slice(1)) {
      const cols = line.trim().split(/\s+/);
      // cols[2] is remote address:port in hex, cols[3] the state, cols[9] the socket inode.
      if (cols.length > 9 && cols[3] === "01" && parseInt(cols[2].split(":")[1], 16) === port && own.has(cols[9])) n++;
    }
  }
  return n;
}

/**
 * Copies the memory files of process `pid` into `dir` as `<label>.rollup`, `<label>.status`,
 * `<label>.smaps` and `<label>.threads` (thread count by name). Memory diagnostic of the sweep.
 */
export function snapMemory(pid: number, dir: string, label: string): void {
  for (const [file, ext] of [["smaps_rollup", "rollup"], ["status", "status"], ["smaps", "smaps"]] as const) {
    // A host with Holochain refuses its smaps to its own user (EACCES); the status file stays readable.
    try {
      writeFileSync(path.join(dir, `${label}.${ext}`), readFileSync(`/proc/${pid}/${file}`));
    } catch (e) {
      if ((e as NodeJS.ErrnoException).code !== "EACCES") throw e;
      writeFileSync(path.join(dir, `${label}.${ext}`), "EACCES\n");
    }
  }
  const counts: Record<string, number> = {};
  for (const tid of readdirSync(`/proc/${pid}/task`)) {
    const comm = readFileSync(`/proc/${pid}/task/${tid}/comm`, "utf8").trim().replace(/\d+$/, "");
    counts[comm] = (counts[comm] ?? 0) + 1;
  }
  writeFileSync(path.join(dir, `${label}.threads`), JSON.stringify(counts));
}
