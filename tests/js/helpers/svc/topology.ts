/**
 * The topology of a svc-scale run (tests/svc-scale.test.ts): what the topology file says, and the
 * processes it starts. Only `topology: "single"` is built: one native executor holds the tenants
 * (`shared-process`: one multi-user executor with N users) or each tenant has an executor of its
 * own (`process-per-tenant`: N processes, each with its own data folder). `one-node` and
 * `multi-node` need the tenant unit, the node agent, the directory and the gateway, which later
 * workstreams build; `startTopology` refuses them with a clear error instead of faking them.
 *
 * `/proc` sampling (`ProcSampler`) is here too, as the numbers of the run are the processes of
 * the topology.
 */

import { ChildProcess } from "node:child_process";
import { readdirSync, readFileSync, writeFileSync, mkdirSync } from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { Ad4mClient } from "@coasys/ad4m";
import { baseUrl, gracefulShutdown, startExecutor } from "../../utils/utils";
import { deregisterPorts, getFreePorts, registerPorts } from "../ports.js";
import { parseCpuTicks, parseStatus } from "../agent-scale.js";
import { TenantFactory } from "../tenants";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const BOOTSTRAP_SEED = path.join(__dirname, "..", "..", "bootstrapSeed.json");
const PASSPHRASE = "passphrase";
export const ADMIN_CREDENTIAL = "svc-scale-admin";
/** How many executors start at once while the tenants come up. */
const START_CONCURRENCY = 4;

export type TopologyKind = "single" | "one-node" | "multi-node";
export type Isolation = "process-per-tenant" | "shared-process";

/** The topology file (plan section 7.2, W0). */
export interface Topology {
  topology: TopologyKind;
  gateways: number;
  nodes: number;
  nodeMemoryMb: number;
  tenants: number;
  activeShare: number;
  perspectivesPerTenant: number;
  holochain: boolean;
  isolation: Isolation;
  sharedSpaces: { spaces: number; membersEach: number };
  durationSecs: number;
}

export const DEFAULT_TOPOLOGY: Topology = {
  topology: "single",
  gateways: 1,
  nodes: 1,
  nodeMemoryMb: 16384,
  tenants: 10,
  activeShare: 0.1,
  perspectivesPerTenant: 5,
  holochain: false,
  isolation: "process-per-tenant",
  sharedSpaces: { spaces: 0, membersEach: 0 },
  durationSecs: 30,
};

const KINDS: readonly TopologyKind[] = ["single", "one-node", "multi-node"];
const ISOLATIONS: readonly Isolation[] = ["process-per-tenant", "shared-process"];

/** What a topology kind needs that does not exist yet; named in the error `startTopology` throws. */
const NOT_BUILT: Record<Exclude<TopologyKind, "single">, string> = {
  "one-node": "a node agent, a tenant directory and a gateway (workstreams W1, W4, W5, W6)",
  "multi-node": "several node agents, a tenant directory, a gateway and tenant moves (workstreams W1, W4 to W7)",
};

function num(raw: Record<string, unknown>, key: string, min: number, integer: boolean, max = Infinity): number {
  const value = raw[key];
  if (typeof value !== "number" || !Number.isFinite(value) || (integer && !Number.isInteger(value)) || value < min || value > max) {
    throw new Error(`topology.${key}: ${JSON.stringify(value)} is not ${integer ? "an integer" : "a number"} in [${min}, ${max}]`);
  }
  return value;
}

/**
 * The topology of a JSON text. A key the file leaves out takes the default; an unknown key, a
 * wrong type or a value out of range throws, so a typo never runs a different topology.
 */
export function parseTopology(text: string): Topology {
  let raw: unknown;
  try {
    raw = JSON.parse(text);
  } catch (e) {
    throw new Error(`topology file is not JSON: ${(e as Error).message}`);
  }
  if (typeof raw !== "object" || raw === null || Array.isArray(raw)) throw new Error("topology file must hold one JSON object");
  const merged: Record<string, unknown> = { ...DEFAULT_TOPOLOGY, ...(raw as Record<string, unknown>) };
  for (const key of Object.keys(merged)) {
    if (!(key in DEFAULT_TOPOLOGY)) throw new Error(`topology.${key}: unknown key`);
  }
  if (!KINDS.includes(merged.topology as TopologyKind)) throw new Error(`topology.topology: ${JSON.stringify(merged.topology)} is not one of ${KINDS.join(" | ")}`);
  if (!ISOLATIONS.includes(merged.isolation as Isolation)) throw new Error(`topology.isolation: ${JSON.stringify(merged.isolation)} is not one of ${ISOLATIONS.join(" | ")}`);
  if (typeof merged.holochain !== "boolean") throw new Error(`topology.holochain: ${JSON.stringify(merged.holochain)} is not a boolean`);
  const spaces = merged.sharedSpaces as Record<string, unknown> | null;
  if (typeof spaces !== "object" || spaces === null) throw new Error("topology.sharedSpaces: not an object");
  for (const key of Object.keys(spaces)) {
    if (key !== "spaces" && key !== "membersEach") throw new Error(`topology.sharedSpaces.${key}: unknown key`);
  }
  const topology: Topology = {
    topology: merged.topology as TopologyKind,
    gateways: num(merged, "gateways", 0, true),
    nodes: num(merged, "nodes", 1, true),
    nodeMemoryMb: num(merged, "nodeMemoryMb", 1, true),
    tenants: num(merged, "tenants", 1, true),
    activeShare: num(merged, "activeShare", 0, false, 1),
    perspectivesPerTenant: num(merged, "perspectivesPerTenant", 0, true),
    holochain: merged.holochain,
    isolation: merged.isolation as Isolation,
    sharedSpaces: {
      spaces: num(spaces, "spaces", 0, true),
      membersEach: num(spaces, "membersEach", 0, true),
    },
    durationSecs: num(merged, "durationSecs", 1, true),
  };
  if (topology.holochain && topology.isolation === "shared-process") {
    throw new Error("topology: holochain with shared-process is not a topology of this wave (one multi-user executor runs Holochain once for all users)");
  }
  return topology;
}

/** The topology file at `file`. */
export function readTopology(file: string): Topology {
  return parseTopology(readFileSync(file, "utf8"));
}

/** How many tenants make calls in the load window: `activeShare` of them, at least one. */
export function activeCount(topology: Topology): number {
  return Math.max(1, Math.round(topology.tenants * topology.activeShare));
}

/** One tenant of a running topology: a client that acts as it. */
export interface TenantHandle {
  label: string;
  client: Ad4mClient;
}

export interface RunningTopology {
  tenants: TenantHandle[];
  /** The pids of every executor process that holds tenants. */
  pids(): number[];
  /** Milliseconds from the start of `startTopology` until every tenant answered a call. */
  readyMs: number;
  stop(): Promise<void>;
}

/** The dir of one run's data folders. */
function runDir(name: string): string {
  return path.join(__dirname, "..", "..", "tst-tmp", "agents", name);
}

/**
 * Starts the processes of `topology` and returns once every tenant can make a call. `name` keeps
 * the run's data folders apart from another run's.
 */
export async function startTopology(topology: Topology, name: string): Promise<RunningTopology> {
  if (topology.topology !== "single") {
    throw new Error(`topology "${topology.topology}" is not built yet: it needs ${NOT_BUILT[topology.topology]}. Only "single" runs in this wave.`);
  }
  if (topology.sharedSpaces.spaces > 0) {
    throw new Error("topology.sharedSpaces: not built yet: shared spaces need a link server in the topology (later workstream)");
  }
  return topology.isolation === "shared-process" ? startSharedProcess(topology, name) : startProcessPerTenant(topology, name);
}

async function startProcessPerTenant(topology: Topology, name: string): Promise<RunningTopology> {
  const started = performance.now();
  const processes: ChildProcess[] = [];
  const clients: Ad4mClient[] = [];
  const allPorts: number[] = [];
  const tenants: TenantHandle[] = new Array(topology.tenants);
  const stop = async () => {
    for (const client of clients) client.close();
    await Promise.all(processes.map((p, i) => gracefulShutdown(p, `tenant executor ${i}`, 30_000)));
    deregisterPorts(allPorts);
  };
  try {
    let next = 0;
    await Promise.all(Array.from({ length: Math.min(START_CONCURRENCY, topology.tenants) }, async () => {
      for (let i = next++; i < topology.tenants; i = next++) {
        const ports = await getFreePorts(3);
        registerPorts(ports);
        allPorts.push(...ports);
        const dataPath = path.join(runDir(name), `t${i}`);
        mkdirSync(path.dirname(dataPath), { recursive: true });
        const proc = await startExecutor(
          dataPath, BOOTSTRAP_SEED, ports[0], ports[1], ports[2],
          false, ADMIN_CREDENTIAL, undefined, undefined, undefined, false, undefined, undefined,
          topology.holochain, true, {},
        );
        processes.push(proc);
        const client = new Ad4mClient(baseUrl(ports[0]), ADMIN_CREDENTIAL);
        clients.push(client);
        await client.agent.generate(PASSPHRASE);
        tenants[i] = { label: `tenant-${i}`, client };
      }
    }));
    await Promise.all(tenants.map((t) => t.client.agent.status()));
  } catch (e) {
    await stop();
    throw e;
  }
  return { tenants, pids: () => processes.map((p) => p.pid!).filter(Boolean), readyMs: performance.now() - started, stop };
}

async function startSharedProcess(topology: Topology, name: string): Promise<RunningTopology> {
  const started = performance.now();
  const ports = await getFreePorts(3);
  registerPorts(ports);
  const factory = await TenantFactory.start(`svc-scale-${name}`);
  const clients: Ad4mClient[] = [];
  let host: ChildProcess | null = null;
  const stop = async () => {
    for (const client of clients) client.close();
    await factory.stop();
    await gracefulShutdown(host, "multi-user executor", 60_000);
    deregisterPorts(ports);
  };
  try {
    host = await startExecutor(
      path.join(runDir(name), "host"), BOOTSTRAP_SEED, ports[0], ports[1], ports[2],
      false, ADMIN_CREDENTIAL, undefined, undefined, undefined, false, undefined, undefined,
      false, true, factory.executorEnv(),
    );
    const admin = new Ad4mClient(baseUrl(ports[0]), ADMIN_CREDENTIAL);
    clients.push(admin);
    await admin.agent.generate(PASSPHRASE);
    await admin.runtime.setMultiUserEnabled(true);
    const minted = await factory.mintMany({ admin, port: ports[0] }, name, topology.tenants, START_CONCURRENCY);
    await Promise.all(minted.map((t) => admin.runtime.setUserFreeAccess(t.did, true)));
    await Promise.all(minted.map((t) => t.client.agent.status()));
    const pid = host.pid!;
    return {
      tenants: minted.map((t) => ({ label: t.label, client: t.client })),
      pids: () => [pid],
      readyMs: performance.now() - started,
      stop,
    };
  } catch (e) {
    await stop();
    throw e;
  }
}

/** One reading of the processes of a run, summed. */
export interface ProcSample {
  rssMib: number;
  threads: number;
  /** Open file descriptors; null when /proc/<pid>/fd is not readable (see ProcSampler). */
  fds: number | null;
  /** The size of the fd table (`FDSize`): readable without root, an upper bound of `fds` in steps of 64. */
  fdTable: number;
  cpuTicks: number;
}

/**
 * Reads RSS, threads, open fds and CPU ticks of a set of pids from /proc. The executor forbids
 * core dumps and debugger attach (`PR_SET_DUMPABLE` 0), so the kernel makes its
 * /proc/<pid>/fd readable by root only: without root `fds` is null and the metric is not
 * recorded instead of being recorded as 0. `fdTable` (`FDSize` in /proc/<pid>/status) is
 * readable and bounds the fds from above.
 */
export function sampleProcs(pids: readonly number[]): ProcSample {
  const sum: ProcSample = { rssMib: 0, threads: 0, fds: 0, fdTable: 0, cpuTicks: 0 };
  for (const pid of pids) {
    try {
      const status = readFileSync(`/proc/${pid}/status`, "utf8");
      const s = parseStatus(status);
      sum.rssMib += s.rssMib;
      sum.threads += s.threads;
      sum.fdTable += Number(/^FDSize:\s+(\d+)/m.exec(status)?.[1] ?? 0);
      sum.cpuTicks += parseCpuTicks(readFileSync(`/proc/${pid}/stat`, "utf8"));
    } catch {
      // The process is gone: it adds nothing.
      continue;
    }
    try {
      if (sum.fds !== null) sum.fds += readdirSync(`/proc/${pid}/fd`).length;
    } catch {
      sum.fds = null;
    }
  }
  return sum;
}

/** Keeps the largest `sampleProcs` of a window, sampled every second. */
export class PeakSampler {
  private timer: NodeJS.Timeout | null = null;
  peak: ProcSample = { rssMib: 0, threads: 0, fds: 0, fdTable: 0, cpuTicks: 0 };

  constructor(private readonly pids: () => number[]) {}

  start(): void {
    this.take();
    this.timer = setInterval(() => this.take(), 1000);
  }

  stop(): ProcSample {
    if (this.timer) clearInterval(this.timer);
    this.timer = null;
    return this.peak;
  }

  private take(): void {
    const s = sampleProcs(this.pids());
    this.peak = {
      rssMib: Math.max(this.peak.rssMib, s.rssMib),
      threads: Math.max(this.peak.threads, s.threads),
      fds: s.fds === null || this.peak.fds === null ? null : Math.max(this.peak.fds, s.fds),
      fdTable: Math.max(this.peak.fdTable, s.fdTable),
      cpuTicks: s.cpuTicks,
    };
  }
}

/** Writes `topology` as the file the harness reads (a run keeps the file of its result). */
export function writeTopology(file: string, topology: Topology): void {
  mkdirSync(path.dirname(file), { recursive: true });
  writeFileSync(file, JSON.stringify(topology, null, 2) + "\n");
}
