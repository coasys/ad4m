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
import { lstatSync, readdirSync, rmSync, writeFileSync, mkdirSync } from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { Ad4mClient } from "@coasys/ad4m";
import { baseUrl, pollUntil, executorDataPath, gracefulShutdown, spawnExecutor, startExecutor } from "../../utils/utils";
import { deregisterPorts, getFreePorts, registerPorts } from "../ports.js";
import { Tenant, TenantFactory } from "../tenants";
import { countOf } from "./tenants";
import { ADMIN_CREDENTIAL, sampleProcs, type ProcSample, type Topology } from "./topology";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const BOOTSTRAP_SEED = path.join(__dirname, "..", "..", "bootstrapSeed.json");
const PASSPHRASE = "passphrase";

/** A multi-user executor with its tenants, which the scenario can restart over its data folder. */
export interface SweepHost {
  tenants: Tenant[];
  port: number;
  /** The folder the executor keeps its data in (the shortened path the executor really uses). */
  dataPath: string;
  pid(): number;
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
 * Starts one multi-user host (no Holochain) and mints `topology.tenants` tenants on it, `mintConcurrency`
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
      false, true, factory.executorEnv(),
    );
    const admin = new Ad4mClient(baseUrl(ports[0]), ADMIN_CREDENTIAL);
    clients.push(admin);
    await admin.agent.generate(PASSPHRASE);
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
