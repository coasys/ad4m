/**
 * Svc sweep: one point of the multi-user executor scaling sweep. One multi-user executor (no
 * Holochain), N tenants, P perspectives each, L links per perspective, an active share. The
 * topology comes from `SVC_TOPOLOGY` (`isolation` must be `shared-process`). It runs:
 *
 *   1 start     the host starts, N tenants join                          /proc "booted"
 *   2 seed      every tenant opens P perspectives and writes L links into each
 *   3 idle      SVC_SWEEP_IDLE_SECONDS without a request                 idle CPU, settled RSS
 *   4 load      the active share makes rounds (write, read, event)      loaded CPU, p50/p95 per class
 *   5 check     the active tenants' perspectives hold their links
 *   6 restart   the host stops, then starts over the same data folder    start time with that data
 *
 * RSS, threads and CPU are sampled every second over the whole run; the run stops at once when RSS
 * passes `SVC_SWEEP_RSS_STOP_MIB` (default 13000) and the point records that as the ceiling.
 * Writes `$PERF_RESULTS_DIR/<SVC_SWEEP_POINT>.json`. A failed call is counted, not fatal; the
 * point is still written, and the test fails if a call failed or a tenant lost a link.
 *
 * Run it inside a memory cap, under Node 24 (see scripts/svc-sweep.sh).
 */

import * as chai from "chai";
import os from "node:os";
import { monitorEventLoopDelay, performance as perfHooks } from "node:perf_hooks";
import { Link } from "@coasys/ad4m";
import { sleep } from "../utils/utils";
import { cpuPercent, percentile } from "../helpers/agent-scale.js";
import { ADMIN_CREDENTIAL, activeCount, parseTopology, readTopology, sampleProcs, type Topology } from "../helpers/svc/topology";
import { TenantDriver, newCallLog, runLoad } from "../helpers/svc/tenants";
import { setupSharedSpaces } from "../helpers/svc/shared";
import { startPassiveProcs, type PassiveProcs } from "../helpers/svc/passive";
import { RunSampler, eventCensus, folderSize, sampleEstablished, sampleOwnConnections, startSweepHost, threadCpuWindow, writePoint, type SweepHost, type RestartTiming, type ThreadGroup } from "../helpers/svc/sweep";

const expect = chai.expect;
const LINKS = Number(process.env.SVC_SWEEP_LINKS ?? 50);
const IDLE_SECONDS = Number(process.env.SVC_SWEEP_IDLE_SECONDS ?? 30);
const EXTRA_IDLE_WINDOWS = Number(process.env.SVC_SWEEP_EXTRA_IDLE_WINDOWS ?? 0);
const RSS_STOP_MIB = Number(process.env.SVC_SWEEP_RSS_STOP_MIB ?? 13000);
const MINT_CONCURRENCY = Number(process.env.SVC_SWEEP_MINT_CONCURRENCY ?? 8);
const SEED_BATCH = Number(process.env.SVC_SWEEP_SEED_BATCH ?? 100);
const POINT = process.env.SVC_SWEEP_POINT ?? "point";
const JOIN_CONCURRENCY = Number(process.env.SVC_SWEEP_JOIN_CONCURRENCY ?? 8);
/** SVC_SWEEP_THREADS=1: every idle window samples the CPU of each thread of the executor. */
const THREAD_SAMPLES = process.env.SVC_SWEEP_THREADS === "1";
/** SVC_SWEEP_CLOSE_SOCKETS=1: after the idle windows, every member closes its connections, then one more idle window. */
const CLOSE_SOCKETS = process.env.SVC_SWEEP_CLOSE_SOCKETS === "1";
/** SVC_SWEEP_STOP_AFTER_IDLE=1: the point ends after the idle windows (no load, no restart). */
const STOP_AFTER_IDLE = process.env.SVC_SWEEP_STOP_AFTER_IDLE === "1";
/** SVC_SWEEP_EVENT_CENSUS=1: in the first idle window, two sockets count the events the executor sends them. */
const EVENT_CENSUS = process.env.SVC_SWEEP_EVENT_CENSUS === "1";
/** SVC_SWEEP_LISTEN_ACTIVE_ONLY=1: only the active members ask for `link-added` events. */
const LISTEN_ACTIVE_ONLY = process.env.SVC_SWEEP_LISTEN_ACTIVE_ONLY === "1";
/** SVC_SWEEP_PASSIVE_PROCS=<n>: the passive members' clients (they watch `link-added` and count) run in n child processes. */
const PASSIVE_PROCS = Number(process.env.SVC_SWEEP_PASSIVE_PROCS ?? 0);
const CLOCK_TICKS_PER_SECOND = 100;

const topology: Topology = process.env.SVC_TOPOLOGY ? readTopology(process.env.SVC_TOPOLOGY) : parseTopology('{"isolation":"shared-process"}');

const stats = (ms: number[]) => ({
  n: ms.length,
  p50: percentile(ms, 50),
  p95: percentile(ms, 95),
  p99: percentile(ms, 99),
  max: ms.length ? Math.max(...ms) : NaN,
});

const machine = () => ({ loadavg: os.loadavg(), freeMemGiB: os.freemem() / 2 ** 30, cpus: os.cpus().length });

describe("Svc sweep: one point", function () {
  let host: SweepHost | null = null;
  let passive: PassiveProcs | null = null;

  after(async () => {
    await passive?.stop();
    await host?.stop();
  });

  it(`point ${POINT}: ${topology.tenants} members, ${topology.perspectivesPerTenant} perspectives, ${LINKS} links, ${topology.activeShare} active`, async function () {
    this.timeout(4 * 60 * 60_000);
    if (topology.isolation !== "shared-process") throw new Error("svc-sweep measures one multi-user executor: isolation must be shared-process");
    if (topology.perspectivesPerTenant < 1) throw new Error("svc-sweep needs at least one perspective per member");
    const name = `svc-sweep-${POINT}-${process.pid}`;
    const body: Record<string, unknown> = {
      point: POINT,
      topology,
      linksPerPerspective: LINKS,
      openPerspectives: topology.tenants * topology.perspectivesPerTenant,
      totalLinks: topology.tenants * topology.perspectivesPerTenant * LINKS,
      machineAtStart: machine(),
      ceiling: null,
      error: null,
    };
    let stage = "start";
    let hostPid = 0;
    const sampler = new RunSampler(() => hostPid, RSS_STOP_MIB, (rss) => {
      body.ceiling = { kind: "rss-stop", rssMib: rss, stage, stopMib: RSS_STOP_MIB };
      console.log(`RSS ${rss} MiB passed the stop line ${RSS_STOP_MIB} MiB in stage ${stage}: stopping the point`);
      abort(new Error(`rss ${rss} MiB passed ${RSS_STOP_MIB} MiB in stage ${stage}`));
    });
    let abort: (e: Error) => void = () => {};
    const aborted = new Promise<never>((_, reject) => {
      abort = reject;
    });
    aborted.catch(() => {});
    const guarded = <T>(work: Promise<T>): Promise<T> => Promise.race([work, aborted]);

    // Every WebSocket this process opens, so a diagnostic can close them all (SVC_SWEEP_CLOSE_SOCKETS).
    const openSockets: WebSocket[] = [];
    if (CLOSE_SOCKETS) {
      const Base = globalThis.WebSocket;
      globalThis.WebSocket = class extends Base {
        constructor(...args: ConstructorParameters<typeof Base>) {
          super(...args);
          openSockets.push(this);
        }
      } as typeof WebSocket;
    }

    const calls = newCallLog();
    let drivers: TenantDriver[] = [];
    try {
      host = await guarded(startSweepHost(topology, name, MINT_CONCURRENCY));
      hostPid = host.pid();
      sampler.start();
      body.readyMs = host.readyMs;
      body.booted = sampleProcs([hostPid]);

      stage = "seed";
      const seedStart = performance.now();
      if (PASSIVE_PROCS > 0 && LISTEN_ACTIVE_ONLY) throw new Error("SVC_SWEEP_PASSIVE_PROCS needs passive members that watch: unset SVC_SWEEP_LISTEN_ACTIVE_ONLY");
      // With child processes the passive drivers do not watch here: their children do.
      drivers = host.tenants.map((t, i) => new TenantDriver({ label: t.label, client: t.client }, i, i < activeCount(topology) || (!LISTEN_ACTIVE_ONLY && PASSIVE_PROCS === 0)));
      await guarded(Promise.all(drivers.map(async (d, ti) => {
        for (let p = 0; p < topology.perspectivesPerTenant; p++) {
          const perspective = await d.handle.client.perspective.add(`svc-sweep ${d.handle.label} #${p}`);
          d.perspectives.push(perspective);
          for (let from = 0; from < LINKS; from += SEED_BATCH) {
            const size = Math.min(SEED_BATCH, LINKS - from);
            await perspective.addLinks(Array.from({ length: size }, (_, k) => new Link({
              source: `svc-scale://${d.handle.label}/item-${p}-${from + k}`,
              predicate: "svc-scale://has",
              target: `literal://string:${from + k}`,
            })));
          }
        }
        return ti;
      })));
      body.seedMs = performance.now() - seedStart;

      const shared = topology.sharedSpaces.spaces;
      if (shared > 0) {
        stage = "shared";
        const sharedStart = performance.now();
        body.shared = await guarded(setupSharedSpaces(drivers, shared, LINKS, JOIN_CONCURRENCY));
        body.sharedMs = performance.now() - sharedStart;
        body.openPerspectives = topology.tenants * topology.perspectivesPerTenant + shared;
        body.totalLinks = topology.tenants * topology.perspectivesPerTenant * LINKS + shared * LINKS;
      }

      if (PASSIVE_PROCS > 0) {
        stage = "passive";
        const passiveMembers = host.tenants.slice(activeCount(topology)).map((t) => ({ label: t.label, token: t.token }));
        passive = await guarded(startPassiveProcs(host.port, passiveMembers, PASSIVE_PROCS));
        body.passivePids = passive.pids;
      }

      stage = "idle";
      // One idle window: a plain wait, or (SVC_SWEEP_THREADS=1) a wait that samples every thread's CPU.
      const threadWindows: Record<string, ThreadGroup[]> = {};
      body.idleThreads = threadWindows;
      const idleWindow = async (label: string) => {
        if (EVENT_CENSUS && label === "connected-1") {
          // Two sockets that watch every event type, one with the admin token, one with a member's.
          const seconds = Math.max(1, IDLE_SECONDS - 5);
          const census = Promise.all([eventCensus(host!.port, ADMIN_CREDENTIAL, seconds), eventCensus(host!.port, host!.tenants[0].token, seconds)]);
          if (THREAD_SAMPLES) threadWindows[label] = await guarded(threadCpuWindow(hostPid, IDLE_SECONDS, 2000));
          else await guarded(sleep(IDLE_SECONDS * 1000));
          const [admin, member] = await guarded(census);
          body.eventsPerSecond = { admin, member0: member };
          return;
        }
        if (THREAD_SAMPLES) threadWindows[label] = await guarded(threadCpuWindow(hostPid, IDLE_SECONDS, 2000));
        else await guarded(sleep(IDLE_SECONDS * 1000));
      };
      const ticksBefore = sampleProcs([hostPid]).cpuTicks;
      const idleStart = performance.now();
      await idleWindow("connected-1");
      const settled = sampleProcs([hostPid]);
      body.settled = settled;
      body.idleCpuPct = cpuPercent(ticksBefore, settled.cpuTicks, (performance.now() - idleStart) / 1000, CLOCK_TICKS_PER_SECOND);
      // More idle windows, one after the other: does the idle CPU fall once the seed's work is done?
      const later: number[] = [];
      for (let w = 0, from = settled; w < EXTRA_IDLE_WINDOWS; w++) {
        const windowStart = performance.now();
        await idleWindow(`connected-${w + 2}`);
        const now = sampleProcs([hostPid]);
        later.push(cpuPercent(from.cpuTicks, now.cpuTicks, (performance.now() - windowStart) / 1000, CLOCK_TICKS_PER_SECOND));
        from = now;
      }
      body.idleCpuPctLater = later;
      if (CLOSE_SOCKETS) {
        // The same executor, the same data, no member connected: what is left is not the sockets' cost.
        body.connectionsBeforeClose = sampleEstablished(host.port);
        body.ownConnectionsBeforeClose = sampleOwnConnections(host.port);
        for (const d of drivers) d.handle.client.close();
        // client.close() ends the event sockets only: end every socket this process still holds open.
        for (const ws of openSockets) if (ws.readyState <= 1) ws.close();
        const closedBefore = sampleProcs([hostPid]).cpuTicks;
        const closedStart = performance.now();
        await idleWindow("closed");
        body.idleCpuPctClosed = cpuPercent(closedBefore, sampleProcs([hostPid]).cpuTicks, (performance.now() - closedStart) / 1000, CLOCK_TICKS_PER_SECOND);
        body.connectionsAfterClose = sampleEstablished(host.port);
        body.ownConnectionsAfterClose = sampleOwnConnections(host.port);
      }
      if (STOP_AFTER_IDLE) {
        body.peak = sampler.peak;
        sampler.stop();
        console.log("stopping after the idle windows (SVC_SWEEP_STOP_AFTER_IDLE)");
        return;
      }

      stage = "load";
      const active = drivers.slice(0, activeCount(topology));
      const loadTicksBefore = sampleProcs([hostPid]).cpuTicks;
      const loadStart = performance.now();
      const clientBefore = process.cpuUsage();
      const loopDelay = monitorEventLoopDelay({ resolution: 1 });
      loopDelay.enable();
      const eluBefore = perfHooks.eventLoopUtilization();
      await passive?.mark();
      // SVC_SWEEP_THREADS=1: the CPU of each executor thread over the load window too.
      const loadThreads = THREAD_SAMPLES ? threadCpuWindow(hostPid, topology.durationSecs, 2000) : null;
      const rounds = await guarded(runLoad(active, topology.durationSecs, calls));
      if (loadThreads) body.loadThreads = await guarded(loadThreads);
      loopDelay.disable();
      const elu = perfHooks.eventLoopUtilization(eluBefore);
      const loadSecs = (performance.now() - loadStart) / 1000;
      const clientUsed = process.cpuUsage(clientBefore);
      body.load = {
        // Delay of this test process's event loop in the load window, ms (1 ms timer resolution).
        clientLoopDelayMs: { p50: loopDelay.percentile(50) / 1e6, p95: loopDelay.percentile(95) / 1e6, p99: loopDelay.percentile(99) / 1e6, max: loopDelay.max / 1e6 },
        // CPU of this test process (the members' clients) in the load window, % of one core.
        // Share of the load window in which this process's event loop was busy (0..1).
        clientLoopUtilisation: elu.utilization,
        clientCpuPct: ((clientUsed.user + clientUsed.system) / 1e6 / loadSecs) * 100,
        activeMembers: active.length,
        rounds,
        seconds: loadSecs,
        roundsPerSecond: rounds / loadSecs,
        // Each round is one write of a batch of links, one read and one event.
        cpuPct: cpuPercent(loadTicksBefore, sampleProcs([hostPid]).cpuTicks, loadSecs, CLOCK_TICKS_PER_SECOND),
      };
      if (passive) {
        // Every passive member owns every shared space: it hears each link the active members wrote into them.
        const sharedUuids = new Set(shared > 0 ? drivers[0].perspectives.slice(-shared).map((p) => p.uuid) : []);
        const expected = active.reduce((n, d) => n + [...d.written].filter(([uuid]) => sharedUuids.has(uuid)).reduce((m, [, k]) => m + k, 0), 0);
        body.passive = await guarded(passive.report(expected, 20_000));
      }
      body.calls = { read: stats(calls.ms.read), write: stats(calls.ms.write), subscribe: stats(calls.ms.subscribe), failures: calls.failures };

      stage = "check";
      for (const d of drivers.slice(0, active.length)) {
        const held = await guarded(d.countFirst());
        if (held < LINKS) throw new Error(`${d.handle.label} holds ${held} of ${LINKS} links in its first perspective`);
      }
      body.peak = sampler.peak;
      sampler.stop();

      await passive?.stop();
      passive = null;

      stage = "restart";
      body.sizeBeforeStop = folderSize(host.dataPath);
      const restart: RestartTiming = await host.restart();
      hostPid = host.pid();
      body.restart = restart;
      body.sizeAfterStop = folderSize(host.dataPath);
      // A tenant that sees no perspective after the restart is a result of the point (restart.notAnswered), not a failed run.
      console.log(`restart: ${restart.tenantsAnswered} of ${topology.tenants} tenants answered`);
    } catch (e) {
      body.error = (e as Error).message;
      body.failedInStage = stage;
      if (!body.peak) body.peak = sampler.peak;
      throw e;
    } finally {
      sampler.stop();
      body.machineAtEnd = machine();
      if (process.env.PERF_RESULTS_DIR) console.log(`Wrote ${writePoint(process.env.PERF_RESULTS_DIR, POINT, body)}`);
      console.log(JSON.stringify(body));
    }
    for (const cls of ["read", "write", "subscribe"] as const) {
      expect(calls.failures[cls], `failed ${cls} calls`).to.equal(0);
    }
  });
});
