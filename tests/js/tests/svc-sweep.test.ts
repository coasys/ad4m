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
import { Link } from "@coasys/ad4m";
import { sleep } from "../utils/utils";
import { cpuPercent, percentile } from "../helpers/agent-scale.js";
import { activeCount, parseTopology, readTopology, sampleProcs, type Topology } from "../helpers/svc/topology";
import { TenantDriver, newCallLog, runLoad } from "../helpers/svc/tenants";
import { RunSampler, folderSize, startSweepHost, writePoint, type SweepHost, type RestartTiming } from "../helpers/svc/sweep";

const expect = chai.expect;
const LINKS = Number(process.env.SVC_SWEEP_LINKS ?? 50);
const IDLE_SECONDS = Number(process.env.SVC_SWEEP_IDLE_SECONDS ?? 30);
const EXTRA_IDLE_WINDOWS = Number(process.env.SVC_SWEEP_EXTRA_IDLE_WINDOWS ?? 0);
const RSS_STOP_MIB = Number(process.env.SVC_SWEEP_RSS_STOP_MIB ?? 13000);
const MINT_CONCURRENCY = Number(process.env.SVC_SWEEP_MINT_CONCURRENCY ?? 8);
const SEED_BATCH = Number(process.env.SVC_SWEEP_SEED_BATCH ?? 100);
const POINT = process.env.SVC_SWEEP_POINT ?? "point";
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

  after(async () => {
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
      drivers = host.tenants.map((t, i) => new TenantDriver({ label: t.label, client: t.client }, i));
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

      stage = "idle";
      const ticksBefore = sampleProcs([hostPid]).cpuTicks;
      const idleStart = performance.now();
      await guarded(sleep(IDLE_SECONDS * 1000));
      const settled = sampleProcs([hostPid]);
      body.settled = settled;
      body.idleCpuPct = cpuPercent(ticksBefore, settled.cpuTicks, (performance.now() - idleStart) / 1000, CLOCK_TICKS_PER_SECOND);
      // More idle windows, one after the other: does the idle CPU fall once the seed's work is done?
      const later: number[] = [];
      for (let w = 0, from = settled; w < EXTRA_IDLE_WINDOWS; w++) {
        const windowStart = performance.now();
        await guarded(sleep(IDLE_SECONDS * 1000));
        const now = sampleProcs([hostPid]);
        later.push(cpuPercent(from.cpuTicks, now.cpuTicks, (performance.now() - windowStart) / 1000, CLOCK_TICKS_PER_SECOND));
        from = now;
      }
      body.idleCpuPctLater = later;

      stage = "load";
      const active = drivers.slice(0, activeCount(topology));
      const loadTicksBefore = sampleProcs([hostPid]).cpuTicks;
      const loadStart = performance.now();
      const rounds = await guarded(runLoad(active, topology.durationSecs, calls));
      const loadSecs = (performance.now() - loadStart) / 1000;
      body.load = {
        activeMembers: active.length,
        rounds,
        seconds: loadSecs,
        roundsPerSecond: rounds / loadSecs,
        // Each round is one write of a batch of links, one read and one event.
        cpuPct: cpuPercent(loadTicksBefore, sampleProcs([hostPid]).cpuTicks, loadSecs, CLOCK_TICKS_PER_SECOND),
      };
      body.calls = { read: stats(calls.ms.read), write: stats(calls.ms.write), subscribe: stats(calls.ms.subscribe), failures: calls.failures };

      stage = "check";
      for (const d of drivers.slice(0, active.length)) {
        const held = await guarded(d.countFirst());
        if (held < LINKS) throw new Error(`${d.handle.label} holds ${held} of ${LINKS} links in its first perspective`);
      }
      body.peak = sampler.peak;
      sampler.stop();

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
