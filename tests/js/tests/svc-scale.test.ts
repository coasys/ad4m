/**
 * Svc-scale wind tunnel: what N tenants cost on ONE node, and how fast they answer. It reads a
 * topology file (`SVC_TOPOLOGY`, helpers/svc/topology.ts; absent: the defaults) and runs, on the
 * processes the topology starts:
 *
 *   1 start     the executors come up and every tenant answers a call; /proc sample ("booted")
 *   2 seed      every tenant opens `perspectivesPerTenant` perspectives and writes SVC_SCALE_LINKS links into each
 *   3 idle      SVC_SCALE_IDLE_SECONDS with no request: CPU of all processes, then the "seeded" /proc sample
 *   4 load      `activeShare` of the tenants make rounds of a write, a read and an event for `durationSecs`;
 *               every call is timed by class (read, write, subscribe); /proc peak sampled every second
 *   5 check     every active tenant's perspective holds the links it wrote
 *
 * Only `topology: "single"` runs; `one-node` and `multi-node` fail with a "not built yet" error.
 * Writes $PERF_RESULTS_DIR/svc-scale.json (when set; same shape as agent-scale.json) and prints
 * the table. It fails only on a functional error: a tenant that cannot call, a failed call, an
 * event that never arrives, a link that is lost. A slow number is judged by `scripts/perf/check`
 * (rules `svc-scale` in scripts/perf/thresholds.json).
 *
 * Needs the local test languages (`pnpm run prepare-test-local`); run it with `pnpm run test:svc-scale`.
 * Run the whole thing inside a memory cap: it starts up to hundreds of executors.
 */

import * as chai from "chai";
import { sleep } from "../utils/utils";
import { cpuPercent } from "../helpers/agent-scale.js";
import { PeakSampler, activeCount, parseTopology, readTopology, sampleProcs, startTopology, writeTopology, type RunningTopology, type Topology } from "../helpers/svc/topology";
import { TenantDriver, newCallLog, runLoad } from "../helpers/svc/tenants";
import { buildMetrics, formatRun, writeSvcResults, type RunNumbers } from "../helpers/svc/results";
import path from "node:path";

const expect = chai.expect;
const LINKS = Number(process.env.SVC_SCALE_LINKS ?? 50);
const IDLE_SECONDS = Number(process.env.SVC_SCALE_IDLE_SECONDS ?? 20);
const CLOCK_TICKS_PER_SECOND = 100;

const topology: Topology = process.env.SVC_TOPOLOGY ? readTopology(process.env.SVC_TOPOLOGY) : parseTopology("{}");

describe("Svc scale: N tenants on one node", function () {
  let running: RunningTopology | null = null;

  after(async () => {
    await running?.stop();
  });

  it(`holds ${topology.tenants} tenants (${topology.topology}, ${topology.isolation}, holochain ${topology.holochain ? "on" : "off"})`, async function () {
    this.timeout(60 * 60_000);
    const name = `svc-scale-${topology.isolation}-${topology.tenants}-${process.pid}`;
    // Fails here, before any process starts, for a topology that is not built yet.
    running = await startTopology(topology, name);
    const pids = () => running!.pids();
    const booted = sampleProcs(pids());

    const drivers = running.tenants.map((t, i) => new TenantDriver(t, i));
    await Promise.all(drivers.map((d) => d.seed(topology.perspectivesPerTenant, LINKS)));

    const ticksBefore = sampleProcs(pids()).cpuTicks;
    await sleep(IDLE_SECONDS * 1000);
    const seeded = sampleProcs(pids());
    const idleCpuPct = cpuPercent(ticksBefore, seeded.cpuTicks, IDLE_SECONDS, CLOCK_TICKS_PER_SECOND);

    const calls = newCallLog();
    const active = drivers.slice(0, activeCount(topology));
    const sampler = new PeakSampler(pids);
    let loadRounds = 0;
    if (topology.perspectivesPerTenant > 0) {
      sampler.start();
      try {
        loadRounds = await runLoad(active, topology.durationSecs, calls);
      } finally {
        sampler.stop();
      }
    }
    const load = topology.perspectivesPerTenant > 0 ? sampler.peak : seeded;

    for (const d of drivers.filter((_, i) => i < active.length && topology.perspectivesPerTenant > 0)) {
      expect(await d.countFirst(), `${d.handle.label} holds the links it wrote`).to.be.at.least(LINKS);
    }

    const numbers: RunNumbers = {
      readyMs: running.readyMs, booted, seeded, idleCpuPct, load, loadRounds, activeTenants: active.length, calls,
    };
    console.log(`\nSvc scale, ${JSON.stringify(topology)}, ${LINKS} links per perspective:\n${formatRun(buildMetrics(topology, numbers))}\n`);
    if (process.env.PERF_RESULTS_DIR) {
      console.log(`Wrote ${writeSvcResults(process.env.PERF_RESULTS_DIR, topology, numbers)}`);
      writeTopology(path.join(process.env.PERF_RESULTS_DIR, "svc-scale.topology.json"), topology);
    }
    for (const cls of ["read", "write", "subscribe"] as const) {
      expect(calls.failures[cls], `failed ${cls} calls`).to.equal(0);
    }
  });
});
