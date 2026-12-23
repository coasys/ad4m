/**
 * Svc guest-load wind tunnel: what guests cost the shared services, and whether they slow the
 * paid tenants. Guests use the free web executor (in memory); paying tenants each have a native
 * executor of their own. Both meet in one space on the link server (helpers/svc/topology.ts,
 * `sharedSpaces`). Per guest count in GUEST_LOAD_COUNTS (default 0,10,50,200), GUEST_LOAD_REPEATS
 * times (default 3, the repeats interleaved), on a fresh topology of 10 paid tenants (every one
 * active) and a fresh link server:
 *
 *   1 start     the tenants' executors and the link server come up; the tenants publish or join the space
 *   2 seed      each tenant writes SVC_SCALE_LINKS links into the space
 *   3 join      the guests join the room (helpers/svc/guest-load.ts `ProtocolGuests`), then the
 *               processes go quiet (the key grants the tenants make for each guest end)
 *   4 load      for `durationSecs` the tenants make rounds of a write, a read and an event on the
 *               space, timed by class; the link server's CPU, RSS, connections, requests and bytes
 *               and the guests' own counters are taken over the same window
 *
 * One more case boots GUEST_LOAD_WEB web executors (default 10,50) in worker threads, has each
 * try to join a real neighbourhood on a real link server, and records every host the wasm core
 * contacts and the link server's request count over the case.
 *
 * Writes $PERF_RESULTS_DIR/svc-guest-load.json (same shape as svc-scale.json: the median of the
 * repeats, `.min` and `.max` beside it) and `svc-guest-load.web-guests.json` (the web executor
 * detail). Fails on a functional error (a failed call, a guest that cannot join, a 5xx) and on
 * the pass check: the tenants' write p95 with 50 guests is at most 1.5 times that with none.
 *
 * Needs `pnpm run prepare-test-local`, `link-server/dist` and, for the web case,
 * `bash scripts/web-executor/build.sh node`. Run it with `pnpm run svc-guest-load`, inside a
 * memory cap.
 */

import * as chai from "chai";
import path from "node:path";
import { activeCount, parseTopology, readTopology, sampleProcs, startTopology, waitQuiet, writeTopology, type RunningTopology, type Topology } from "../helpers/svc/topology";
import { TenantDriver, newCallLog, runLoad } from "../helpers/svc/tenants";
import { ProtocolGuests, diffCounters, newCounters, runWebGuests } from "../helpers/svc/guest-load";
import { ServerWindow, serverConnections } from "../helpers/svc/link-server-probe";
import { GUEST_CHECK_AT, GUEST_CHECK_RATIO, aggregateRuns, formatGuestTable, guestCheck, guestsStalled, runValues, writeGuestResults, type Value } from "../helpers/svc/guest-results";
import type { HistoryMetric } from "../helpers/agent-scale.js";
import { writeFileSync, mkdirSync } from "node:fs";

const expect = chai.expect;
const COUNTS = (process.env.GUEST_LOAD_COUNTS ?? "0,10,50,200").split(",").map(Number);
const REPEATS = Number(process.env.GUEST_LOAD_REPEATS ?? 3);
const WEB_COUNTS = (process.env.GUEST_LOAD_WEB ?? "10,50").split(",").filter(Boolean).map(Number);
const LINKS = Number(process.env.SVC_SCALE_LINKS ?? 50);
// The link server limits each JWT to 300 requests a minute; a cool-down of more than a minute lets
// the tenants' limit reset after the guests' key grants, so the window shows the steady state.
const COOLDOWN_MS = Number(process.env.GUEST_LOAD_COOLDOWN_SECS ?? 75) * 1000;
const SETTLE_MAX_PCT = 25;
const SETTLE_TIMEOUT_MS = 180_000;

const topology: Topology = process.env.SVC_TOPOLOGY
  ? readTopology(process.env.SVC_TOPOLOGY)
  : parseTopology(JSON.stringify({
    tenants: 10, activeShare: 1, perspectivesPerTenant: 0, isolation: "process-per-tenant",
    sharedSpaces: { spaces: 1, membersEach: 10 }, durationSecs: Number(process.env.GUEST_LOAD_SECONDS ?? 30),
  }));

const runs = new Map<number, Record<string, Value>[]>();

describe(`Svc guest load: ${topology.tenants} paid tenants in one space with ${COUNTS.join(", ")} guests`, function () {
  let running: RunningTopology | null = null;
  let guests: ProtocolGuests | null = null;

  afterEach(async () => {
    guests?.closeAll();
    guests = null;
    await running?.stop();
    running = null;
  });

  for (let repeat = 1; repeat <= REPEATS; repeat++) {
    for (const count of COUNTS) {
      it(`run ${repeat}/${REPEATS}: ${count} guests`, async function () {
        this.timeout(60 * 60_000);
        const name = `svc-guest-load-${count}-${repeat}-${process.pid}`;
        running = await startTopology(topology, name);
        const server = running.linkServer!;
        const serverPid = server.handle.process.pid!;
        const drivers = running.tenants.map((t, i) => new TenantDriver(t, i));
        await Promise.all(drivers.map((d) => d.adoptShared(LINKS)));

        const connectionsBeforeGuests = serverConnections(server.handle.port);
        guests = new ProtocolGuests(server.handle.url, running.spaces[0].roomId);
        await guests.add(count);
        const guestJoin = guests.counters();
        const settleMs = await waitQuiet(() => [...running!.pids(), serverPid], SETTLE_MAX_PCT, SETTLE_TIMEOUT_MS);

        if (COOLDOWN_MS > 0) await new Promise((r) => setTimeout(r, COOLDOWN_MS));
        const calls = newCallLog();
        const active = drivers.slice(0, activeCount(topology));
        const window = new ServerWindow(serverPid, server.handle.port, server.requests, () => sampleProcs([serverPid]));
        const guestsBefore = count > 0 ? guests.counters() : newCounters();
        window.begin();
        await runLoad(active, topology.durationSecs, calls);
        const serverResult = window.end();
        const guestWindow = count > 0 ? diffCounters(guestsBefore, guests.counters()) : newCounters();

        for (const cls of ["read", "write", "subscribe"] as const) {
          expect(calls.failures[cls], `failed ${cls} calls`).to.equal(0);
        }
        expect(serverResult.requests.serverErrors, "5xx answers of the link server").to.equal(0);
        const values = runValues({
          guests: count, tenants: topology.tenants, calls, server: serverResult, guestWindow, guestJoin,
          connectionsBeforeGuests, joinMs: guests.guests.map((g) => g.joinMs), seconds: serverResult.seconds,
        });
        values["settle.ms"] = { value: settleMs, unit: "ms" };
        runs.set(count, [...(runs.get(count) ?? []), values]);
        const get = (n: string) => values[n]?.value.toFixed(2) ?? "-";
        console.log(`run ${repeat}/${REPEATS}, ${count} guests: write p95 ${get("tenant.write_ms.p95")} ms, read p95 ${get("tenant.read_ms.p95")} ms, subscribe p95 ${get("tenant.subscribe_ms.p95")} ms; link server ${get("link_server.cpu_pct")} % CPU, ${get("link_server.rss_mib.peak")} MiB, ${get("link_server.connections.peak")} connections, ${get("link_server.requests_per_sec")} req/s`);
      });
    }
  }

  const webDetail: unknown[] = [];
  for (const count of WEB_COUNTS) {
    it(`${count} web executors as guests try to join a real neighbourhood`, async function () {
      this.timeout(30 * 60_000);
      const small = parseTopology(JSON.stringify({ tenants: 2, activeShare: 1, perspectivesPerTenant: 0, sharedSpaces: { spaces: 1, membersEach: 2 }, durationSecs: 1 }));
      running = await startTopology(small, `svc-guest-load-web-${count}-${process.pid}`);
      const server = running.linkServer!;
      const requestsBefore = server.requests.snapshot();
      const report = await runWebGuests(count, 20, running.spaces[0].url, server.handle.url, () => process.memoryUsage().rss / 1048576);
      const requests = server.requests.snapshot().total - requestsBefore.total;
      webDetail.push({ ...report, linkServerRequestsDuringGuests: requests });
      console.log(`${count} web executors: join ok ${report.joinOk}/${count}, template ok ${report.templateOk}/${count}, link server requests ${requests}, RSS ${report.rssMib.before.toFixed(0)} -> ${report.rssMib.booted.toFixed(0)} -> ${report.rssMib.worked.toFixed(0)} MiB, outside targets ${JSON.stringify(report.targets)}, errors ${JSON.stringify(report.errors)}`);
      expect(report.rssMib.worked, "process RSS stays inside the cap").to.be.lessThan(14_000);
    });
  }

  it("writes the results and checks the paid tenants' write p95", async function () {
    const metrics: HistoryMetric[] = [...runs.entries()].flatMap(([count, list]) => aggregateRuns(list, count, topology.tenants));
    console.log(`\nSvc guest load, ${JSON.stringify(topology)}, ${LINKS} links each, median (min-max) of ${REPEATS} runs:\n${formatGuestTable(metrics)}\n`);
    if (process.env.PERF_RESULTS_DIR) {
      console.log(`Wrote ${writeGuestResults(process.env.PERF_RESULTS_DIR, metrics)}`);
      writeTopology(path.join(process.env.PERF_RESULTS_DIR, "svc-guest-load.topology.json"), topology);
      mkdirSync(process.env.PERF_RESULTS_DIR, { recursive: true });
      writeFileSync(path.join(process.env.PERF_RESULTS_DIR, "svc-guest-load.web-guests.json"), JSON.stringify(webDetail, null, 2) + "\n");
    }
    const stalled = guestsStalled(metrics);
    if (stalled) console.log(`Replication stalled: ${stalled}`);
    expect(stalled, "the tenants' writes reach the link server at every guest count").to.equal(null);
    const check = guestCheck(metrics);
    if (check === null) {
      console.log(`Pass check not run: it needs the counts 0 and ${GUEST_CHECK_AT} in GUEST_LOAD_COUNTS.`);
      return;
    }
    console.log(`Pass check: write p95 ${check.loaded.toFixed(2)} ms with ${GUEST_CHECK_AT} guests, ${check.baseline.toFixed(2)} ms with none: ${check.ratio.toFixed(2)}x (limit ${GUEST_CHECK_RATIO}x)`);
    expect(check.passed, `write p95 with ${GUEST_CHECK_AT} guests within ${GUEST_CHECK_RATIO}x of none`).to.equal(true);
  });
});
