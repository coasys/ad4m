/**
 * Svc sweep, remote peer: links cross Holochain between the multi-user host and a second executor.
 * One multi-user host with Holochain (N members, one shared space that every member joins), plus a
 * single-user executor (Holochain on) that joins the same neighbourhood and writes. The remote
 * executor starts with the host's identity-store settings, so it can check the host members' keys
 * (without the store's key logs it drops every host member's link as `invalid:notListed`).
 *
 * The load window lasts SVC_SWEEP_REMOTE_LOAD_SECS. In it the active share of the host members
 * writes rounds into the shared space (as in svc-sweep.test.ts) while the remote node writes one
 * link every SVC_SWEEP_REMOTE_GAP_MS. The point records:
 *  - the host's CPU in slices of SVC_SWEEP_SLICE_SECS (default 30) through the window;
 *  - for each remote link, the time from the write call to `link-added` at each of K host members;
 *  - whether the host members' links reach the remote node (count held there against written).
 *
 * Topology from `SVC_TOPOLOGY` (shared-process, one shared space); SVC_SWEEP_HOLOCHAIN must be 1.
 * Knobs: SVC_SWEEP_REMOTE_GAP_MS (default 2000), SVC_SWEEP_REMOTE_WATCHERS (K, default 20),
 * SVC_SWEEP_REMOTE_TIMEOUT_MS (wait for the last link, default 120000), SVC_SWEEP_THINK_MS (the host
 * members' pause between rounds, default as in svc-sweep). Writes `$PERF_RESULTS_DIR/<SVC_SWEEP_POINT>.json`.
 */

import * as chai from "chai";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { rmSync } from "node:fs";
import { Ad4mClient, Link, LinkQuery, type PerspectiveProxy } from "@coasys/ad4m";
import { baseUrl, executorDataPath, gracefulShutdown, pollUntil, startExecutor } from "../utils/utils";
import { deregisterPorts, getFreePorts, registerPorts } from "../helpers/ports.js";
import { cpuPercent, percentile } from "../helpers/agent-scale.js";
import { activeCount, parseTopology, readTopology, sampleProcs, type Topology } from "../helpers/svc/topology";
import { TenantDriver, countOf, newCallLog, runLoad } from "../helpers/svc/tenants";
import { setupSharedSpaces } from "../helpers/svc/shared";
import { startSweepHost, writePoint, type SweepHost } from "../helpers/svc/sweep";

const expect = chai.expect;
const __dirname = path.dirname(fileURLToPath(import.meta.url));
const BOOTSTRAP_SEED = path.join(__dirname, "..", "bootstrapSeed.json");
const POINT = process.env.SVC_SWEEP_POINT ?? "remote";
const LINKS = Number(process.env.SVC_SWEEP_LINKS ?? 50);
const GAP_MS = Number(process.env.SVC_SWEEP_REMOTE_GAP_MS ?? 2000);
const WATCHERS = Number(process.env.SVC_SWEEP_REMOTE_WATCHERS ?? 20);
const TIMEOUT_MS = Number(process.env.SVC_SWEEP_REMOTE_TIMEOUT_MS ?? 120_000);
const THINK_MS = Number(process.env.SVC_SWEEP_THINK_MS ?? 200);
const NO_REMOTE = process.env.SVC_SWEEP_REMOTE_OFF === "1";
const SLICE_SECS = Number(process.env.SVC_SWEEP_SLICE_SECS ?? 30);
const TRACE = process.env.SVC_SWEEP_REMOTE_TRACE === "1";
const CLOCK_TICKS_PER_SECOND = 100;
const READY = ["LINK_LANGUAGE_INSTALLED_BUT_NOT_SYNCED", "SYNCED"];

const topology: Topology = process.env.SVC_TOPOLOGY ? readTopology(process.env.SVC_TOPOLOGY) : parseTopology('{"isolation":"shared-process"}');

const stats = (ms: number[]) => ({ n: ms.length, p50: percentile(ms, 50), p95: percentile(ms, 95), p99: percentile(ms, 99), max: ms.length ? Math.max(...ms) : NaN });

describe("Svc sweep: remote peer over Holochain", function () {
  let host: SweepHost | null = null;
  let remote: Awaited<ReturnType<typeof startExecutor>> | null = null;
  let remotePorts: number[] = [];
  const remoteLogical = path.join(__dirname, "..", "tst-tmp", "agents", `svc-sweep-remote-${process.pid}`);

  after(async () => {
    await gracefulShutdown(remote, "remote executor", 60_000);
    if (remotePorts.length) deregisterPorts(remotePorts);
    rmSync(executorDataPath(remoteLogical), { recursive: true, force: true });
    rmSync(remoteLogical, { force: true });
    await host?.stop();
  });

  it(`point ${POINT}: ${topology.tenants} members, remote node writes for ${topology.durationSecs} s`, async function () {
    this.timeout(2 * 60 * 60_000);
    if (process.env.SVC_SWEEP_HOLOCHAIN !== "1") throw new Error("svc-sweep-remote needs SVC_SWEEP_HOLOCHAIN=1");
    if (topology.sharedSpaces.spaces !== 1) throw new Error("svc-sweep-remote needs exactly one shared space");
    const body: Record<string, unknown> = { point: POINT, topology, watchers: WATCHERS, gapMs: GAP_MS, thinkMs: THINK_MS, error: null };
    try {
      host = await startSweepHost(topology, `svc-sweep-${POINT}-${process.pid}`, 8);
      const hostPid = host.pid();
      body.readyMs = host.readyMs;
      const drivers = host.tenants.map((t, i) => new TenantDriver({ label: t.label, client: t.client }, i, false));
      const shared = await setupSharedSpaces(drivers, 1, LINKS, 8, host.linkLanguage);
      body.shared = { ...shared, joinMs: stats(shared.joinMs), publishMs: stats(shared.publishMs) };
      const space = (d: TenantDriver) => d.perspectives[d.perspectives.length - 1];

      // The active host members write into the shared space and wait for their own events.
      const active = drivers.slice(0, activeCount(topology));
      for (const d of active) d.watchOpen([space(d)]);

      // K host members watch the space; `arrived.get(marker)[k]` is when member k heard the link.
      const arrived = new Map<string, number[]>();
      const watchers = Math.min(WATCHERS, drivers.length);
      for (let k = 0; k < watchers; k++) {
        const member = space(drivers[k]);
        drivers[k].handle.client.on("link-added", (event: { link: { data: { target: unknown } } }) => {
          const times = arrived.get(String(event.link.data.target));
          if (times) {
            times[k] = performance.now();
            if (TRACE && k === 0) console.log(`[svc-trace] ${new Date().toISOString()} link-added ${String(event.link.data.target)}`);
          }
        }, { perspective: member.uuid });
      }

      // The second executor: a single user, Holochain on, the host's identity store, the same local bootstrap and relay.
      // SVC_SWEEP_REMOTE_OFF=1 starts none: the control point, the same load with no peer.
      let remoteSpace: PerspectiveProxy | null = null;
      if (!NO_REMOTE) {
        const ports = await getFreePorts(3);
        remotePorts = ports;
        registerPorts(ports);
        remote = await startExecutor(remoteLogical, BOOTSTRAP_SEED, ports[0], ports[1], ports[2], false, undefined, undefined, undefined, undefined, false, undefined, undefined, true, true, host.identityEnv);
        const client = new Ad4mClient(baseUrl(ports[0]));
        await client.agent.generate("passphrase");
        const joinStart = performance.now();
        const joined = await client.neighbourhood.joinFromUrl(shared.urls[0]);
        const joinedSpace: PerspectiveProxy | null = await client.perspective.byUUID(joined.uuid);
        if (!joinedSpace) throw new Error("the remote node has no joined perspective");
        remoteSpace = joinedSpace;
        await pollUntil(async () => READY.includes(String((await client.perspective.byUUID(joined.uuid))?.state)), { timeoutMs: 300_000, intervalMs: 100, label: "the remote node's link language installed" });
        body.remoteJoinMs = performance.now() - joinStart;
        // The language elects the scribe (the only peer that may merge diverged chains) by DID order.
        body.dids = { remote: (await client.agent.me()).did, hostOwner: (await drivers[0].handle.client.agent.me()).did };

        // Wait until the remote node has pulled the owner's links, so its writes land in a joined space.
        const t0 = performance.now();
        await pollUntil(async () => (await joinedSpace.get(new LinkQuery({}))).length >= LINKS, { timeoutMs: 300_000, intervalMs: 200, label: "the remote node holds the owner's links" });
        body.remoteSyncMs = performance.now() - t0;
      }
      const peer = remoteSpace;

      // The load window: host members write rounds, the remote node writes one link every GAP_MS.
      const loadSecs = topology.durationSecs;
      const slices: number[] = [];
      let from = { ticks: sampleProcs([hostPid]).cpuTicks, at: performance.now() };
      const loadStart = from;
      const remotePid = remote ? remote.pid ?? null : null;
      const remoteTicks0 = remotePid ? sampleProcs([remotePid]).cpuTicks : 0;
      const sliceTimer = setInterval(() => {
        const now = { ticks: sampleProcs([hostPid]).cpuTicks, at: performance.now() };
        slices.push(cpuPercent(from.ticks, now.ticks, (now.at - from.at) / 1000, CLOCK_TICKS_PER_SECOND));
        from = now;
      }, SLICE_SECS * 1000);
      const wrote = new Map<string, number>();
      const returned = new Map<string, number>();
      let remoteWrites = 0;
      let writing = true;
      const remoteWriter = (async () => {
        while (writing && peer) {
          const marker = `literal://string:remote-${remoteWrites}`;
          arrived.set(marker, new Array<number>(watchers).fill(NaN));
          wrote.set(marker, performance.now());
          if (TRACE) console.log(`[svc-trace] ${new Date().toISOString()} write-call ${marker}`);
          await peer.add(new Link({ source: "svc-scale://remote/event", predicate: "svc-scale://has", target: marker }));
          returned.set(marker, performance.now());
          if (TRACE) console.log(`[svc-trace] ${new Date().toISOString()} write-returned ${marker}`);
          remoteWrites++;
          await new Promise((r) => setTimeout(r, GAP_MS));
        }
      })();
      const calls = newCallLog();
      const rounds = await runLoad(active, loadSecs, calls, THINK_MS);
      writing = false;
      await remoteWriter;
      clearInterval(sliceTimer);
      const loadSeconds = (performance.now() - loadStart.at) / 1000;
      body.load = {
        seconds: loadSeconds,
        activeMembers: active.length,
        rounds,
        remoteWrites,
        hostCpuPct: cpuPercent(loadStart.ticks, sampleProcs([hostPid]).cpuTicks, loadSeconds, CLOCK_TICKS_PER_SECOND),
        hostCpuSlicesPct: slices,
        remoteCpuPct: remotePid ? cpuPercent(remoteTicks0, sampleProcs([remotePid]).cpuTicks, loadSeconds, CLOCK_TICKS_PER_SECOND) : null,
        remoteRssMib: remotePid ? sampleProcs([remotePid]).rssMib : null,
        loadEndAfterFirstWriteMs: Math.round(performance.now() - Math.min(...wrote.values())),
      };

      // Remote to host: every watcher heard every remote link, or the bound passed; a link that never arrives is a result.
      const heard = () => [...arrived.values()].every((times) => times.every((t) => !Number.isNaN(t)));
      await pollUntil(async () => heard(), { timeoutMs: TIMEOUT_MS, intervalMs: 100, label: "every watcher heard every remote link" }).catch(() => {});
      const first: number[] = [];
      const each: number[] = [];
      let missing = 0;
      for (const [marker, times] of arrived) {
        const w = wrote.get(marker)!;
        const got = times.filter((t) => !Number.isNaN(t));
        missing += times.length - got.length;
        if (got.length) first.push(Math.min(...got) - w);
        for (const t of got) each.push(t - w);
      }
      // Per remote link, in ms from the first write: the write call, the call's return, the first host event (null: never).
      const t0Write = Math.min(...wrote.values());
      const perLink = [...arrived].map(([marker, times]) => {
        const got = times.filter((t) => !Number.isNaN(t));
        return [wrote.get(marker)! - t0Write, (returned.get(marker) ?? NaN) - t0Write, got.length ? Math.min(...got) - t0Write : null].map((v) => (v === null || Number.isNaN(v) ? null : Math.round(v)));
      });
      body.remoteToHost = {
        perLinkMs: perLink,
        latencyFirstMs: stats(first),
        latencyEachMs: stats(each),
        missingEvents: missing,
        linksHeardByAll: [...arrived.values()].filter((times) => times.every((t) => !Number.isNaN(t))).length,
      };

      // Host to remote: the host members' links in the shared space (the owner's seed, the rounds' batches and events) are held by the remote node.
      if (peer) {
        let hostWritten = LINKS;
        for (const d of active) hostWritten += d.written.get(space(d).uuid) ?? 0;
        // The executor counts the link expressions of the room. The store writes one reifier
        // (`rdf:reifies`) per link expression, keyed by author, source, predicate, target and time,
        // so the count is of link expressions, not of distinct triples. Reading the whole room
        // instead fails at 240k links or more (a reply of 100 MB or more closes the socket, and a
        // scan passes the 30 s deadline). The remote node's own writes are subtracted. The poll
        // runs every 10 s.
        const remoteHeld = async () =>
          countOf(await peer.querySparql("SELECT (COUNT(*) AS ?n) WHERE { ?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> ?t }", { timeoutMs: TIMEOUT_MS })) - remoteWrites;
        await pollUntil(async () => (await remoteHeld()) >= hostWritten, { timeoutMs: TIMEOUT_MS, intervalMs: 10_000, label: "the remote node holds every host link" }).catch(() => {});
        body.hostToRemote = { hostWritten, remoteHeld: await remoteHeld() };
      }
      body.hostRssMib = sampleProcs([hostPid]).rssMib;
      expect(missing, "link-added events that never arrived").to.equal(0);
    } catch (e) {
      body.error = (e as Error).message;
      throw e;
    } finally {
      if (process.env.PERF_RESULTS_DIR) console.log(`Wrote ${writePoint(process.env.PERF_RESULTS_DIR, POINT, body)}`);
      console.log(JSON.stringify(body));
    }
  });
});
