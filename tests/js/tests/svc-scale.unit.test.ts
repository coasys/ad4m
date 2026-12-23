// Unit tests of the svc-scale harness that need no executor: the topology reader, the topologies
// that are not built yet, the metrics a run writes and the shape of the results file.

import * as chai from "chai";
import { mkdtempSync, readFileSync } from "node:fs";
import os from "node:os";
import path from "node:path";
import { DEFAULT_TOPOLOGY, activeCount, parseTopology, planSharedSpaces, startTopology } from "../helpers/svc/topology";
import { newCallLog } from "../helpers/svc/tenants";
import { buildMetrics, writeSvcResults, type RunNumbers } from "../helpers/svc/results";

const expect = chai.expect;

const sample = (fds: number | null) => ({ rssMib: 1000, threads: 400, fds, fdTable: 512, cpuTicks: 0 });
const numbers = (fds: number | null): RunNumbers => {
  const calls = newCallLog();
  calls.ms.write.push(10, 20, 30, 40);
  calls.ms.read.push(1, 2);
  calls.ms.subscribe.push(5);
  return { readyMs: 5000, booted: sample(fds), seeded: sample(fds), idleCpuPct: 3, load: sample(fds), loadRounds: 12, activeTenants: 1, calls };
};

describe("svc-scale topology reader", () => {
  it("takes the defaults for a missing key", () => {
    expect(parseTopology("{}")).to.deep.equal(DEFAULT_TOPOLOGY);
    const t = parseTopology('{"tenants": 50, "isolation": "shared-process"}');
    expect(t.tenants).to.equal(50);
    expect(t.isolation).to.equal("shared-process");
    expect(t.perspectivesPerTenant).to.equal(5);
  });

  it("reads the plan's example file", () => {
    const t = parseTopology(JSON.stringify({
      topology: "single", gateways: 1, nodes: 1, nodeMemoryMb: 16384, tenants: 50, activeShare: 0.1,
      perspectivesPerTenant: 5, holochain: false, isolation: "process-per-tenant",
      sharedSpaces: { spaces: 5, membersEach: 10 }, durationSecs: 600,
    }));
    expect(t.tenants).to.equal(50);
    expect(t.sharedSpaces).to.deep.equal({ spaces: 5, membersEach: 10 });
    expect(t.durationSecs).to.equal(600);
  });

  it("refuses what it cannot run as a typo, not as another topology", () => {
    expect(() => parseTopology("not json")).to.throw("not JSON");
    expect(() => parseTopology("[]")).to.throw("one JSON object");
    expect(() => parseTopology('{"tennants": 5}')).to.throw("topology.tennants: unknown key");
    expect(() => parseTopology('{"tenants": 0}')).to.throw("topology.tenants");
    expect(() => parseTopology('{"tenants": 2.5}')).to.throw("topology.tenants");
    expect(() => parseTopology('{"activeShare": 1.5}')).to.throw("topology.activeShare");
    expect(() => parseTopology('{"isolation": "container"}')).to.throw("topology.isolation");
    expect(() => parseTopology('{"topology": "ring"}')).to.throw("topology.topology");
    expect(() => parseTopology('{"holochain": "yes"}')).to.throw("topology.holochain");
    expect(() => parseTopology('{"holochain": true, "isolation": "shared-process"}')).to.throw("shared-process");
    expect(() => parseTopology('{"sharedSpaces": {"rooms": 1}}')).to.throw("topology.sharedSpaces.rooms");
  });

  it("counts the active tenants: the share, at least one", () => {
    expect(activeCount(parseTopology('{"tenants": 50, "activeShare": 0.1}'))).to.equal(5);
    expect(activeCount(parseTopology('{"tenants": 3, "activeShare": 0.1}'))).to.equal(1);
    expect(activeCount(parseTopology('{"tenants": 3, "activeShare": 0}'))).to.equal(1);
  });

  for (const kind of ["one-node", "multi-node"]) {
    it(`fails ${kind} with a "not built yet" error before it starts a process`, async () => {
      const t = parseTopology(JSON.stringify({ topology: kind }));
      let error: Error | null = null;
      await startTopology(t, "unit").catch((e: Error) => (error = e));
      expect(error, "startTopology rejects").to.not.equal(null);
      expect(error!.message).to.contain(`"${kind}" is not built yet`);
    });
  }

  it("plans shared spaces: membersEach tenants in a row per space, wrapping round, the first publishes", () => {
    expect(planSharedSpaces(parseTopology('{"tenants": 10}'))).to.deep.equal([]);
    expect(planSharedSpaces(parseTopology('{"tenants": 10, "sharedSpaces": {"spaces": 1, "membersEach": 10}}'))).to.deep.equal([[0, 1, 2, 3, 4, 5, 6, 7, 8, 9]]);
    expect(planSharedSpaces(parseTopology('{"tenants": 5, "sharedSpaces": {"spaces": 3, "membersEach": 2}}'))).to.deep.equal([[0, 1], [2, 3], [4, 0]]);
  });

  it("refuses a shared-space plan it cannot run before it starts a process", async () => {
    const sharedProcess = parseTopology('{"isolation": "shared-process", "sharedSpaces": {"spaces": 2, "membersEach": 3}}');
    expect(() => planSharedSpaces(sharedProcess)).to.throw("need isolation \"process-per-tenant\"");
    const tooMany = parseTopology('{"tenants": 3, "sharedSpaces": {"spaces": 1, "membersEach": 4}}');
    expect(() => planSharedSpaces(tooMany)).to.throw("topology.sharedSpaces.membersEach: 4 is not in [1, 3]");
    const none = parseTopology('{"sharedSpaces": {"spaces": 1, "membersEach": 0}}');
    expect(() => planSharedSpaces(none)).to.throw("membersEach");
    for (const t of [sharedProcess, tooMany, none]) {
      let error: Error | null = null;
      await startTopology(t, "unit").catch((e: Error) => (error = e));
      expect(error, "startTopology rejects").to.not.equal(null);
      expect(error!.message).to.contain("topology.sharedSpaces");
    }
  });
});

describe("svc-scale results", () => {
  it("writes the history's shape with the topology as params", () => {
    const dir = mkdtempSync(path.join(os.tmpdir(), "svc-scale-unit-"));
    const t = parseTopology('{"tenants": 10, "isolation": "shared-process"}');
    const file = writeSvcResults(dir, t, numbers(200));
    expect(path.basename(file)).to.equal("svc-scale.json");
    const { metrics } = JSON.parse(readFileSync(file, "utf8"));
    const by = (name: string) => metrics.find((m: { metric: string }) => m.metric === `svc_scale.${name}`);
    expect(by("booted.rss_per_tenant_mib").value).to.equal(100);
    expect(by("booted.rss_per_tenant_mib").params).to.deep.equal({
      topology: "single", isolation: "shared-process", holochain: "off", tenants: 10, perspectives: 5, active_share: 0.1,
    });
    expect(by("booted.fds_per_tenant").value).to.equal(20);
    expect(by("write_ms.p50").value).to.equal(20);
    expect(by("write_ms.p95").value).to.equal(40);
    expect(by("write.calls").value).to.equal(4);
    expect(by("read.failures").value).to.equal(0);
    expect(by("load.rss_fraction_of_node").value).to.be.closeTo(1000 / 16384, 1e-9);
    for (const m of metrics) expect(m.better).to.equal("lower");
  });

  it("leaves out the fds it could not read, instead of recording 0", () => {
    const names = buildMetrics(parseTopology("{}"), numbers(null)).map((m) => m.metric);
    expect(names).to.not.include("svc_scale.booted.fds");
    expect(names).to.not.include("svc_scale.load.fds_per_tenant");
    expect(names).to.include("svc_scale.booted.fd_table");
  });
});
