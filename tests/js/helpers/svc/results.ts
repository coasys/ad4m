/**
 * The numbers of a svc-scale run as the history's metrics (plan section 8.2), in the shape of
 * `agent-scale.json` (`{metrics: [{metric, value, unit, better, params}]}`, helpers/agent-scale.ts).
 * No executor, no clock: `svc-scale.unit.test.ts` tests it.
 *
 * Names have no prefix; the file adds `svc_scale.`. Every metric carries the topology as params,
 * so a run with another tenant count, isolation or Holochain setting is a series of its own.
 */

import { percentile, writeResultsFile, type HistoryMetric } from "../agent-scale.js";
import type { Topology } from "./topology";
import { type CallClass, type CallLog } from "./tenants";
import type { ProcSample } from "./topology";

export const RESULTS_FILE = "svc-scale.json";

/** What the run measured; `buildMetrics` turns it into history metrics. */
export interface RunNumbers {
  readyMs: number;
  /** Right after every tenant answered a call, before any perspective. */
  booted: ProcSample;
  /** After the tenants opened their perspectives and wrote their links; the executors had settled. */
  seeded: ProcSample;
  idleCpuPct: number;
  /** The peak of the load window. */
  load: ProcSample;
  loadRounds: number;
  activeTenants: number;
  calls: CallLog;
}

/** The params every metric of the run carries. */
export function runParams(t: Topology): Record<string, number | string> {
  return {
    topology: t.topology,
    isolation: t.isolation,
    holochain: t.holochain ? "on" : "off",
    tenants: t.tenants,
    perspectives: t.perspectivesPerTenant,
    active_share: t.activeShare,
  };
}

export function buildMetrics(t: Topology, n: RunNumbers): HistoryMetric[] {
  const params = runParams(t);
  const out: HistoryMetric[] = [];
  const put = (metric: string, value: number | null, unit: string) => {
    if (value === null || !Number.isFinite(value)) return;
    out.push({ metric: `svc_scale.${metric}`, value, unit, better: "lower", params });
  };
  const proc = (stage: string, s: ProcSample) => {
    put(`${stage}.rss_mib`, s.rssMib, "MiB");
    put(`${stage}.rss_per_tenant_mib`, s.rssMib / t.tenants, "MiB");
    put(`${stage}.threads`, s.threads, "count");
    put(`${stage}.threads_per_tenant`, s.threads / t.tenants, "count");
    // Null without root: not recorded, never 0.
    put(`${stage}.fds`, s.fds, "count");
    put(`${stage}.fds_per_tenant`, s.fds === null ? null : s.fds / t.tenants, "count");
    put(`${stage}.fd_table`, s.fdTable, "count");
  };
  put("start.ready_ms", n.readyMs, "ms");
  put("start.ready_ms_per_tenant", n.readyMs / t.tenants, "ms");
  proc("booted", n.booted);
  proc("seeded", n.seeded);
  proc("load", n.load);
  put("idle.cpu_pct", n.idleCpuPct, "%");
  put("load.rss_fraction_of_node", n.load.rssMib / t.nodeMemoryMb, "ratio");
  put("load.rounds", n.loadRounds, "count");
  put("load.active_tenants", n.activeTenants, "count");
  for (const cls of ["read", "write", "subscribe"] as CallClass[]) {
    const ms = n.calls.ms[cls];
    put(`${cls}.calls`, ms.length, "count");
    put(`${cls}.failures`, n.calls.failures[cls], "count");
    for (const p of [50, 95, 99]) put(`${cls}_ms.p${p}`, percentile(ms, p), "ms");
  }
  return out;
}

/** Writes `<dir>/svc-scale.json`; returns its path. */
export function writeSvcResults(dir: string, t: Topology, n: RunNumbers): string {
  return writeResultsFile(dir, RESULTS_FILE, buildMetrics(t, n));
}

/** The table of one run: metric, value, unit. */
export function formatRun(metrics: readonly HistoryMetric[]): string {
  const rows = metrics.map((m) => [m.metric.replace(/^svc_scale\./, ""), Number.isInteger(m.value) ? String(m.value) : m.value.toFixed(2), m.unit]);
  const w = Math.max(...rows.map((r) => r[0].length));
  return rows.map((r) => `${r[0].padEnd(w)}  ${r[1].padStart(10)}  ${r[2]}`).join("\n");
}
