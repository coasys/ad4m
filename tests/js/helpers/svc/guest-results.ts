/**
 * The numbers of a svc-guest-load run (tests/svc-guest-load.test.ts) as the history's metrics, in
 * the shape of `svc-scale.json` (`{metrics: [{metric, value, unit, better, params}]}`). No
 * executor, no clock: `svc-guest-load.unit.test.ts` tests it.
 *
 * Each guest count runs several times. `aggregateRuns` gives the median of each number as the
 * metric, and its smallest and largest value as `<metric>.min` and `<metric>.max`, so the spread
 * is in the file.
 */

import { median, percentile, writeResultsFile, type HistoryMetric } from "../agent-scale.js";
import type { CallClass, CallLog } from "./tenants";
import type { GuestCounters } from "./guest-load";
import type { ServerWindowResult } from "./link-server-probe";

export const GUEST_RESULTS_FILE = "svc-guest-load.json";
/** The pass check: write p95 with `GUEST_CHECK_AT` guests is at most this times the p95 with none. */
export const GUEST_CHECK_RATIO = 1.5;
export const GUEST_CHECK_AT = 50;

/** One number of a run with its unit. */
export interface Value {
  value: number;
  unit: string;
}

/** What one run measured. */
export interface GuestRunNumbers {
  guests: number;
  tenants: number;
  /** The paid tenants' calls in the load window. */
  calls: CallLog;
  /** The link server over the load window. */
  server: ServerWindowResult;
  /** What the guests sent and received in the load window. */
  guestWindow: GuestCounters;
  /** What the guests sent and received while they joined (everything before the window). */
  guestJoin: GuestCounters;
  /** The link server's open connections before the guests joined (the tenants' own). */
  connectionsBeforeGuests: number;
  /** The time each guest took to join, in ms. */
  joinMs: number[];
  /** The load window in seconds. */
  seconds: number;
}

/** The numbers of one run, by name. */
export function runValues(n: GuestRunNumbers): Record<string, Value> {
  const out: Record<string, Value> = {};
  const put = (name: string, value: number, unit: string) => {
    if (Number.isFinite(value)) out[name] = { value, unit };
  };
  for (const cls of ["write", "read", "subscribe"] as CallClass[]) {
    const ms = n.calls.ms[cls];
    put(`tenant.${cls}.calls`, ms.length, "count");
    put(`tenant.${cls}.failures`, n.calls.failures[cls], "count");
    for (const p of [50, 95, 99]) put(`tenant.${cls}_ms.p${p}`, percentile(ms, p), "ms");
  }
  const s = n.server;
  put("link_server.cpu_pct", s.cpuPct, "%");
  put("link_server.rss_mib.start", s.rssMibStart, "MiB");
  put("link_server.rss_mib.peak", s.rssMibPeak, "MiB");
  put("link_server.connections.start", s.connectionsStart, "count");
  put("link_server.connections.peak", s.connectionsPeak, "count");
  put("link_server.requests_per_sec", s.requestsPerSec, "req/s");
  put("link_server.requests.auth", s.requests.byRoute.auth, "count");
  put("link_server.requests.commit", s.requests.byRoute.commit, "count");
  put("link_server.requests.sync", s.requests.byRoute.sync, "count");
  put("link_server.requests.render", s.requests.byRoute.render, "count");
  put("link_server.requests.client_errors", s.requests.clientErrors, "count");
  put("link_server.requests.server_errors", s.requests.serverErrors, "count");
  put("link_server.read_bytes_per_sec", s.readBytesPerSec, "B/s");
  put("link_server.write_bytes_per_sec", s.writeBytesPerSec, "B/s");
  if (n.guests > 0) {
    const w = n.guestWindow;
    put("guest.window.http_requests_per_sec_per_guest", w.httpRequests / n.seconds / n.guests, "req/s");
    put("guest.window.ws_messages_in_per_sec_per_guest", w.wsMessagesIn / n.seconds / n.guests, "msg/s");
    put("guest.window.ws_messages_out_per_sec_per_guest", w.wsMessagesOut / n.seconds / n.guests, "msg/s");
    put("guest.window.bytes_in_per_sec_per_guest", (w.httpBytesIn + w.wsBytesIn) / n.seconds / n.guests, "B/s");
    put("guest.window.bytes_out_per_sec_per_guest", (w.httpBytesOut + w.wsBytesOut) / n.seconds / n.guests, "B/s");
    put("guest.window.diffs_per_guest", w.diffs / n.guests, "count");
    const j = n.guestJoin;
    put("guest.join.http_requests_per_guest", j.httpRequests / n.guests, "count");
    put("guest.join.connections_per_guest", j.connectionsOpened / n.guests, "count");
    put("guest.join.bytes_in_per_guest", (j.httpBytesIn + j.wsBytesIn) / n.guests, "B");
    put("guest.join.bytes_out_per_guest", (j.httpBytesOut + j.wsBytesOut) / n.guests, "B");
    for (const p of [50, 95]) put(`guest.join_ms.p${p}`, percentile(n.joinMs, p), "ms");
    put("guest.open_connections_per_guest", (s.connectionsStart - n.connectionsBeforeGuests) / n.guests, "count");
  }
  return out;
}

/**
 * The history metrics of the runs of one guest count: for each number, the median over the runs,
 * and its `.min` and `.max`. A number a run lacks is left out of the runs it lacks it in.
 */
export function aggregateRuns(runs: readonly Record<string, Value>[], guests: number, tenants: number): HistoryMetric[] {
  const names = new Set(runs.flatMap((r) => Object.keys(r)));
  const params = { guests, tenants, runs: runs.length };
  const out: HistoryMetric[] = [];
  for (const name of names) {
    const present = runs.filter((r) => name in r);
    const values = present.map((r) => r[name].value);
    const unit = present[0][name].unit;
    const put = (suffix: string, value: number) => out.push({ metric: `svc_guest_load.${name}${suffix}`, value, unit, better: "lower", params });
    put("", median(values));
    put(".min", Math.min(...values));
    put(".max", Math.max(...values));
  }
  return out;
}

/** A median metric of the aggregate, by name and guest count. */
export function medianOf(metrics: readonly HistoryMetric[], guests: number, name: string): number | undefined {
  return metrics.find((m) => m.metric === `svc_guest_load.${name}` && m.params.guests === guests)?.value;
}

/** The result of the pass check. */
export interface GuestCheck {
  baseline: number;
  loaded: number;
  ratio: number;
  passed: boolean;
}

/** Whether the paid tenants' write p95 with `GUEST_CHECK_AT` guests is within `GUEST_CHECK_RATIO` times that with none. */
export function guestCheck(metrics: readonly HistoryMetric[]): GuestCheck | null {
  const baseline = medianOf(metrics, 0, "tenant.write_ms.p95");
  const loaded = medianOf(metrics, GUEST_CHECK_AT, "tenant.write_ms.p95");
  if (baseline === undefined || loaded === undefined) return null;
  return { baseline, loaded, ratio: loaded / baseline, passed: loaded <= baseline * GUEST_CHECK_RATIO };
}

/**
 * A tenant's write returns when the executor has it, not when the link server has it. A guest
 * count where the link server got fewer than half the commits of the 0-guest run means the tenants
 * stopped replicating (for example the server's per-JWT rate limit), and their write latency says
 * nothing about the server. Returns the reason, or null.
 */
export function guestsStalled(metrics: readonly HistoryMetric[]): string | null {
  const base = medianOf(metrics, 0, "link_server.requests.commit");
  if (base === undefined || base === 0) return null;
  const counts = [...new Set(metrics.map((m) => Number(m.params.guests)))].filter((g) => g > 0).sort((a, b) => a - b);
  for (const g of counts) {
    const commits = medianOf(metrics, g, "link_server.requests.commit");
    if (commits !== undefined && commits < base / 2) return `${commits} commits in the window with ${g} guests, ${base} with none`;
  }
  return null;
}

/** Writes `<dir>/svc-guest-load.json`; returns its path. */
export function writeGuestResults(dir: string, metrics: HistoryMetric[]): string {
  return writeResultsFile(dir, GUEST_RESULTS_FILE, metrics);
}

/** The table of the aggregate: one row per number, one column per guest count (median, then min to max). */
export function formatGuestTable(metrics: readonly HistoryMetric[]): string {
  const counts = [...new Set(metrics.map((m) => Number(m.params.guests)))].sort((a, b) => a - b);
  const names = [...new Set(metrics.filter((m) => !/\.(min|max)$/.test(m.metric)).map((m) => m.metric.replace(/^svc_guest_load\./, "")))];
  const fmt = (v: number | undefined) => (v === undefined ? "-" : Number.isInteger(v) ? String(v) : v.toFixed(2));
  const cell = (name: string, guests: number) => {
    const at = (suffix: string) => metrics.find((m) => m.metric === `svc_guest_load.${name}${suffix}` && m.params.guests === guests)?.value;
    const med = at("");
    return med === undefined ? "-" : `${fmt(med)} (${fmt(at(".min"))}-${fmt(at(".max"))})`;
  };
  const w = Math.max(...names.map((n) => n.length));
  const header = `${"metric".padEnd(w)}  ${counts.map((c) => `${c} guests`.padStart(26)).join("")}`;
  return [header, ...names.map((n) => `${n.padEnd(w)}  ${counts.map((c) => cell(n, c).padStart(26)).join("")}`)].join("\n");
}
