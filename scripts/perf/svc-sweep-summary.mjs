#!/usr/bin/env node
// Summary and fits of a multi-user executor sweep (scripts/svc-sweep.sh):
//   node scripts/perf/svc-sweep-summary.mjs <out-dir> [--json]
// Reads <out-dir>/<point>/run<k>/<point>.json, prints per point the median [min, max] over its runs,
// then least-squares fits over the per-point medians:
//   settled RSS (MiB) = base + a*members + b*open perspectives + c*links
//   idle CPU (% of one core) = d*members
//   loaded CPU, write p95 and read p95 against rounds per second (active members x round rate)

import { readdirSync, readFileSync, existsSync } from "node:fs";
import path from "node:path";

export const median = (xs) => {
  const s = [...xs].sort((a, b) => a - b);
  const m = Math.floor(s.length / 2);
  return s.length % 2 ? s[m] : (s[m - 1] + s[m]) / 2;
};

/** The numbers of one run file that the tables and fits use. */
export function flatten(run) {
  const get = (o, p) => p.split(".").reduce((a, k) => (a == null ? undefined : a[k]), o);
  const t = run.topology;
  return {
    members: t.tenants,
    perspectivesPerMember: t.perspectivesPerTenant,
    links: run.linksPerPerspective,
    active: t.activeShare,
    openPerspectives: run.openPerspectives,
    totalLinks: run.totalLinks,
    readyS: get(run, "readyMs") / 1000,
    seedS: get(run, "seedMs") / 1000,
    bootedRss: get(run, "booted.rssMib"),
    settledRss: get(run, "settled.rssMib"),
    peakRss: get(run, "peak.rssMib"),
    threads: get(run, "peak.threads"),
    idleCpu: get(run, "idleCpuPct"),
    loadCpu: get(run, "load.cpuPct"),
    activeMembers: get(run, "load.activeMembers"),
    roundsPerS: get(run, "load.roundsPerSecond"),
    readP50: get(run, "calls.read.p50"),
    readP95: get(run, "calls.read.p95"),
    writeP50: get(run, "calls.write.p50"),
    writeP95: get(run, "calls.write.p95"),
    subP95: get(run, "calls.subscribe.p95"),
    failures: ["read", "write", "subscribe"].reduce((n, c) => n + (get(run, `calls.failures.${c}`) ?? 0), 0),
    diskMb: get(run, "sizeAfterStop.apparent") / 2 ** 20,
    diskOnDiskMb: get(run, "sizeAfterStop.onDisk") / 2 ** 20,
    listenMs: get(run, "restart.listenMs"),
    unlockMs: get(run, "restart.unlockMs"),
    restartAllMs: get(run, "restart.allTenantsMs"),
    restartAnswered: get(run, "restart.tenantsAnswered"),
    rssAfterRestart: get(run, "restart.rssMibAfter"),
    load1: get(run, "machineAtStart.loadavg.0"),
    error: run.error,
    ceiling: run.ceiling,
  };
}

/** Ordinary least squares: coefficients of y = X b, by the normal equations (Gauss-Jordan). */
export function ols(rows, ys) {
  const k = rows[0].length;
  const a = Array.from({ length: k }, (_, i) => Array.from({ length: k + 1 }, (_, j) => (j < k ? rows.reduce((s, r) => s + r[i] * r[j], 0) : rows.reduce((s, r, n) => s + r[i] * ys[n], 0))));
  for (let i = 0; i < k; i++) {
    let p = i;
    for (let r = i + 1; r < k; r++) if (Math.abs(a[r][i]) > Math.abs(a[p][i])) p = r;
    [a[i], a[p]] = [a[p], a[i]];
    if (Math.abs(a[i][i]) < 1e-12) throw new Error("the factors are collinear: the fit has no unique answer");
    for (let r = 0; r < k; r++) {
      if (r === i) continue;
      const f = a[r][i] / a[i][i];
      for (let c = i; c <= k; c++) a[r][c] -= f * a[i][c];
    }
  }
  const coef = a.map((row, i) => row[k] / row[i]);
  const pred = rows.map((r) => r.reduce((s, x, i) => s + x * coef[i], 0));
  const mean = ys.reduce((s, y) => s + y, 0) / ys.length;
  const ssRes = ys.reduce((s, y, i) => s + (y - pred[i]) ** 2, 0);
  const ssTot = ys.reduce((s, y) => s + (y - mean) ** 2, 0);
  const maxRelErr = Math.max(...ys.map((y, i) => Math.abs(y - pred[i]) / Math.abs(y)));
  return { coef, r2: ssTot === 0 ? 1 : 1 - ssRes / ssTot, maxRelErr, pred };
}

function load(dir) {
  const points = new Map();
  for (const point of readdirSync(dir, { withFileTypes: true }).filter((d) => d.isDirectory()).map((d) => d.name)) {
    const runs = [];
    for (const run of readdirSync(path.join(dir, point)).sort()) {
      const file = path.join(dir, point, run, `${point}.json`);
      if (existsSync(file)) runs.push(flatten(JSON.parse(readFileSync(file, "utf8"))));
    }
    if (runs.length) points.set(point, runs);
  }
  return points;
}

const fmt = (x, d = 1) => (x === undefined || x === null || Number.isNaN(x) ? "n/a" : Number(x).toFixed(d));
const cell = (runs, key, d = 1) => {
  const xs = runs.map((r) => r[key]).filter((x) => typeof x === "number" && !Number.isNaN(x));
  if (!xs.length) return "n/a";
  return xs.length === 1 ? fmt(xs[0], d) : `${fmt(median(xs), d)} [${fmt(Math.min(...xs), d)}, ${fmt(Math.max(...xs), d)}]`;
};

export function summarise(points) {
  const med = (runs, key) => median(runs.map((r) => r[key]).filter((x) => typeof x === "number" && !Number.isNaN(x)));
  const rows = [...points.entries()].map(([name, runs]) => ({ name, runs, m: Object.fromEntries(Object.keys(runs[0]).map((k) => [k, typeof runs[0][k] === "number" ? med(runs, k) : runs[0][k]])) }));
  return rows;
}

function main() {
  const dir = process.argv[2];
  if (!dir) throw new Error("usage: svc-sweep-summary.mjs <out-dir> [--json]");
  const rows = summarise(load(dir));
  const out = [];
  out.push("| point | runs | members | persp | links | active | settled RSS MiB | peak RSS MiB | threads | idle CPU % | load CPU % | read p50 / p95 ms | write p50 / p95 ms | disk MiB | restart listen / unlock / all ms | answered | failed calls | load1 |");
  out.push("|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|");
  for (const { name, runs, m } of rows) {
    out.push(`| ${name} | ${runs.length} | ${m.members} | ${m.perspectivesPerMember} | ${m.links} | ${m.active} | ${cell(runs, "settledRss", 0)} | ${cell(runs, "peakRss", 0)} | ${cell(runs, "threads", 0)} | ${cell(runs, "idleCpu")} | ${cell(runs, "loadCpu")} | ${cell(runs, "readP50", 2)} / ${cell(runs, "readP95", 2)} | ${cell(runs, "writeP50", 1)} / ${cell(runs, "writeP95", 1)} | ${cell(runs, "diskMb", 0)} | ${cell(runs, "listenMs", 0)} / ${cell(runs, "unlockMs", 0)} / ${cell(runs, "restartAllMs", 0)} | ${runs.map((r) => `${r.restartAnswered}`).join(",")} | ${runs.reduce((s, r) => s + r.failures, 0)} | ${cell(runs, "load1")} |`);
  }
  const good = rows.filter((r) => r.m.settledRss > 0 && !r.m.error?.startsWith?.("rss"));
  try {
    const fit = ols(good.map((r) => [1, r.m.members, r.m.openPerspectives, r.m.totalLinks]), good.map((r) => r.m.settledRss));
    out.push("", `RSS fit over ${good.length} points: settled RSS MiB = ${fmt(fit.coef[0])} + ${fmt(fit.coef[1], 3)}*members + ${fmt(fit.coef[2], 3)}*perspectives + ${fmt(fit.coef[3] * 1024, 3)} KiB*links; R2 ${fmt(fit.r2, 4)}, worst point off by ${fmt(fit.maxRelErr * 100)} %`);
    const fit2 = ols(good.map((r) => [1, r.m.members, r.m.openPerspectives, r.m.totalLinks]), good.map((r) => r.m.peakRss));
    out.push(`Peak RSS fit: ${fmt(fit2.coef[0])} + ${fmt(fit2.coef[1], 3)}*members + ${fmt(fit2.coef[2], 3)}*perspectives + ${fmt(fit2.coef[3] * 1024, 3)} KiB*links; R2 ${fmt(fit2.r2, 4)}`);
    const idle = ols(good.map((r) => [r.m.members]), good.map((r) => r.m.idleCpu));
    out.push(`Idle CPU fit (through the origin): ${fmt(idle.coef[0], 3)} % per member; R2 ${fmt(idle.r2, 3)}`);
    const idle2 = ols(good.map((r) => [1, r.m.members, r.m.openPerspectives]), good.map((r) => r.m.idleCpu));
    out.push(`Idle CPU fit (intercept, members, perspectives): ${fmt(idle2.coef[0], 2)} + ${fmt(idle2.coef[1], 3)}*members + ${fmt(idle2.coef[2], 4)}*perspectives; R2 ${fmt(idle2.r2, 3)}`);
    for (const [key, label] of [["loadCpu", "loaded CPU %"], ["writeP95", "write p95 ms"], ["readP95", "read p95 ms"]]) {
      const f = ols(good.map((r) => [1, r.m.roundsPerS]), good.map((r) => r.m[key]));
      out.push(`${label} = ${fmt(f.coef[0], 2)} + ${fmt(f.coef[1], 3)} * rounds per second; R2 ${fmt(f.r2, 3)}`);
    }
  } catch (e) {
    out.push("", `fit failed: ${e.message}`);
  }
  console.log(out.join("\n"));
  if (process.argv.includes("--json")) console.log(JSON.stringify(rows.map((r) => ({ point: r.name, runs: r.runs })), null, 1));
}

if (import.meta.url === `file://${process.argv[1]}`) main();
