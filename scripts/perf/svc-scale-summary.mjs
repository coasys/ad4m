#!/usr/bin/env node
// Summarises the svc-scale.json files of several runs of one topology: median and the spread
// (min to max) of every metric. Usage: svc-scale-summary.mjs <results-root>
// <results-root>/<case>/run<k>/svc-scale.json -> a markdown table per case, one row per metric.
import { readdirSync, readFileSync, existsSync } from "node:fs";
import { join } from "node:path";
import { fmt, median } from "./lib.mjs";

/** `{metric: {unit, values: [...]}}` over the runs' files, in the first run's metric order. */
export function collect(files) {
  const by = new Map();
  for (const file of files) {
    for (const m of JSON.parse(readFileSync(file, "utf8")).metrics) {
      const name = m.metric.replace(/^svc_scale\./, "");
      if (!by.has(name)) by.set(name, { unit: m.unit, values: [] });
      by.get(name).values.push(m.value);
    }
  }
  return by;
}

export function table(by, runs) {
  const rows = [`| metric | unit | median | min | max | runs |`, `|---|---|---|---|---|---|`];
  for (const [name, { unit, values }] of by) {
    rows.push(`| ${name} | ${unit} | ${fmt(median(values))} | ${fmt(Math.min(...values))} | ${fmt(Math.max(...values))} | ${values.length}/${runs} |`);
  }
  return rows.join("\n");
}

if (import.meta.url === `file://${process.argv[1]}`) {
  const root = process.argv[2];
  if (!root) {
    console.error("usage: svc-scale-summary.mjs <results-root>");
    process.exit(2);
  }
  for (const name of readdirSync(root).sort()) {
    const dir = join(root, name);
    const files = readdirSync(dir).sort().map((r) => join(dir, r, "svc-scale.json")).filter(existsSync);
    if (files.length === 0) continue;
    console.log(`### ${name}\n\n${table(collect(files), readdirSync(dir).length)}\n`);
  }
}
