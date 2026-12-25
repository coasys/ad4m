/**
 * Child process of the svc-sweep option SVC_SWEEP_PASSIVE_PROCS (see passive.ts). It holds the
 * clients of some passive members: each client connects with its member's token, watches
 * `link-added` and counts the events it gets. It does nothing else. The parent drives it over IPC:
 *
 *   {cmd:"init", port, members:[{label, token, watch?}]}  -> {type:"ready"} when every watch is applied
 *   {cmd:"mark"}                                  starts the window (counts and CPU are taken from here)
 *   {cmd:"snap"}                                  -> {type:"snap", counts, cpuUserMs, cpuSystemMs, ...}
 *   {cmd:"exit"}                                  closes the clients and exits
 */

import { monitorEventLoopDelay, performance } from "node:perf_hooks";
import { Ad4mClient } from "@coasys/ad4m";

const clients = [];
let counts = [];
let countsAtMark = [];
let cpuAtMark = process.cpuUsage();
let eluAtMark = performance.eventLoopUtilization();
let markAt = performance.now();
const loopDelay = monitorEventLoopDelay({ resolution: 1 });

async function init({ port, members }) {
  counts = members.map(() => 0);
  countsAtMark = members.map(() => 0);
  let next = 0;
  await Promise.all(Array.from({ length: Math.min(8, members.length) }, async () => {
    for (;;) {
      const i = next++;
      if (i >= members.length) return;
      const client = new Ad4mClient(`http://127.0.0.1:${port}`, members[i].token);
      clients.push(client);
      // `watch`: the uuids of the perspectives this member watches (as a perspective proxy does); without it, every perspective.
      const count = () => {
        counts[i]++;
      };
      if (members[i].watch) for (const perspective of members[i].watch) client.on("link-added", count, { perspective });
      else client.on("link-added", count);
      // The watch goes out ahead of this call, so its reply means the executor applied the watch.
      await client.agent.status();
    }
  }));
}

process.on("message", async (msg) => {
  if (msg.cmd === "init") {
    try {
      await init(msg);
      process.send({ type: "ready", members: clients.length });
    } catch (e) {
      process.send({ type: "error", message: String(e?.stack ?? e) });
    }
  } else if (msg.cmd === "mark") {
    countsAtMark = counts.slice();
    cpuAtMark = process.cpuUsage();
    eluAtMark = performance.eventLoopUtilization();
    markAt = performance.now();
    loopDelay.reset();
    loopDelay.enable();
    process.send({ type: "marked" });
  } else if (msg.cmd === "snap") {
    const cpu = process.cpuUsage(cpuAtMark);
    process.send({
      type: "snap",
      counts: counts.map((c, i) => c - countsAtMark[i]),
      seconds: (performance.now() - markAt) / 1000,
      cpuUserMs: cpu.user / 1000,
      cpuSystemMs: cpu.system / 1000,
      loopUtilisation: performance.eventLoopUtilization(eluAtMark).utilization,
      loopDelayMs: { p50: loopDelay.percentile(50) / 1e6, p99: loopDelay.percentile(99) / 1e6, max: loopDelay.max / 1e6 },
      rssMib: process.memoryUsage().rss / 2 ** 20,
    });
  } else if (msg.cmd === "exit") {
    for (const client of clients) client.close();
    process.exit(0);
  }
});
