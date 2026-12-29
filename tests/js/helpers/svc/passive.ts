/**
 * The passive members of a svc-sweep point in separate Node processes (SVC_SWEEP_PASSIVE_PROCS).
 * Each child holds the clients of its share of the members: they watch `link-added` and count
 * the events. The active members stay in the test process, which measures latency, so the events
 * of the passive members no longer take the event loop of the process that is timed.
 */

import { fork, type ChildProcess } from "node:child_process";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { pollUntil } from "../../utils/utils";

const CHILD = path.join(path.dirname(fileURLToPath(import.meta.url)), "passive-child.mjs");

export interface ChildSnap {
  counts: number[];
  seconds: number;
  cpuUserMs: number;
  cpuSystemMs: number;
  loopUtilisation: number;
  loopDelayMs: { p50: number; p99: number; max: number };
  rssMib: number;
}

export interface PassiveReport {
  procs: number;
  members: number;
  /** Events the passive members should get in the window: per member the links written into the spaces it watches. Least and most of one member, and the sum. */
  expected: { min: number; max: number; total: number };
  /** Per child: members, CPU of the window (% of one core), loop figures, events got in total and the least/most of one member. */
  children: { pid: number; members: number; cpuPct: number; loopUtilisation: number; loopDelayMs: ChildSnap["loopDelayMs"]; rssMib: number; events: number; minPerMember: number; maxPerMember: number }[];
  /** Members that got fewer or more events than expected, after waiting for the last ones. */
  membersWrong: number;
  /** Milliseconds after the end of the load until every member had its events (or the wait ended). */
  settleMs: number;
}

export interface PassiveProcs {
  readonly pids: number[];
  /** Starts the window of the counts and the CPU. */
  mark(): Promise<void>;
  /** The report at the end of the window; waits (up to `waitMs`) for events still on the way. */
  report(expected: number[], waitMs: number): Promise<PassiveReport>;
  stop(): Promise<void>;
}

class Child {
  private waiters: ((m: any) => void)[] = [];
  constructor(readonly proc: ChildProcess, readonly members: number) {
    proc.on("message", (m) => this.waiters.shift()?.(m));
  }
  ask<T = any>(msg: object, type: string): Promise<T> {
    return new Promise((resolve, reject) => {
      this.waiters.push((m) => (m.type === type ? resolve(m) : reject(new Error(`child ${this.proc.pid}: ${m.message ?? JSON.stringify(m)}`))));
      this.proc.send(msg);
    });
  }
}

/** Splits `members` over `procs` children, starts them and returns when every client watches. */
export async function startPassiveProcs(port: number, members: { label: string; token: string; watch?: string[] }[], procs: number): Promise<PassiveProcs> {
  const children: Child[] = [];
  const share = Math.ceil(members.length / procs);
  for (let c = 0; c < procs; c++) {
    const part = members.slice(c * share, (c + 1) * share);
    if (part.length === 0) continue;
    children.push(new Child(fork(CHILD, [], { stdio: ["ignore", "inherit", "inherit", "ipc"] }), part.length));
  }
  const stop = async () => {
    for (const c of children) {
      if (c.proc.exitCode === null && c.proc.connected) c.proc.send({ cmd: "exit" });
    }
    await Promise.all(children.map((c) => pollUntil(async () => c.proc.exitCode !== null || c.proc.signalCode !== null, { timeoutMs: 10_000, intervalMs: 50, label: "passive child exit" }).catch(() => c.proc.kill())));
  };
  try {
    await Promise.all(children.map((c, i) => c.ask({ cmd: "init", port, members: members.slice(i * share, (i + 1) * share) }, "ready")));
  } catch (e) {
    await stop();
    throw e;
  }
  return {
    pids: children.map((c) => c.proc.pid!),
    mark: async () => {
      await Promise.all(children.map((c) => c.ask({ cmd: "mark" }, "marked")));
    },
    report: async (expected, waitMs) => {
      // The children hold consecutive slices of the members, so the snaps in child order line up with `expected`.
      const wrong = (s: ChildSnap[]) => s.flatMap((x) => x.counts).filter((n, i) => n !== expected[i]).length;
      const first = await Promise.all(children.map((c) => c.ask<ChildSnap & { type: string }>({ cmd: "snap" }, "snap")));
      let snaps = first;
      const t0 = performance.now();
      const complete = (s: ChildSnap[]) => wrong(s) === 0;
      while (!complete(snaps) && performance.now() - t0 < waitMs) {
        await new Promise((r) => setTimeout(r, 100));
        snaps = await Promise.all(children.map((c) => c.ask<ChildSnap & { type: string }>({ cmd: "snap" }, "snap")));
      }
      const settleMs = performance.now() - t0;
      return {
        procs: children.length,
        members: children.reduce((n, c) => n + c.members, 0),
        expected: { min: Math.min(...expected), max: Math.max(...expected), total: expected.reduce((a, b) => a + b, 0) },
        // CPU, loop and rss are from the first snapshot, taken at the end of the load.
        children: children.map((c, i) => ({
          pid: c.proc.pid!,
          members: c.members,
          cpuPct: ((first[i].cpuUserMs + first[i].cpuSystemMs) / 1000 / first[i].seconds) * 100,
          loopUtilisation: first[i].loopUtilisation,
          loopDelayMs: first[i].loopDelayMs,
          rssMib: first[i].rssMib,
          events: snaps[i].counts.reduce((a, b) => a + b, 0),
          minPerMember: Math.min(...snaps[i].counts),
          maxPerMember: Math.max(...snaps[i].counts),
        })),
        membersWrong: wrong(snaps),
        settleMs,
      };
    },
    stop,
  };
}
