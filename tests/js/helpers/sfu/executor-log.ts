/**
 * T21 starts its own executors. Their stdout and stderr are pipes, and the
 * nightly job copies only this scenario's run directory
 * (`<tmpdir>/ad4m-sfu-test-t21-*`, `ctx.tmpDirBase`). These helpers put one
 * log per node in that directory, so the copy runs before the job deletes it.
 */

import type { ChildProcess } from "node:child_process";
import { closeSync, mkdirSync, openSync, writeSync } from "node:fs";
import path from "node:path";

/** `executor-node1.log` for node 0, next to node 2's file, under the run directory. */
export function t21ExecutorLogPath(runDir: string, nodeIndex: number): string {
  return path.join(runDir, `executor-node${nodeIndex + 1}.log`);
}

/**
 * Write this process's stdout and stderr to `logPath` from this call on.
 * Call it before the process produces output. The file closes when the
 * process closes.
 */
export function attachExecutorLog(proc: ChildProcess, logPath: string): void {
  mkdirSync(path.dirname(logPath), { recursive: true });
  const fd = openSync(logPath, "w");
  let closed = false;
  const close = () => {
    if (closed) return;
    closed = true;
    try { closeSync(fd); } catch { /* already closed */ }
  };
  const write = (chunk: string | Buffer) => {
    if (closed) return;
    try { writeSync(fd, chunk); } catch { close(); }
  };
  proc.stdout?.on("data", write);
  proc.stderr?.on("data", write);
  proc.on("close", close);
}
