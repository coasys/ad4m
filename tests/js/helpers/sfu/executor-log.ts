/**
 * T21 starts its own executors. Their stdout and stderr are pipes, and the
 * nightly job copies only this scenario's run directory
 * (`<tmpdir>/ad4m-sfu-test-t21-*`, `ctx.tmpDirBase`). These helpers put one
 * log per node in that directory, so the copy runs before the job deletes it.
 *
 * Open the file before spawning the executor. A failed open must not leave
 * a child running: the caller has not recorded it yet.
 */

import type { ChildProcess } from "node:child_process";
import { closeSync, mkdirSync, openSync, writeSync } from "node:fs";
import path from "node:path";

/** `executor-node1.log` for node 0, next to node 2's file, under the run directory. */
export function t21ExecutorLogPath(runDir: string, nodeIndex: number): string {
  return path.join(runDir, `executor-node${nodeIndex + 1}.log`);
}

/** Create the log file. Call this before `spawn` so a throw starts no process. */
export function openExecutorLog(logPath: string): number {
  mkdirSync(path.dirname(logPath), { recursive: true });
  return openSync(logPath, "w");
}

/**
 * Append this process's stdout and stderr to an already opened log.
 * Call it before the process produces output. The file closes when the
 * process closes. If a write fails, the writer says so once, closes the file
 * and prints the rest of the output (the failed chunk included) to this
 * process's stdout: the log is the only copy.
 */
export function attachExecutorLogFd(proc: ChildProcess, fd: number): void {
  let closed = false;
  let failed = false;
  const close = () => {
    if (closed) return;
    closed = true;
    try { closeSync(fd); } catch { /* already closed */ }
  };
  const write = (chunk: string | Buffer) => {
    const bytes = typeof chunk === "string" ? Buffer.from(chunk) : chunk;
    if (failed) {
      process.stdout.write(bytes);
      return;
    }
    if (closed) return;
    let done = 0;
    try {
      // writeSync may write less than it was given: write the rest.
      while (done < bytes.length) done += writeSync(fd, bytes, done);
    } catch (e) {
      failed = true;
      close();
      console.warn(`executor ${proc.pid}: its log stopped (${e}); the rest of its output follows on the console`);
      process.stdout.write(bytes.subarray(done));
    }
  };
  proc.stdout?.on("data", write);
  proc.stderr?.on("data", write);
  proc.on("close", close);
}

/** Open `logPath` and write this process's stdout and stderr there. */
export function attachExecutorLog(proc: ChildProcess, logPath: string): void {
  attachExecutorLogFd(proc, openExecutorLog(logPath));
}
