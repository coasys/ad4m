/**
 * T21's executor logs land in the directory the nightly job copies.
 * No executor binary. `pnpm run test-perf-unit` (ts-mocha, Node >= 22).
 */

import assert from "node:assert/strict";
import { execFile, spawn } from "node:child_process";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { basename, join } from "node:path";
import { fileURLToPath } from "node:url";

import { attachExecutorLog, openExecutorLog, t21ExecutorLogPath } from "../helpers/sfu/executor-log.js";

function whenClosed(proc: ReturnType<typeof spawn>): Promise<void> {
  return new Promise((resolve, reject) => {
    proc.on("error", reject);
    proc.on("close", (code) => {
      if (code === 0) resolve();
      else reject(new Error(`process exited ${code}`));
    });
  });
}

describe("T21 executor logs", () => {
  it("each node log is in the directory the nightly sfu-t21-logs step copies", async () => {
    const runDir = mkdtempSync(join(tmpdir(), "ad4m-sfu-test-t21-"));
    const dest = mkdtempSync(join(tmpdir(), "sfu-t21-logs-"));
    try {
      assert.match(basename(runDir), /^ad4m-sfu-test-t21-/);
      const waits = [0, 1].map((n) => {
        const logPath = t21ExecutorLogPath(runDir, n);
        assert.equal(logPath, join(runDir, `executor-node${n + 1}.log`));
        const proc = spawn(process.execPath, ["-e", `
          let started = false;
          process.stdin.on("data", () => {
            if (started) return;
            started = true;
            process.stdout.write("node${n + 1} stdout marker\\n");
            process.stderr.write("node${n + 1} stderr marker\\n");
            process.exit(0);
          });
        `], { stdio: ["pipe", "pipe", "pipe"] });
        proc.stdout!.setEncoding("utf8");
        proc.stderr!.setEncoding("utf8");
        attachExecutorLog(proc, logPath);
        proc.stdin!.write("go\n");
        proc.stdin!.end();
        return whenClosed(proc);
      });
      await Promise.all(waits);

      // Same glob as integration-tests-sfu's "Collect T21 logs" step. Unquoted so the shell expands it.
      const glob = join(tmpdir(), "ad4m-sfu-test-t21-*");
      await new Promise<void>((resolve, reject) => {
        execFile("bash", ["-c", 'cp -r $1 "$2/"', "bash", glob, dest], (err) => err ? reject(err) : resolve());
      });
      // The job deletes the run directories after the copy. The artifact must already hold the logs.
      const copiedName = basename(runDir);
      rmSync(runDir, { recursive: true, force: true });

      for (const n of [0, 1]) {
        const text = readFileSync(join(dest, copiedName, `executor-node${n + 1}.log`), "utf8");
        assert.match(text, new RegExp(`node${n + 1} stdout marker`));
        assert.match(text, new RegExp(`node${n + 1} stderr marker`));
        assert.doesNotMatch(text, new RegExp(`node${n === 0 ? 2 : 1} stdout marker`));
      }
    } finally {
      rmSync(runDir, { recursive: true, force: true });
      rmSync(dest, { recursive: true, force: true });
    }
  });

  it("refuses a log path whose parent is not a directory", () => {
    const dir = mkdtempSync(join(tmpdir(), "ad4m-sfu-test-t21-"));
    try {
      const blocker = join(dir, "not-a-directory");
      writeFileSync(blocker, "x");
      assert.throws(() => openExecutorLog(join(blocker, "executor-node1.log")));
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });

  it("opens the log before spawn and writes each node's pipes into the run directory", () => {
    const root = fileURLToPath(new URL("..", import.meta.url));
    const t21 = readFileSync(join(root, "helpers/sfu/scenarios/t21-colocated-call.ts"), "utf8");
    const utils = readFileSync(join(root, "utils/utils.ts"), "utf8");
    assert.match(t21, /startEnvironment\(\s*diffSyncHash,\s*ctx\.tmpDirBase\s*\)/);
    assert.match(t21, /rust_executor::sfu=debug/);
    assert.match(t21, /language_broadcasts=debug/);
    assert.match(t21, /process\.env\.RUST_LOG \?\?/, "an explicit RUST_LOG overrides the t21 default");
    const rs = readFileSync(join(root, "../../rust-executor/src/perspectives/perspective_instance/language_broadcasts.rs"), "utf8");
    assert.match(rs, /log::warn!\(\s*"The link-language broadcast queue is full/, "the refusal site logs the line t21 expects");
    assert.match(t21, /T21_EXECUTOR_ENV,\s*\/\/ env/);
    assert.match(t21, /t21ExecutorLogPath\(\s*runDir,\s*n\s*\)/);
    const openAt = utils.indexOf("openExecutorLog(logPath)");
    const spawnAt = utils.indexOf("spawn(executorBinary()");
    assert.ok(openAt !== -1 && spawnAt !== -1 && openAt < spawnAt, "openExecutorLog must run before spawn");
    assert.match(utils, /attachExecutorLogFd\(\s*executorProcess,\s*logFd\s*\)/);
  });
});
