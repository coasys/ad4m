/**
 * `spawnExecutor` with `logPath` writes the executor's output to the file and not to this
 * process's console: a console.log to a pipe blocks the event loop until the reader takes the
 * bytes (ad4m#2397). A stand-in script plays the executor (EXECUTOR_PATH).
 * `pnpm run test-perf-unit` (ts-mocha, Node >= 22).
 */

import { expect } from "chai";
import type { ChildProcess } from "node:child_process";
import { EventEmitter } from "node:events";
import { chmodSync, closeSync, mkdtempSync, openSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import sinon from "sinon";

import { attachExecutorLogFd } from "../helpers/sfu/executor-log.js";
import { spawnExecutor } from "../utils/utils.js";

const PORT = 41999;

describe("spawnExecutor output", () => {
  let dir: string;
  let log: sinon.SinonStub;
  const previousPath = process.env.EXECUTOR_PATH;

  beforeEach(() => {
    dir = mkdtempSync(join(tmpdir(), "executor-log-"));
    // Prints the ready line, then a marker on stdout and stderr, then waits to be killed.
    const script = join(dir, "fake-executor");
    writeFileSync(script, [
      "#!/bin/sh",
      `echo "API server starting on http://127.0.0.1:${PORT}/api/v1"`,
      "echo stdout-marker",
      "echo stderr-marker >&2",
      "exec sleep 30",
    ].join("\n"));
    chmodSync(script, 0o755);
    process.env.EXECUTOR_PATH = script;
    log = sinon.stub(console, "log");
  });

  afterEach(() => {
    log.restore();
    if (previousPath === undefined) delete process.env.EXECUTOR_PATH;
    else process.env.EXECUTOR_PATH = previousPath;
    rmSync(dir, { recursive: true, force: true });
  });

  async function run(logPath?: string): Promise<string[]> {
    const proc = await spawnExecutor([], PORT, { logPath });
    // Both markers come right after the ready line; wait until the pipes have delivered them.
    const seen = () => (logPath ? readFileSync(logPath, "utf8") : log.getCalls().map((c) => String(c.args[0])).join(""));
    for (let i = 0; i < 100 && !(seen().includes("stdout-marker") && seen().includes("stderr-marker")); i++) {
      await new Promise((r) => setTimeout(r, 20));
    }
    proc.kill("SIGKILL");
    await new Promise((r) => proc.once("close", r));
    return log.getCalls().map((c) => String(c.args[0]));
  }

  it("with logPath, writes stdout and stderr to the file and nothing of them to the console", async () => {
    const logPath = join(dir, "logs", "executor.log");
    const printed = await run(logPath);
    const text = readFileSync(logPath, "utf8");
    expect(text).to.include("stdout-marker").and.include("stderr-marker");
    expect(printed.some((line) => line.includes("marker"))).to.equal(false);
  });

  it("without logPath, prints stdout and stderr to the console", async () => {
    const printed = (await run()).join("");
    expect(printed).to.include("stdout-marker").and.include("stderr-marker");
  });
});

describe("executor log writer", () => {
  it("when a write to the log fails, says so once and prints the rest of the output", () => {
    const dir = mkdtempSync(join(tmpdir(), "executor-log-"));
    const warn = sinon.stub(console, "warn");
    const printed: string[] = [];
    const stdoutWrite = sinon.stub(process.stdout, "write").callsFake((chunk: any) => {
      printed.push(String(chunk));
      return true;
    });
    try {
      const file = join(dir, "executor.log");
      writeFileSync(file, "");
      // A read-only descriptor: every write to it fails.
      const fd = openSync(file, "r");
      const proc = Object.assign(new EventEmitter(), { pid: 4242, stdout: new EventEmitter(), stderr: new EventEmitter() });
      attachExecutorLogFd(proc as unknown as ChildProcess, fd);
      proc.stdout.emit("data", Buffer.from("first"));
      proc.stderr.emit("data", Buffer.from("second"));
      stdoutWrite.restore();
      expect(warn.callCount).to.equal(1);
      expect(String(warn.firstCall.args[0])).to.include("executor 4242: its log stopped");
      expect(printed.join("")).to.equal("firstsecond");
      expect(() => closeSync(fd)).to.throw(); // the writer closed it
    } finally {
      stdoutWrite.restore();
      warn.restore();
      rmSync(dir, { recursive: true, force: true });
    }
  });
});
