/**
 * Executor Lifecycle Manager
 * Handles building, starting, stopping, and health-checking AD4M executor instances.
 */

import { spawn, ChildProcess, execSync } from "child_process";
import { mkdirSync, existsSync, writeFileSync, rmSync, readFileSync, copyFileSync, statSync, openSync, writeSync, closeSync } from "fs";
import { homedir, tmpdir } from "os";
import { join } from "path";
import WebSocket from "ws";
import { sfuProcessEnv } from "../../utils/utils.js";
import { InstrumentedClient } from "./client.js";
import type { ScenarioContext } from "./scenario.js";

/**
 * The snapshot is determined by whichever `deno_runtime` git revision is
 * resolved by `Cargo.lock`. Cache it keyed by that revision so subsequent
 * branches with the same Deno pin reuse the same bytes, and so multi-branch
 * comparison runs only pay the snapshot cost once per Deno version.
 */
function snapshotCacheDir(): string {
  const base = process.env.XDG_CACHE_HOME || join(homedir(), ".cache");
  const dir = join(base, "ad4m-wind-tunnel", "deno-snapshots");
  mkdirSync(dir, { recursive: true });
  return dir;
}

/** Parse the resolved git revision for `deno_runtime` from a Cargo.lock file. */
function denoRuntimeRevision(buildDir: string): string | null {
  const lockPath = join(buildDir, "Cargo.lock");
  if (!existsSync(lockPath)) return null;
  const lock = readFileSync(lockPath, "utf8");
  // Each [[package]] block is small; find the one named deno_runtime and
  // pull the trailing `#<sha>` from its `source = "git+...#<sha>"` line.
  const match = lock.match(
    /\[\[package\]\][\s\S]*?name\s*=\s*"deno_runtime"[\s\S]*?source\s*=\s*"git\+[^"#]+#([0-9a-f]+)"/
  );
  return match ? match[1] : null;
}

function snapshotIsValid(p: string): boolean {
  // Empty file = stub seed; treat as invalid so we always regen on miss.
  return existsSync(p) && statSync(p).size > 0;
}

/**
 * Keeps a test executor's Holochain off the public network.
 *
 * `--hc-use-bootstrap false` does not do that: the executor then falls back to
 * the public bootstrap (`bootstrap.ad4m.dev`), and `--hc-use-proxy false`
 * without a relay URL to the public relay. A test node then gossips shared
 * DNAs with real peers, and integrating their data burst S4's memory by
 * 100–300 MB at a time that depends on who is online. An unreachable local
 * bootstrap and relay keep the node alone.
 */
export const ISOLATED_HOLOCHAIN_ARGS = [
  "--hc-use-bootstrap", "true",
  "--hc-bootstrap-url", "http://127.0.0.1:9",
  "--hc-relay-url", "http://127.0.0.1:9",
  "--hc-use-proxy", "false",
];

export interface ExecutorConfig {
  branch: string;
  port: number;
  dataPath: string;
  adminToken: string;
  adamRepoPath: string;
  buildDir: string;
  /** Extra CLI args appended to the `run` invocation (e.g. ["--language-language-only","true"]). */
  extraArgs?: string[];
  /** When set, the executor's stdout + stderr are written to this file. */
  logPath?: string;
  /** Environment variables that override the defaults (e.g. `AD4M_SFU_PROCESS`). */
  env?: Record<string, string>;
}

export interface ExecutorInstance {
  config: ExecutorConfig;
  process: ChildProcess | null;
  binaryPath: string;
  buildDurationMs: number;
  startDurationMs: number;
}

export async function buildExecutor(config: ExecutorConfig): Promise<string> {
  const { branch, buildDir, adamRepoPath } = config;

  console.log(`[executor] Building branch: ${branch} in ${buildDir}`);

  if (existsSync(buildDir)) {
    rmSync(buildDir, { recursive: true, force: true });
  }

  execSync(
    `git clone --depth 1 --branch ${branch} --single-branch "${adamRepoPath}" "${buildDir}"`,
    { stdio: "pipe", timeout: 60000 }
  );

  // Ensure dapp/dist placeholder exists
  const dappDir = join(buildDir, "dapp", "dist");
  mkdirSync(dappDir, { recursive: true });
  if (!existsSync(join(dappDir, "index.html"))) {
    writeFileSync(join(dappDir, "index.html"), "<!DOCTYPE html><html><body></body></html>");
  }

  // `CUSTOM_DENO_SNAPSHOT.bin` is consumed by `include_bytes!` in
  // `js_core/options.rs`, so the file must exist at compile time. Its content
  // also has to match the linked `deno_runtime`'s V8 — a mismatch causes the
  // executor to panic at language-runtime init with
  // `Check failed: magic_number_ == SerializedData::kMagicNumber`.
  //
  // The snapshot is fully determined by whichever `deno_runtime` git
  // revision the branch's `Cargo.lock` resolves to, so we cache it keyed by
  // that revision under `$XDG_CACHE_HOME/ad4m-wind-tunnel/deno-snapshots/`.
  // Multi-branch runs whose Cargo.lock all point at the same Deno commit
  // pay the snapshot cost once and copy thereafter.
  const snapshotRootPath = join(buildDir, "CUSTOM_DENO_SNAPSHOT.bin");
  const snapshotRustExecutorPath = join(buildDir, "rust-executor", "CUSTOM_DENO_SNAPSHOT.bin");

  const denoRev = denoRuntimeRevision(buildDir);
  const cachePath = denoRev
    ? join(snapshotCacheDir(), `${denoRev}.bin`)
    : null;

  // Copy schema.gql if needed (must precede `cargo run`, which compiles core/).
  const schemaSrc = join(adamRepoPath, "core", "lib", "src", "schema.gql");
  if (existsSync(schemaSrc)) {
    const schemaTarget = join(buildDir, "core", "lib", "src");
    mkdirSync(schemaTarget, { recursive: true });
    execSync(`cp "${schemaSrc}" "${join(schemaTarget, "schema.gql")}"`, { stdio: "pipe" });
  }

  if (cachePath && snapshotIsValid(cachePath)) {
    console.log(`[executor] Using cached snapshot for deno_runtime ${denoRev!.slice(0, 12)}`);
    copyFileSync(cachePath, snapshotRootPath);
    copyFileSync(cachePath, snapshotRustExecutorPath);
  } else {
    // Seed a stub so `include_bytes!` compiles the snapshot generator, then
    // run the generator to write real bytes against the build's own deno deps.
    writeFileSync(snapshotRootPath, "");
    writeFileSync(snapshotRustExecutorPath, "");
    console.log(
      cachePath
        ? `[executor] Generating snapshot for deno_runtime ${denoRev!.slice(0, 12)}...`
        : `[executor] Generating snapshot (Cargo.lock deno_runtime revision unresolved)...`
    );
    execSync("cargo run --release --bin generate_snapshot 2>&1", {
      cwd: join(buildDir, "rust-executor"),
      stdio: "pipe",
      timeout: 1800000,
    });
    copyFileSync(snapshotRustExecutorPath, snapshotRootPath);
    if (cachePath) {
      copyFileSync(snapshotRustExecutorPath, cachePath);
      console.log(`[executor] Cached snapshot at ${cachePath}`);
    }
  }

  // Build the executor
  console.log(`[executor] Building ad4m-executor for ${branch}...`);
  execSync("cargo build --release --bin ad4m-executor 2>&1", {
    cwd: buildDir,
    stdio: "pipe",
    timeout: 1800000, // 30 min
  });

  const binaryPath = join(buildDir, "target", "release", "ad4m-executor");
  if (!existsSync(binaryPath)) {
    throw new Error(`Binary not found at ${binaryPath}`);
  }

  console.log(`[executor] Build complete: ${binaryPath}`);
  return binaryPath;
}

export async function initExecutor(binaryPath: string, dataPath: string): Promise<void> {
  // Clean data directory
  if (existsSync(dataPath)) {
    rmSync(dataPath, { recursive: true, force: true });
  }
  mkdirSync(dataPath, { recursive: true });

  // Run init
  console.log(`[executor] Initializing data at ${dataPath}...`);
  execSync(`"${binaryPath}" init --data-path "${dataPath}" 2>&1`, {
    stdio: "pipe",
    timeout: 30000,
  });
}

export async function startExecutor(
  binaryPath: string,
  config: ExecutorConfig
): Promise<ChildProcess> {
  await initExecutor(binaryPath, config.dataPath);
  return runExecutor(binaryPath, config);
}

/**
 * Starts the executor on the data in `config.dataPath` without init, so a
 * restart keeps its agent, users and memberships. The log is appended to.
 */
export function runExecutor(binaryPath: string, config: ExecutorConfig): ChildProcess {
  console.log(`[executor] Starting on port ${config.port}, data: ${config.dataPath}`);

  const proc = spawn(binaryPath, [
    "run",
    "--app-data-path", config.dataPath,
    "--port", String(config.port),
    "--admin-credential", config.adminToken,
    "--run-dapp-server", "false",
    ...ISOLATED_HOLOCHAIN_ARGS,
    "--enable-multi-user", "true",
    ...(config.extraArgs ?? []),
  ], {
    stdio: ["pipe", "pipe", "pipe"],
    // Ends with this process, however it ends (see spawnExecutor in utils/utils.ts).
    env: { ...process.env, RUST_LOG: "info", AD4M_EXIT_WITH_PARENT: "true", ...sfuProcessEnv(), ...config.env },
  });

  if (config.logPath) {
    const fd = openSync(config.logPath, "a");
    proc.stdout?.on("data", (d) => writeSync(fd, d));
    proc.stderr?.on("data", (d) => writeSync(fd, d));
    proc.on("close", () => {
      try { closeSync(fd); } catch { /* already closed */ }
    });
  }

  proc.stdout?.on("data", (d) => {
    const line = d.toString().trim();
    if (line && process.env.VERBOSE) console.log(`[exec:${config.port}:out] ${line}`);
  });
  proc.stderr?.on("data", (d) => {
    const line = d.toString().trim();
    if (line && process.env.VERBOSE) console.log(`[exec:${config.port}:err] ${line}`);
  });

  return proc;
}

export async function waitForHealth(
  port: number,
  timeoutMs: number = 60000,
  adminToken: string = "test123"
): Promise<number> {
  const start = performance.now();
  const deadline = start + timeoutMs;

  const healthUrl = `http://127.0.0.1:${port}/health`;

  while (performance.now() < deadline) {
    try {
      const res = await fetch(healthUrl);
      if (res.ok) {
        // Also verify WS endpoint is accepting connections
        const wsReady = await checkWsReady(port, adminToken, 5000).catch(() => false);
        if (!wsReady) {
          await sleep(500);
          continue;
        }
        return performance.now() - start;
      }
    } catch {}
    await sleep(500);
  }

  throw new Error(`Executor on port ${port} did not become healthy within ${timeoutMs}ms`);
}

async function checkWsReady(port: number, token: string, timeoutMs: number): Promise<boolean> {
  return new Promise((resolve) => {
    const ws = new WebSocket(`ws://127.0.0.1:${port}/api/v1/ws?token=${token}`);
    const timer = setTimeout(() => { ws.close(); resolve(false); }, timeoutMs);
    ws.on("open", () => {
      // Send a lightweight RPC call to verify the executor is actually ready
      const id = "health-check-1";
      ws.send(JSON.stringify({ id, type: "agent.status", params: {} }));
    });
    ws.on("message", (data: any) => {
      try {
        const msg = JSON.parse(data.toString());
        if (msg.id === "health-check-1") {
          clearTimeout(timer);
          ws.close();
          resolve(true);
        }
      } catch {}
    });
    ws.on("error", () => { clearTimeout(timer); ws.close(); resolve(false); });
  });
}

export function stopExecutor(proc: ChildProcess): void {
  // `proc.killed` turns true as soon as a signal is sent, so it cannot tell
  // whether SIGTERM worked; the exit code and signal can.
  const running = () => proc.exitCode === null && proc.signalCode === null;
  if (proc && running()) {
    proc.kill("SIGTERM");
    setTimeout(() => {
      if (running()) proc.kill("SIGKILL");
    }, 5000);
  }
}

export function sleep(ms: number): Promise<void> {
  return new Promise((resolve) => setTimeout(resolve, ms));
}

/** The passphrase of the agent a node generates. */
const NODE_PASSPHRASE = "wind-tunnel-test";
/** How long a node may take to answer its health check after a start. */
const NODE_START_TIMEOUT_MS = 120_000;

/** One executor of a scenario that runs several, with what it needs to restart it. */
export interface ExecutorNode {
  config: ExecutorConfig;
  proc: ChildProcess;
  /** The operator's client, connected. */
  admin: InstrumentedClient;
}

/** The config of node `name` of the scenario: its data and log in the scenario's directory. */
export function nodeConfig(ctx: ScenarioContext, name: string, port: number): ExecutorConfig {
  return {
    branch: ctx.branch,
    port,
    dataPath: join(ctx.tmpDirBase, name),
    adminToken: ctx.adminToken,
    adamRepoPath: ctx.adamRepoPath,
    buildDir: "",
    logPath: join(ctx.tmpDirBase, `${name}.log`),
  };
}

/** Starts a fresh executor, connects its operator and generates its agent. */
export async function startNode(bin: string, config: ExecutorConfig): Promise<ExecutorNode> {
  const proc = await startExecutor(bin, config);
  await waitForHealth(config.port, NODE_START_TIMEOUT_MS, config.adminToken);
  const admin = new InstrumentedClient({ port: config.port, adminToken: config.adminToken });
  await admin.connect();
  await admin.call("agent.generate", { passphrase: NODE_PASSPHRASE });
  return { config, proc, admin };
}

/** Stops `node` gracefully and starts it again on its data, unlocked. */
export async function restartNode(bin: string, node: ExecutorNode): Promise<void> {
  await node.admin.disconnect();
  await stopNode(node.proc);
  node.proc = runExecutor(bin, node.config);
  await waitForHealth(node.config.port, NODE_START_TIMEOUT_MS, node.config.adminToken);
  await node.admin.connect();
  await node.admin.call("agent.unlock", { passphrase: NODE_PASSPHRASE, holochain: false });
}

/** Sends SIGTERM (SIGKILL after 5 s) and resolves when the process exits. */
export async function stopNode(proc: ChildProcess): Promise<void> {
  if (proc.exitCode !== null || proc.signalCode !== null) return;
  const exited = new Promise<void>((resolve) => proc.once("exit", () => resolve()));
  stopExecutor(proc);
  await exited;
}
