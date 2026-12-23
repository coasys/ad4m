import { ChildProcess } from "node:child_process";
import fs from "node:fs";
import { Ad4mClient } from "@coasys/ad4m";
import { startExecutor, baseUrl, quitExecutor, seedHasLanguageLanguage } from "../utils/utils.js";
import { getFreePorts, registerPorts, deregisterPorts } from "./ports.js";
import { TenantFactory, type Tenant } from "./tenants.js";
import path from "path";
import { fileURLToPath } from "url";

const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);

// ---------------------------------------------------------------------------
// Global cleanup registry
// When the Mocha extension (or any signal) terminates the Node process we must
// kill any executor child-processes we spawned, otherwise they stay alive,
// hold ports, and keep Node's event-loop running (making "stop" appear broken).
// ---------------------------------------------------------------------------
const _activeExecutors = new Set<ChildProcess>();

function _killAll() {
  for (const p of _activeExecutors) {
    if (!p.killed) {
      try {
        p.kill("SIGTERM");
      } catch {}
    }
  }
}

// Register once at module load time — safe to call process.exit() inside these
// because once/exit handlers won't re-enter.
process.once("SIGTERM", () => {
  _killAll();
  process.exit(0);
});
process.once("SIGINT", () => {
  _killAll();
  process.exit(0);
});
process.once("exit", _killAll);

const TEST_DIR = path.join(__dirname, "..", "tst-tmp");
const BOOTSTRAP_SEED = path.join(__dirname, "..", "bootstrapSeed.json");

export type AgentHandle = {
  /** Connected Ad4mClient ready for use */
  client: Ad4mClient;
  /** apiPort — useful if a second client needs to connect to the same executor */
  apiPort: number;
  /** The executor's admin credential: a second client needs it, since a tokenless client is
   *  anonymous once the executor has one. */
  adminCredential: string;
  /**
   * A new tenant of this executor, made by a key from a key log (`helpers/tenants.ts`): the
   * way to have users on it, as it has no email and password sign-up. Needs `startAgent`'s
   * `tenants` option.
   */
  mintTenant(label: string): Promise<Tenant>;
  /** Kills the executor process; safe to call multiple times */
  stop(): Promise<void>;
};

/**
 * Starts a fresh executor instance for a named agent and returns an
 * AgentHandle.  Ports are allocated dynamically — no hardcoded numbers.
 *
 * Typical use:
 *
 *   let agent: AgentHandle;
 *   before(async () => { agent = await startAgent('my-test'); });
 *   after(async () => { await agent.stop(); });
 */
export async function startAgent(
  agentName: string,
  opts: {
    passphrase?: string;
    bootstrapSeedPath?: string;
    /** The executor's admin credential; the returned client connects with it.
     *  Defaults to one derived from `agentName`: every agent turns multi-user
     *  mode on, which an executor without an admin credential refuses. */
    adminCredential?: string;
    /** Start the Holochain conductor. Defaults to false when
     *  LOCAL_MODE=true, true otherwise. */
    runHolochain?: boolean;
    /** Load only the language language. Defaults to true on a seed without a
     *  language-language bundle (a suite run without prepare-test, on the
     *  committed seed): it names no agent language this suite could install,
     *  so the executor runs with none, and so with no key index. */
    languageLanguageOnly?: boolean;
    /** Make the executor a host that can mint tenants (`AgentHandle.mintTenant`): it starts an
     *  identity-store and the executor claims offers through it. */
    tenants?: boolean;
  } = {},
): Promise<AgentHandle> {
  const [apiPort, hcAdminPort, hcAppPort] = await getFreePorts(3);

  // Register so cleanup.js can kill stray executors if mocha is force-killed
  registerPorts([apiPort, hcAdminPort, hcAppPort]);

  const appDataPath = path.join(TEST_DIR, "agents", agentName);

  // Remove stale agent data — Oxigraph DB format may change between branches
  // and the self-hosted CI runner retains tst-tmp/ across jobs.
  fs.rmSync(appDataPath, { recursive: true, force: true });

  const runHolochain = opts.runHolochain ?? (process.env.LOCAL_MODE !== 'true');
  const adminCredential = opts.adminCredential ?? `${agentName}-test-admin`;

  const factory = opts.tenants ? await TenantFactory.start(agentName) : null;
  // A host of tenants publishes through the centralized agent language, as the factory's seed names it.
  const bootstrapSeedPath = opts.bootstrapSeedPath ?? factory?.seedPath ?? BOOTSTRAP_SEED;
  const executorProcess = await startExecutor(
    appDataPath,
    bootstrapSeedPath,
    apiPort,
    hcAdminPort,
    hcAppPort,
    opts.languageLanguageOnly ?? !seedHasLanguageLanguage(bootstrapSeedPath),
    adminCredential,
    undefined,   // proxyUrl
    undefined,   // bootstrapUrl
    undefined,   // relayUrl
    false,       // enableMcp
    undefined,   // mcpPort
    undefined,   // dynamicClassTools
    runHolochain,
    true,        // sharedStores
    factory?.executorEnv(),
  );
  _activeExecutors.add(executorProcess);

  const client = new Ad4mClient(baseUrl(apiPort), adminCredential);
  await client.agent.generate(opts.passphrase ?? "test-passphrase");
  await client.runtime.setMultiUserEnabled(true);

  async function stop(): Promise<void> {
    _activeExecutors.delete(executorProcess);
    deregisterPorts([apiPort, hcAdminPort, hcAppPort]);

    // Close the Ad4mClient first so its WebSocket ping timer and reconnect
    // schedule stop running.  Without this, the un-unref'd timers in
    // ApiClient keep the Node event loop alive past mocha's `--exit`
    // boundary in the shared-agent suite (model), and the job hangs until
    // CircleCI's 30 minute no-output deadline.
    try {
      client.close();
    } catch {}
    await factory?.stop();

    // Prefer the REST `/runtime/quit` endpoint over a raw SIGTERM here.
    // `quitExecutor` matches the shutdown pattern that the other passing
    // suites (prolog-and-literals, app, etc.) already use and falls back
    // to SIGTERM → SIGKILL on its own.
    try {
      await quitExecutor(executorProcess, apiPort, adminCredential);
    } catch {
      // quitExecutor already escalates internally; the only way to land here
      // is a programming error, in which case kill is still the right thing.
      if (executorProcess.exitCode === null && !executorProcess.killed) {
        try { executorProcess.kill("SIGKILL"); } catch {}
      }
    }
  }

  async function mintTenant(label: string): Promise<Tenant> {
    if (!factory) throw new Error("start the agent with { tenants: true } to mint tenants");
    return factory.mint({ admin: client, port: apiPort }, label);
  }

  return { client, apiPort, adminCredential, mintTenant, stop };
}

/**
 * Starts a second Ad4mClient that connects to an already-running executor
 * (identified by its apiPort).  Useful for testing multi-client scenarios
 * without spawning an extra executor process.
 */
export function connectClient(apiPort: number, token?: string): Ad4mClient {
  return new Ad4mClient(baseUrl(apiPort), token);
}

export { TEST_DIR, BOOTSTRAP_SEED };
export type { ChildProcess };
