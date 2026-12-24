/**
 * Scenario Interface and Registry
 */

import { InstrumentedClient } from "./client.js";
import { tenantSetupMs } from "../tenants.js";

export interface ScenarioResult {
  scenario: string;
  branch: string;
  startTime: number;
  endTime: number;
  durationMs: number;
  /** Hard pass/fail verdict — the runner gates on this field. */
  passed: boolean;
  metrics: Record<string, any>;
  samples: Array<{ name: string; durationMs: number; timestamp: number; error?: string }>;
  summary: string;
}

/**
 * A scenario's clock. `startTime` is the instant it began. Making the users (a tenant is an executor of
 * its own, about 5 to 9 s each) is setup, not what a scenario measures, so `elapsedMs` leaves it out
 * and `setupMs` reports it for the metric `userSetupMs`. Take the clock where `startTime` is taken.
 */
export function scenarioClock(startTime = Date.now(), now: () => number = Date.now, userSetupMs: () => number = tenantSetupMs) {
  const before = userSetupMs();
  const setupMs = () => userSetupMs() - before;
  return { startTime, setupMs, elapsedMs: () => now() - startTime - setupMs() };
}

export interface ScenarioContext {
  client: InstrumentedClient;
  branch: string;
  port: number;
  /** Admin token for executor authentication */
  adminToken: string;
  /** Path to the AD4M repo (for building/cloning) */
  adamRepoPath: string;
  /**
   * This scenario run's own directory (`<tmpdir>/ad4m-sfu-test-<id>-XXXXXX`)
   * for data dirs and logs.  Kept on failure for CI to collect, removed on
   * success.
   */
  tmpDirBase: string;
  /**
   * Absolute path to the executor binary the runner started for this branch.
   * Scenarios that spin up a second executor (e.g. c1 convergence) use this so
   * they work under `--executor-path`, where the binary is not in the build dir.
   */
  executorPath?: string;
}

export interface Scenario {
  id: string;
  name: string;
  description: string;
  /**
   * When true, the runner does NOT boot a native executor or connect a client
   * for this scenario — the scenario stands up and tears down its own
   * environment (e.g. a Docker pod). `ctx.client` is undefined in that case.
   * Used by the agent-harness (A-series) pod scenarios.
   */
  managesOwnEnvironment?: boolean;
  /** Why this host cannot run the scenario, or null when it can. The runner then skips it. */
  unavailable?(): string | null;
  run(ctx: ScenarioContext): Promise<ScenarioResult>;
}
