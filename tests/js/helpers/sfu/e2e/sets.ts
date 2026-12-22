/**
 * Which sfu-e2e scenarios a run takes, and whether their holds run.
 * `SFU_E2E_SET=pr|timing|all`; unset, all, so a developer runs everything.
 *
 * A scenario's timed part is what its pass owes to wall-clock time, with its
 * production values: it holds a call past a production time bound, holds it
 * for a fixed period to show it stays steady (`call.holds`), or measures a rate
 * over a fixed window. A wait for a state under a deadline is not timed. The
 * rule:
 *
 * - `pr` (the PR job, integration-tests-sfu-e2e) runs every scenario that is
 *   not timed throughout, and skips its holds: a skipped hold checks its
 *   condition once and logs the skip.
 * - `timing` (the nightly, integration-tests-sfu-e2e-timing) runs, in full,
 *   every scenario with a timed part: those timed throughout
 *   (`TIMED_SCENARIOS`) and those whose timed part is their holds
 *   (`HOLD_SCENARIOS`).
 * - `all` runs every scenario in full.
 *
 * So every scenario runs on PRs unless it is timed throughout, and every timed
 * part runs in the nightly.
 */

/** Timed throughout: the PR set leaves them out. */
export const TIMED_SCENARIOS: readonly string[] = [
  // Outages of 6 s and 20 s, either side of the server's disconnect grace; 20 s of loss.
  "e6",
  // One participant loses all sockets for 4 s and 30 s.
  "e15",
  // A 20 s hold under the receiver's cap, whose rate is measured over that window.
  "e24",
];

/**
 * Timed only in their holds: the PR set runs them without the holds, the
 * timing set with them. A hold in the PR set's run of any other scenario fails
 * it, as the nightly would never run that hold.
 */
export const HOLD_SCENARIOS: readonly string[] = [
  // Holds of 15 s and 10 s: the call stays steady with a second tab open, then closed.
  "e19",
  // A 15 s hold: nobody flaps after a tab takes over the call.
  "e20",
  // A 20 s hold: the call stays up after the other tabs give up.
  "e21",
  // A hold of 120 s past the 90 s device stale bound.
  "e23",
  // Media holds for one 10 s ping interval on carol's new socket.
  "e25",
  "e26",
  // The call holds 45 s past a dropped answer request or reply: past the 30 s RPC timeout.
  "e27",
  "e29",
  // The call holds 40 s past a dropped renegotiation offer: past the 30 s steady resend.
  "e28",
];

export const E2E_SETS = ["pr", "timing", "all"] as const;
export type E2ESet = (typeof E2E_SETS)[number];

/** The set `SFU_E2E_SET` names; unset or empty, `all`. Any other value is refused. */
export function e2eSet(value: string | undefined): E2ESet {
  if (!value) return "all";
  if ((E2E_SETS as readonly string[]).includes(value)) return value as E2ESet;
  throw new Error(`SFU_E2E_SET is "${value}": one of ${E2E_SETS.join(", ")}`);
}

export function inSet(set: E2ESet, id: string): boolean {
  if (set === "pr") return !TIMED_SCENARIOS.includes(id);
  if (set === "timing") return TIMED_SCENARIOS.includes(id) || HOLD_SCENARIOS.includes(id);
  return true;
}

/**
 * Whether scenario `id`'s holds run in `set`: only the PR set skips them.
 * Throws for a hold in a scenario the PR set runs that is not in
 * `HOLD_SCENARIOS`: no set would run that hold.
 */
export function runsHolds(set: E2ESet, id: string): boolean {
  if (set !== "pr") return true;
  if (!HOLD_SCENARIOS.includes(id)) {
    throw new Error(`${id} holds a call but is not in HOLD_SCENARIOS (helpers/sfu/e2e/sets.ts): the PR set skips holds, so no set would run it`);
  }
  return false;
}

/**
 * Why the lists do not fit `registered` (the suite's scenario ids), or null:
 * an id that names no scenario (one renamed or removed: the nightly would lose
 * it, and a renamed one would run on PRs), or an id in both lists.
 */
export function setsProblem(registered: readonly string[]): string | null {
  const unknown = [...TIMED_SCENARIOS, ...HOLD_SCENARIOS].filter((id) => !registered.includes(id));
  if (unknown.length) return `TIMED_SCENARIOS or HOLD_SCENARIOS names no scenario: ${unknown.join(", ")} (known: ${registered.join(", ")})`;
  const both = TIMED_SCENARIOS.filter((id) => HOLD_SCENARIOS.includes(id));
  if (both.length) return `in both TIMED_SCENARIOS and HOLD_SCENARIOS: ${both.join(", ")}`;
  return null;
}
