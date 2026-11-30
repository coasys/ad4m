/**
 * Which sfu-e2e scenarios a run takes. `SFU_E2E_SET=pr|timing|all`; unset, all
 * of them, so a developer runs everything.
 *
 * The timing set holds the scenarios whose pass depends on wall-clock time,
 * with their production values: they hold a call past a production time bound,
 * hold it for a fixed period to show it stays steady, or measure a rate over a
 * fixed window. CI runs them in the nightly
 * (integration-tests-sfu-e2e-timing); the PR job runs the `pr` set, every
 * other scenario. A scenario that only waits for a state under a deadline is
 * not timing related.
 */
export const TIMING_SCENARIOS: readonly string[] = [
  // Outages of 6 s and 20 s, either side of the server's disconnect grace; 20 s of loss.
  "e6",
  // A hold of 120 s past the 90 s device stale bound.
  "e23",
  // Holds of 15 s and 10 s: the call stays steady with a second tab open, then closed.
  "e19",
  // A 15 s hold: nobody flaps after a tab takes over the call.
  "e20",
  // A 20 s hold: the call stays up after the other tabs give up.
  "e21",
  // A 20 s hold under the receiver's cap, whose rate is measured over that window.
  "e24",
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
  return set === "all" || TIMING_SCENARIOS.includes(id) === (set === "timing");
}

/**
 * Why the sets do not split `registered` (the suite's scenario ids) in two, or
 * null. The `pr` set is every scenario not in the timing set, so none is in
 * both or in neither. A timing id that names no scenario (one renamed or
 * removed) is the one fault: the nightly would lose it, and a renamed one would
 * run on PRs.
 */
export function setsProblem(registered: readonly string[]): string | null {
  const unknown = TIMING_SCENARIOS.filter((id) => !registered.includes(id));
  if (unknown.length) return `TIMING_SCENARIOS names no scenario: ${unknown.join(", ")} (known: ${registered.join(", ")})`;
  return null;
}
