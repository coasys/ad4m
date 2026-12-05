/** App-driven session replacement: each participant follows onto the other topology. */
import { all } from "../call.js";
import { e2eScenario, faultSteps, type ScenarioRow } from "../scenario.js";
const EVERYONE = ["u1", "u2", "u3"];
const STAGGER_MS = [0, 1_200, 2_000];
export const e16Row: ScenarioRow = {
  id: "e16", name: "Switch a live call between SFU and mesh",
  description: "Three callers switch to mesh, staggered, then back to SFU; media returns on each topology",
  topology: "sfu", clients: ["wrtc", "wrtc", "wrtc"], rules: { recoverMs: 60_000 },
  world: {
    users: EVERYONE.map((name) => ({ name })),
    neighbourhoods: [{ name: "space", owner: "u1", members: EVERYONE, call: { mode: "designated" } }],
  },
  steps(ctx, call) {
    return (["mesh", "sfu"] as const).map((topology) => {
      let started = 0;
      return {
        at: `everyone switches to ${topology}`, hold: 0, recoverMs: 60_000, users: EVERYONE,
        fault: {
          kind: `switch-to-${topology}`,
          async apply() {
            started = Date.now();
            // These timers are the experiment's stagger, not a readiness wait.
            await Promise.all(EVERYONE.map((name, i) => new Promise<void>((resolve, reject) => {
              setTimeout(() => { call.switchTo(name, topology).then(resolve, reject); }, STAGGER_MS[i]);
            })));
          },
          async clear() {},
        },
        async recovered() {
          await call.eventually(all(call.topologyIs(topology), call.rosterIsEveryone(), call.hearsEveryone(), call.seesEveryone()), 60_000, `media on ${topology}`);
          ctx.metric(`to_${topology}_ms`, Date.now() - started);
        },
      };
    });
  },
  async run(ctx) {
    const call = ctx.call("space", "e16");
    await ctx.step("three call on the SFU", () => call.settle(EVERYONE));
    await faultSteps(ctx, call, await e16Row.steps(ctx, call));
    await ctx.step("no session error", () => call.now(call.noErrors(), "errors"));
  },
};
export const e16SwitchTopology = e2eScenario(e16Row);
