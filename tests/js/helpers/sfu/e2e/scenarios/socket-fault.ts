/** Socket-fault rows: carol loses signalling while media stays up on every pair. */
import { all } from "../call.js";
import { e2eScenario, faultSteps, type ScenarioRow } from "../scenario.js";
import { WsShaper, reconnected } from "../../faults/index.js";
import { RUN_RECOVER_MS, SETTLE_MS } from "../../faults/timing.js";
const EVERYONE = ["alice", "bob", "carol"];
export interface SocketFaultRow {
  id: string;
  name: string;
  description: string;
  kind: string;
  apply(proxy: WsShaper): number[];
  doing: string;
  reconnectMs: number;
}
export function socketFaultRow(row: SocketFaultRow): ReturnType<typeof e2eScenario> {
  // The factory creates a new proxy per run (including a binding-crash retry).
  const resources = new WeakMap<object, WsShaper>();
  const def: ScenarioRow = {
    id: row.id, name: row.name, description: row.description,
    topology: "sfu", clients: ["wrtc", "wrtc", "wrtc"], rules: {},
    world: {
      users: EVERYONE.map((name) => ({ name })),
      neighbourhoods: [{ name: "space", owner: "alice", members: EVERYONE, call: { mode: "designated" } }],
    },
    async steps(ctx, call) {
      const proxy = new WsShaper(ctx.world.users.carol.port);
      resources.set(call, proxy);
      await proxy.listen();
      ctx.world.routeThrough("carol", proxy.port);
      let faulted: number[] = [];
      return [{
        at: `carol's socket ${row.doing}; she dials a new one that answers`,
        users: ["carol"], hold: 0, recoverMs: RUN_RECOVER_MS, uninterrupted: true,
        fault: {
          kind: row.kind,
          async apply() {
            faulted = row.apply(proxy);
            if (!faulted.length) throw new Error(`carol had no connection to fault (${row.kind})`);
          },
          async clear() { proxy.restore(); },
        },
        async during() {
          await call.holds(all(call.hearsEveryone(), call.seesEveryone()),
            reconnected(proxy, call.who("carol"), faulted, row.reconnectMs), "media inside the socket fault");
        },
        async recovered() {
          await call.holds(all(call.hearsEveryone(), call.seesEveryone()), SETTLE_MS, "media on the new socket");
          await call.monitor.untilJudged(call.monitor.faults[call.monitor.faults.length - 1]);
        },
      }];
    },
    async run(ctx) {
      const call = ctx.call("space", row.id);
      try {
        const steps = await def.steps(ctx, call);
        await ctx.step("three join and settle", () => call.settle(EVERYONE));
        await faultSteps(ctx, call, steps);
        await ctx.step("no session reported an error", () => call.now(call.noErrors(), "errors"));
      } finally { resources.get(call)?.close(); resources.delete(call); }
    },
  };
  return e2eScenario(def);
}
