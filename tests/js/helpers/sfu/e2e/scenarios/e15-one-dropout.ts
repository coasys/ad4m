/** One participant loses all its existing and newly opened sockets, then returns unaided. */
import { leaseNet, netAvailable, socketPorts, type NetLease } from "../../net.js";
import { e2eScenario, faultSteps, type E2eContext } from "../scenario.js";
import { all, type Call } from "../call.js";

const EVERYONE = ["u1", "u2", "u3"];
export const e15Row = {
  id: "e15", name: "One participant drops out",
  description: "One participant loses its network for 4 s, then 30 s; media returns without user action",
  topology: "sfu", clients: ["wrtc", "wrtc", "wrtc"], rules: { recoverMs: 60_000 },
  world: {
    users: EVERYONE.map((name) => ({ name })),
    neighbourhoods: [{ name: "space", owner: "u1", members: EVERYONE, call: { mode: "designated" as const } }],
  },
  // The port retains the original row's gate; no new kernel fault implementation.
  unavailable: () => netAvailable() ? null : "needs passwordless `sudo -n tc`",
  steps(ctx: E2eContext, call: Call, net: NetLease, portsOf = socketPorts) {
    return [4_000, 30_000].map((hold) => {
      let timer: ReturnType<typeof setTimeout> | undefined;
      let extensionError: unknown;
      let rebuilds = 0;
      let deadline = 0;
      const cut = new Set<string>();
      const fresh = () => portsOf(call.who("u2").pid).filter((s) => !cut.has(`${s.protocol}/${s.port}`));
      const remember = (ports: ReturnType<typeof socketPorts>) => ports.forEach((s) => cut.add(`${s.protocol}/${s.port}`));
      return {
        at: `u2 drops out for ${hold / 1000} s`, users: ["u2"], hold, recoverMs: hold < 10_000 ? 20_000 : 60_000,
        // Only u2's identity observed at fault apply may expire after the server's 10 s grace.
        expectedDepartures: hold >= 30_000 ? [{ user: "u2", afterMs: 10_000, untilMs: hold + 60_000 }] : [],
        fault: {
          kind: `participant-dropout-${hold}`,
          async apply() {
            rebuilds = (await call.who("u2").snapshot()).monitor.rebuilds;
            const first = fresh();
            if (!first.length) throw new Error("u2 has no sockets to impair");
            net.impair(first, { lossPct: 100 });
            deadline = performance.now() + hold;
            remember(first);
            const extend = () => {
              try { const ports = fresh(); if (ports.length) { net.extend(ports); remember(ports); } }
              catch (error) { extensionError = error; return; }
              timer = setTimeout(extend, 100);
            };
            timer = setTimeout(extend, 100);
          },
          async clear() { clearTimeout(timer); net.clear(); if (extensionError) throw extensionError; },
        },
        cut: { deadline: () => deadline, check: call.noVideoFrom("u2"), observeMs: 5_000, label: "the cut takes effect" },
        async recovered() {
          const elapsed = await call.eventually(all(call.rosterIsEveryone(), call.hearsEveryone(), call.seesEveryone()), hold < 10_000 ? 20_000 : 60_000, "everyone receives after the dropout");
          const after = (await call.who("u2").snapshot()).monitor.rebuilds;
          if (hold < 10_000 && after !== rebuilds) throw new Error("short dropout rebuilt u2");
          if (hold >= 30_000 && after <= rebuilds) throw new Error("long dropout never exercised a rebuild");
          ctx.metric(`dropout_${hold}_recovery_ms`, elapsed);
        },
      };
    });
  },
  async run(ctx: E2eContext) {
    const call = ctx.call("space", "e15");
    await ctx.step("three join and settle", () => call.settle(EVERYONE));
    // Acquire the host lease before any fault window consumes its departure allowance.
    const net = await leaseNet();
    try {
      await call.monitor.untilIdentified();
      await faultSteps(ctx, call, e15Row.steps(ctx, call, net));
    } finally { await net.release(); }
    await ctx.step("no session error", () => call.now(call.noErrors(), "errors"));
  },
};
export const e15OneDropout = e2eScenario(e15Row);
