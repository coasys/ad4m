/**
 * T24: The call policy names the SFU service of a space's rooms.
 *
 * Three executors with Holochain, a user on each: alice (executor A), bob
 * (executor B) and carol (executor C). Executor B runs an SFU service that
 * other executors reach. A fourth executor, X, runs one too and is a member of
 * no neighbourhood: an external host. bob creates two neighbourhoods and names
 * in the call policy of one B's service, of the other X's. In each, alice
 * calls through `createSession` without a room target, and carol joins with
 * alice's room.
 *
 * Asserts:
 *   - `sfu.getConfig` gives alice the service the policy names, and gives
 *     `executorService` to bob (B serves) and none to alice.
 *   - alice's room names the policy's service, not her executor's own, and
 *     carol's session is in that room.
 *   - The named service lists the room; the others do not.
 *   - alice and carol list and hear each other, and no session reports an error.
 *
 * Needs the test languages prepared in Holochain mode, as T21.
 */

import { ChildProcess } from "node:child_process";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { Ad4mClient } from "@coasys/ad4m";
import { InstrumentedClient } from "../client.js";
import { Call } from "../e2e/call.js";
import { managedUser, shareNeighbourhood, WorldUser } from "../e2e/world.js";
import { ExecutorNode, nodeConfig, startNode, stopNode } from "../executor.js";
import { Scenario, ScenarioContext, ScenarioResult } from "../scenario.js";
import { checkPreparedLanguages, exchangeAgentInfos } from "./t21-colocated-call.js";
import { deregisterPorts, getFreePorts, registerPorts } from "../../ports.js";
import { baseUrl, gracefulShutdown, pollUntil, runHcLocalServices, startExecutor } from "../../../utils/utils.js";

const TESTS_JS = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..", "..", "..");
const BOOTSTRAP_SEED = path.join(TESTS_JS, "bootstrapSeed.json");
const TST_TMP = path.join(TESTS_JS, "tst-tmp");

const ROOM = "t24-room";
const ADMIN_TOKEN = "t24-admin";
const NEIGHBOURHOOD_TIMEOUT_MS = 120_000;
const POLICY_TIMEOUT_MS = 180_000;
const TOPOLOGY_TIMEOUT_MS = 30_000;
const ROSTER_TIMEOUT_MS = 60_000;
const AUDIO_TIMEOUT_MS = 60_000;

export const t24PolicyService: Scenario = {
  id: "t24",
  name: "The call policy names the SFU service",
  description:
    "A member's call lands on the service the space's call policy names: another member's executor, " +
    "then an executor that is no member; a third executor joins with the room target",
  managesOwnEnvironment: true,

  async run(ctx: ScenarioContext): Promise<ScenarioResult> {
    const startTime = Date.now();
    const metrics: Record<string, unknown> = {};
    const diffSyncHash = checkPreparedLanguages("T24");
    const bin = ctx.executorPath!;

    // Three ports for each Holochain executor, one for B's service, two for X.
    const ports = await getFreePorts(12);
    registerPorts(ports);
    const [memberServicePort, externalPort, externalServicePort] = ports.slice(9);
    const memberUrl = `ws://127.0.0.1:${memberServicePort}`;
    const externalUrl = `ws://127.0.0.1:${externalServicePort}`;
    const procs: ChildProcess[] = [];
    const clients: Ad4mClient[] = [];
    const operators: InstrumentedClient[] = [];
    const calls: Call[] = [];
    let services: ChildProcess | null = null;
    let external: ExecutorNode | null = null;

    try {
      const local = await runHcLocalServices();
      services = local.process;

      const admins: Ad4mClient[] = [];
      const users: Record<string, WorldUser> = {};
      for (const [n, name] of ["alice", "bob", "carol"].entries()) {
        const [port, hcAdmin, hcApp] = ports.slice(n * 3, n * 3 + 3);
        procs.push(await startExecutor(
          path.join(TST_TMP, "agents", `t24-${name}`), BOOTSTRAP_SEED,
          port, hcAdmin, hcApp,
          false,              // languageLanguageOnly
          ADMIN_TOKEN,        // multi-user mode needs an admin credential
          local.proxyUrl!,
          local.bootstrapUrl!,
          undefined,          // relayUrl
          false,              // enableMcp
          undefined,          // mcpPort
          false,              // dynamicClassTools
          true,               // runHolochain
          true,               // sharedStores
          name === "bob"
            ? { AD4M_SFU_SERVICE_PUBLIC_URL: memberUrl, AD4M_SFU_SERVICE_LISTEN: `127.0.0.1:${memberServicePort}` }
            : {},
          [],                 // initArgs
          undefined,          // stdinFirstLine
          path.join(ctx.tmpDirBase, `t24-${name}.log`),
        ));
        const admin = new Ad4mClient(baseUrl(port), ADMIN_TOKEN);
        clients.push(admin);
        admins.push(admin);
        await admin.agent.generate("passphrase");
        await admin.runtime.setMultiUserEnabled(true);
        users[name] = await managedUser(admin, port, `t24-${name}@example.com`, name);
        clients.push(users[name].client);
        const operator = new InstrumentedClient({ port, adminToken: ADMIN_TOKEN });
        await operator.connect();
        operators.push(operator);
      }
      external = await startNode(bin, {
        ...nodeConfig(ctx, "external", externalPort),
        extraArgs: [
          "--sfu-service-public-url", externalUrl,
          "--sfu-service-listen", `127.0.0.1:${externalServicePort}`,
        ],
      });
      const [, memberOperator] = operators;
      const hosts = [...operators, external.admin];

      const spaces = [];
      for (const { label, service, host } of [
        { label: "member", service: memberUrl, host: memberOperator },
        { label: "external", service: externalUrl, host: external.admin },
      ]) {
        const url = await shareNeighbourhood(
          diffSyncHash, users.bob.client, [users.alice.client, users.carol.client], `T24 ${label}`,
          NEIGHBOURHOOD_TIMEOUT_MS,
        );
        spaces.push({ label, service, host, url });
      }
      await exchangeAgentInfos(admins);

      const proxyOf = async (user: WorldUser, url: string) =>
        (await user.client.perspective.all()).find((p) => p.sharedUrl === url)!.getNeighbourhoodProxy();

      for (const { label, service, host, url } of spaces) {
        const bobs = await proxyOf(users.bob, url);
        await bobs.setSfuConfig(url, { mode: "designated", fallback: "mesh", maxMeshParticipants: 6, service });
        const own = (await bobs.sfuConfig(url)).executorService;
        if (own !== memberUrl) throw new Error(`T24: executor B reports its service at ${own}, not ${memberUrl}`);

        const alices = await proxyOf(users.alice, url);
        const waited = Date.now();
        await pollUntil(async () => (await alices.sfuConfig(url)).service === service, {
          timeoutMs: POLICY_TIMEOUT_MS, intervalMs: 100, label: `alice reads the ${label} service in the call policy`,
        });
        metrics[`${label}PolicySyncMs`] = Date.now() - waited;
        const alicesOwn = (await alices.sfuConfig(url)).executorService;
        if (alicesOwn !== undefined) throw new Error(`T24: local-only executor A reports a service URL: ${alicesOwn}`);

        const call = new Call({ users, url: () => url }, label, ROOM, () => {}, null);
        calls.push(call);
        await call.join(["alice"]);
        await call.eventually(call.topologyIs("sfu"), TOPOLOGY_TIMEOUT_MS, `${label}: alice runs the SFU`);
        const room = (await call.who("alice").snapshot()).room;
        if (room?.url !== service) {
          throw new Error(`T24: alice's ${label} room names ${room?.url ?? "no URL"}, not the policy's ${service}`);
        }

        await call.join(["carol"], { sfu: room });
        await call.eventually(call.rosterIsEveryone(), ROSTER_TIMEOUT_MS, `${label}: alice and carol list each other`);
        metrics[`${label}AudioMs`] =
          await call.eventually(call.hearsEveryone(), AUDIO_TIMEOUT_MS, `${label}: alice and carol hear each other`);
        await call.now((snapshots) => [...snapshots].flatMap(([name, snapshot]) =>
          snapshot.room?.roomKey === room.roomKey ? [] : [`${name}'s session is not in alice's room`]), "one room");
        await call.now(call.noErrors(), `${label}: errors`);

        for (const other of hosts) {
          const rooms = await other.call<{ neighbourhoodUrl: string; participantCount: number }[]>("sfu.listRooms", {});
          const listed = rooms.find((r) => r.neighbourhoodUrl === url)?.participantCount ?? 0;
          const expected = other === host ? 2 : 0;
          if (listed !== expected) {
            throw new Error(`T24: executor ${hosts.indexOf(other)} lists ${listed} ${label} sessions, expected ${expected}`);
          }
        }
        await call.end();
      }

      const endTime = Date.now();
      return {
        scenario: "t24-policy-service",
        branch: ctx.branch,
        passed: true,
        startTime,
        endTime,
        durationMs: endTime - startTime,
        metrics,
        samples: [],
        summary:
          `T24: audio on a member's service in ${metrics["memberAudioMs"]} ms, ` +
          `on an external host in ${metrics["externalAudioMs"]} ms`,
      };
    } finally {
      for (const call of calls) {
        try { await call.end(); } catch { /* best-effort */ }
      }
      for (const client of clients) client.close();
      for (const operator of operators) {
        try { await operator.disconnect(); } catch { /* best-effort */ }
      }
      if (external) {
        try { await external.admin.disconnect(); } catch { /* best-effort */ }
        await stopNode(external.proc);
      }
      for (const proc of procs) await gracefulShutdown(proc, "t24 executor");
      await gracefulShutdown(services, "t24 local services");
      deregisterPorts(ports);
    }
  },
};
