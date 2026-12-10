/**
 * T23: One call room across executors, joined through the SDK with a room target.
 *
 * Executor 1 runs an SFU service that other executors reach
 * (`--sfu-service-public-url`, `--sfu-service-listen`). Executors 2 and 3 run
 * their own SFU services, local only (the default). Each user calls through
 * `createSession` in its own process, as an app does; no space stores a call
 * policy, so `auto` follows the executor's config: SFU.
 *
 *   - alice (executor 1) joins without a target: her session opens the room on
 *     executor 1's service, and `topology-changed` gives ("sfu", room).
 *   - bob (executor 2) joins with alice's room as `SessionCreateOptions.sfu`.
 *   - carol (executor 3) joins later, with the target only: her executor has
 *     no call state for the room.
 *   - dave (executor 2) opens a second room on executor 2's local-only service;
 *     erin (executor 1) joins with dave's room and is refused.
 *
 * Asserts:
 *   - alice's room names executor 1's public service URL; bob's and carol's
 *     sessions report the same room key.
 *   - alice and bob list and hear each other; with carol, all three list and
 *     hear each other.
 *   - dave's room has no URL, and erin's `join()` rejects with `sfu-unreachable`.
 *   - No session reports an error.
 */

import { randomUUID } from "node:crypto";
import { Ad4mClient } from "@coasys/ad4m";
import { Call } from "../e2e/call.js";
import { CommandError } from "../e2e/participant.js";
import type { WorldUser } from "../e2e/world.js";
import { ExecutorNode, nodeConfig, startNode, stopNode } from "../executor.js";
import { Scenario, ScenarioContext, ScenarioResult } from "../scenario.js";
import { provisionPeers, PeerSession } from "../users.js";
import { deregisterPorts, getFreePorts, registerPorts } from "../../ports.js";
import { baseUrl } from "../../../utils/utils.js";

const NEIGHBOURHOOD = "windtunnel://t23";
const SHARED_ROOM = "t23-shared";
const LOCAL_ROOM = "t23-local";
const TOPOLOGY_TIMEOUT_MS = 30_000;
const ROSTER_TIMEOUT_MS = 60_000;
const AUDIO_TIMEOUT_MS = 60_000;

/** Which executor each user is on, by index into the nodes. */
const USERS: { name: string; node: number }[] = [
  { name: "alice", node: 0 },
  { name: "bob", node: 1 },
  { name: "carol", node: 2 },
  { name: "dave", node: 1 },
  { name: "erin", node: 0 },
];

export const t23CrossExecutorRoom: Scenario = {
  id: "t23",
  name: "One room across executors",
  description:
    "SDK sessions on three executors join one room on executor 1's service with its room target; " +
    "a local-only service refuses a member of another executor",
  managesOwnEnvironment: true,

  async run(ctx: ScenarioContext): Promise<ScenarioResult> {
    const startTime = Date.now();
    const metrics: Record<string, unknown> = {};
    const bin = ctx.executorPath!;

    const ports = await getFreePorts(4);
    registerPorts(ports);
    const [port1, port2, port3, servicePort] = ports;
    const serviceUrl = `ws://127.0.0.1:${servicePort}`;
    const nodes: ExecutorNode[] = [];
    const sessions: PeerSession[] = [];
    const clients: Ad4mClient[] = [];
    const calls: Call[] = [];

    try {
      nodes.push(await startNode(bin, {
        ...nodeConfig(ctx, "node1", port1),
        extraArgs: [
          "--sfu-service-public-url", serviceUrl,
          "--sfu-service-listen", `127.0.0.1:${servicePort}`,
        ],
      }));
      nodes.push(await startNode(bin, nodeConfig(ctx, "node2", port2)));
      nodes.push(await startNode(bin, nodeConfig(ctx, "node3", port3)));

      const users: Record<string, WorldUser> = {};
      for (const { name, node: index } of USERS) {
        const node = nodes[index];
        const [peer] = await provisionPeers({ admin: node.admin, port: node.config.port, count: 1, labelPrefix: `t23-${name}` });
        sessions.push(peer);
        // Each executor gates its own users' joins, so each knows its own member.
        await node.admin.call("sfu.ensureMembership", { neighbourhoodUrl: NEIGHBOURHOOD, did: peer.did });
        const client = new Ad4mClient(baseUrl(node.config.port), peer.token);
        clients.push(client);
        // The neighbourhood is synthetic: a plain perspective gives the user a neighbourhood proxy.
        const perspective = await client.perspective.add(`t23 ${name} ${randomUUID()}`);
        users[name] = { name, port: node.config.port, token: peer.token, did: peer.did, client, perspectiveUuid: perspective.uuid };
      }
      const world = { users, url: () => NEIGHBOURHOOD };

      // ── One room on executor 1's service, from executors 1, 2 and 3 ──
      const shared = new Call(world, "space", SHARED_ROOM, () => {}, null);
      calls.push(shared);
      await shared.join(["alice"]);
      metrics["aliceTopologyMs"] = await shared.eventually(shared.topologyIs("sfu"), TOPOLOGY_TIMEOUT_MS, "alice runs the SFU");
      const room = (await shared.who("alice").snapshot()).room;
      if (!room) throw new Error("T23: alice's topology-changed carried no room");
      if (room.url !== serviceUrl) {
        throw new Error(`T23: alice's room names ${room.url ?? "no URL"}, not the service's public URL ${serviceUrl}`);
      }

      await shared.join(["bob"], { sfu: room });
      metrics["pairTopologyMs"] = await shared.eventually(shared.topologyIs("sfu"), TOPOLOGY_TIMEOUT_MS, "bob runs the SFU");
      metrics["pairRosterMs"] = await shared.eventually(shared.rosterIsEveryone(), ROSTER_TIMEOUT_MS, "alice and bob list each other");
      metrics["pairAudioMs"] = await shared.eventually(shared.hearsEveryone(), AUDIO_TIMEOUT_MS, "alice and bob hear each other");

      await shared.join(["carol"], { sfu: room });
      metrics["trioRosterMs"] = await shared.eventually(shared.rosterIsEveryone(), ROSTER_TIMEOUT_MS, "all three list each other");
      metrics["trioAudioMs"] = await shared.eventually(shared.hearsEveryone(), AUDIO_TIMEOUT_MS, "all three hear each other");
      await shared.now((snapshots) => [...snapshots].flatMap(([name, snapshot]) =>
        snapshot.room?.roomKey === room.roomKey ? [] : [`${name}'s session is not in alice's room`]), "one room");
      await shared.now(shared.noErrors(), "errors in the shared room");

      // ── A local-only service takes no member of another executor ──
      const local = new Call(world, "space", LOCAL_ROOM, () => {}, null);
      calls.push(local);
      await local.join(["dave"]);
      await local.eventually(local.topologyIs("sfu"), TOPOLOGY_TIMEOUT_MS, "dave runs the SFU");
      const localRoom = (await local.who("dave").snapshot()).room;
      if (!localRoom) throw new Error("T23: dave's topology-changed carried no room");
      if (localRoom.url !== undefined) throw new Error(`T23: a local-only service's room names a URL: ${localRoom.url}`);
      const refusal = await local.join(["erin"], { sfu: localRoom }).then(
        () => "joined",
        (error) => (error instanceof CommandError ? error.refusal ?? error.message : String(error)),
      );
      metrics["refusal"] = refusal;
      if (refusal !== "sfu-unreachable") {
        throw new Error(`T23: erin's join to dave's local-only room should be refused with sfu-unreachable, got ${refusal}`);
      }

      const endTime = Date.now();
      return {
        scenario: "t23-cross-executor-room",
        branch: ctx.branch,
        passed: true,
        startTime,
        endTime,
        durationMs: endTime - startTime,
        metrics,
        samples: [],
        summary:
          `T23: two executors in ${metrics["pairAudioMs"]} ms of audio, three in ${metrics["trioAudioMs"]} ms; ` +
          `a local-only room refused another executor's member with ${refusal}`,
      };
    } finally {
      for (const call of calls) {
        try { await call.end(); } catch { /* best-effort */ }
      }
      for (const client of clients) client.close();
      for (const peer of sessions) {
        try { await peer.client.disconnect(); } catch { /* best-effort */ }
      }
      for (const node of nodes) {
        try { await node.admin.disconnect(); } catch { /* best-effort */ }
        await stopNode(node.proc);
      }
      deregisterPorts(ports);
    }
  },
};
