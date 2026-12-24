/**
 * S2: Cascaded 4-node × 40 peers.
 *
 * Same shape as T4 with 4 nodes and 40 peers (10 per node @
 * max=10).  Stresses the cascade decision under load.
 *
 * Each peer joins through node A and follows any `redirectTo`; the wind tunnel verifies the room ends up split
 * 10/10/10/10 across the cluster (give or take 1 due to redirect
 * decision timing).
 */

import { Scenario, ScenarioContext, ScenarioResult, scenarioClock } from "../scenario.js";
import { WebRtcPeer } from "../peer.js";
import { startCluster, CascadeNode } from "../cascade.js";
import {
  provisionClusterPeers,
  disconnectClusterPeers,
  registerClusterSfuMembers,
  clusterJoinNode,
  ClusterPeerSession,
} from "../users.js";
import { joinWithRenegotiation, RenegotiationWire } from "../renegotiation.js";

const ROOM_NAME = "s2-sfu-cascade-4node";
const NEIGHBOURHOOD = `windtunnel://s2`;
const PEER_COUNT = 40;
const MAX_PER_NODE = 10;

export const s2SfuCascade4Node: Scenario = {
  id: "s2-sfu",
  name: "Cascaded 4-node × 40 peers",
  description: "Four SFU nodes, 40 peers; cascade decision under load",

  async run(ctx: ScenarioContext): Promise<ScenarioResult> {
    const { branch } = ctx;
    const clock = scenarioClock();
    const startTime = clock.startTime;
    const samples: ScenarioResult["samples"] = [];
    const metrics: Record<string, unknown> = {};

    let cluster: Awaited<ReturnType<typeof startCluster>> | null = null;
    const peers: {
      peer: WebRtcPeer;
      node: CascadeNode;
      session: ClusterPeerSession;
      wire: RenegotiationWire;
    }[] = [];
    let clusterSessions: ClusterPeerSession[] = [];

    try {
      cluster = await startCluster({
        executorBin: ctx.executorPath!,
        nodeCount: 4,
        maxParticipantsPerNode: MAX_PER_NODE,
        workDir: ctx.tmpDirBase,
      });

      const didToNode = new Map<string, CascadeNode>();
      for (const n of cluster.nodes) {
        didToNode.set(n.did, n);
        await n.client.call("sfu.startRoom", {
          neighbourhoodUrl: NEIGHBOURHOOD,
          roomName: ROOM_NAME,
        });
      }

      // Let gossip propagate announce messages across all 4 nodes.
      await sleep(3_000);

      clusterSessions = await provisionClusterPeers({
        tenants: cluster.tenants,
        nodes: cluster.nodes.map((n) => ({
          nodeId: n.did,
          admin: n.client,
          port: n.port,
        })),
        count: PEER_COUNT,
        labelPrefix: "s2-peer",
      });
      await registerClusterSfuMembers({
        nodes: cluster.nodes.map((n) => ({ nodeId: n.did, admin: n.client })),
        neighbourhoodUrl: NEIGHBOURHOOD,
        sessions: clusterSessions,
      });

      const counts: Record<string, number> = {};
      cluster.nodes.forEach((n) => (counts[n.did] = 0));

      for (let i = 0; i < PEER_COUNT; i++) {
        const cs = clusterSessions[i];
        const peer = new WebRtcPeer(cs.label, { audioToneHz: 440 + (i % 30) * 10 });
        await peer.attachSyntheticStream();

        // `targets[0]` is node A, where every peer starts.
        const targets = cluster.nodes.map((n) => clusterJoinNode(cs, n, n.did));
        const joined = await joinWithRenegotiation({
          peer,
          node: targets[0],
          redirectTargets: targets,
          neighbourhoodUrl: NEIGHBOURHOOD,
          roomName: ROOM_NAME,
        });
        const landed = didToNode.get(joined.landed.nodeDid!)!;
        peers.push({ peer, node: landed, session: cs, wire: joined.wire });
        counts[landed.did]++;
      }

      metrics["participantsPerNode"] = counts;
      const total = Object.values(counts).reduce((a, b) => a + b, 0);
      const maxPerNodeActual = Math.max(...Object.values(counts));
      const minPerNodeActual = Math.min(...Object.values(counts));
      metrics["totalLanded"] = total;
      metrics["maxPerNodeActual"] = maxPerNodeActual;
      metrics["minPerNodeActual"] = minPerNodeActual;
      metrics["distributionOk"] = total === PEER_COUNT && maxPerNodeActual <= MAX_PER_NODE;

      samples.push({
        name: "s2_cascade_join_window",
        durationMs: clock.elapsedMs(),
        timestamp: Date.now(),
      });

      // Settle + measure intra-node download bandwidth so we can
      // assert that the renegotiation pipeline is alive on each
      // cascade node.  Cross-node media flow needs Phase F.
      await sleep(2000);
      peers.forEach(({ peer: p }) => p.startStats());
      await sleep(15_000);
      peers.forEach(({ peer: p }) => p.stopStats());
      const downloads = peers.map(({ peer: p }) => p.getLastStats()?.bytesReceived ?? 0);
      metrics["downloadBytesPerPeer"] = downloads;
      metrics["downloadMean"] = mean(downloads);
      metrics["renegotiationsAppliedPerPeer"] = peers.map((p) => p.wire.count());
    } finally {
      for (const { wire } of peers) {
        try {
          await wire.detach();
        } catch {}
      }
      for (const { peer, node, session } of peers) {
        try {
          await session.byNode.get(node.did)!.client.call("sfu.callLeave", {
            neighbourhoodUrl: NEIGHBOURHOOD,
            roomName: ROOM_NAME,
          });
        } catch {}
        try {
          await peer.close();
        } catch {}
      }
      await disconnectClusterPeers(clusterSessions);
      if (cluster) {
        try {
          await cluster.shutdown();
        } catch {}
      }
    }

    const endTime = Date.now();
    const distributionOk = metrics["distributionOk"] === true;
    return {
      scenario: "s2-sfu-cascade-4node",
      branch,
      passed: distributionOk,
      startTime,
      endTime,
      durationMs: endTime - startTime - clock.setupMs(),
      metrics: { ...metrics, userSetupMs: clock.setupMs() },
      samples,
      summary:
        `S2: 4-node cascade — peers=${PEER_COUNT}, total=${metrics["totalLanded"]}, ` +
        `[min=${metrics["minPerNodeActual"]}, max=${metrics["maxPerNodeActual"]}] ` +
        `downloadMean=${metrics["downloadMean"]}B (ok=${distributionOk})`,
    };
  },
};

function mean(arr: number[]): number {
  return arr.length ? Math.round(arr.reduce((a, b) => a + b, 0) / arr.length) : 0;
}

function sleep(ms: number): Promise<void> {
  return new Promise((r) => setTimeout(r, ms));
}
