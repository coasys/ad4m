/**
 * Per-peer user provisioning for the wind tunnel.
 *
 * A host has no email sign-up: a participant is a tenant that joins the
 * host with an identity of its own (`host.join`) and signs in with that
 * identity's device key (`user.loginWithKey`), which `TenantFactory.mint`
 * does (`helpers/tenants.ts`).  The wind tunnel follows the same flow so
 * each synthetic peer has a real distinct `did`, the SFU sees genuine
 * multi-user calls, and no admin escape hatches are needed.
 *
 * Each `PeerSession` carries:
 *   - the tenant's session token,
 *   - the tenant's managed-agent `did` on the host,
 *   - an authenticated `InstrumentedClient` opened with that token.
 *
 * The host must have started with `tenants.executorEnv()`; `admin` must
 * already be connected and authorised, and the host must be multi-user.
 */

import { Ad4mClient } from "@coasys/ad4m";
import { baseUrl } from "../../utils/utils.js";
import type { TenantFactory } from "../tenants.js";
import { InstrumentedClient } from "./client.js";
import type { JoinNode } from "./renegotiation.js";

export interface PeerSession {
  /** Stable identifier used in logging — e.g. `t1-peer-3`. */
  label: string;
  /** The tenant's session token (`user.loginWithKey`). */
  token: string;
  /** The tenant's managed agent DID on the host. */
  did: string;
  /** Authenticated client opened with `token`. */
  client: InstrumentedClient;
}

interface ProvisionOptions {
  /** Admin client of the host.  Must already be connected. */
  admin: InstrumentedClient;
  /** Mints the tenants; the host started with its `executorEnv()`. */
  tenants: TenantFactory;
  /** Port the executor is listening on. */
  port: number;
  host?: string;
  /** Number of peers to provision. */
  count: number;
  /** Label prefix — `<prefix>-<i>`.  Default `"peer"`. */
  labelPrefix?: string;
}

/**
 * `count` tenants of the host at `node`, free of charge (as the other wind-tunnel hosts run), each
 * with an `InstrumentedClient` on its session token.
 */
async function mintTenants(
  tenants: TenantFactory,
  node: { port: number; host?: string; admin: InstrumentedClient },
  label: string,
  count: number,
): Promise<{ token: string; did: string; client: InstrumentedClient }[]> {
  const admin = new Ad4mClient(baseUrl(node.port), node.admin.config.adminToken);
  try {
    const minted = await tenants.mintMany({ admin, port: node.port }, label, count);
    const peers = [];
    for (const tenant of minted) {
      await admin.runtime.setUserFreeAccess(tenant.did, true);
      const client = new InstrumentedClient({
        port: node.port,
        host: node.host ?? "127.0.0.1",
        adminToken: tenant.token,
      });
      await client.connect();
      peers.push({ token: tenant.token, did: tenant.did, client });
    }
    return peers;
  } finally {
    admin.close();
  }
}

export async function provisionPeers(opts: ProvisionOptions): Promise<PeerSession[]> {
  const labelPrefix = opts.labelPrefix ?? "peer";
  const minted = await mintTenants(
    opts.tenants,
    { port: opts.port, host: opts.host, admin: opts.admin },
    labelPrefix,
    opts.count,
  );
  return minted.map((peer, i) => ({ label: `${labelPrefix}-${i}`, ...peer }));
}

export async function disconnectPeers(sessions: PeerSession[]): Promise<void> {
  for (const s of sessions) {
    try {
      await s.client.disconnect();
    } catch {
      /* best-effort */
    }
  }
}

/**
 * Register provisioned peers as neighbourhood members via
 * `sfu.ensureMembership`.
 *
 * Must run AFTER provisioning peers and BEFORE `sfu.callJoin`.  Each
 * peer's DID gets written into the perspective_handle owners list for
 * `neighbourhoodUrl` — the same data store that `callJoin` queries.
 */
export async function registerSfuMembers(opts: {
  admin: InstrumentedClient;
  neighbourhoodUrl: string;
  sessions: PeerSession[];
}): Promise<void> {
  for (const s of opts.sessions) {
    await opts.admin.call("sfu.ensureMembership", {
      neighbourhoodUrl: opts.neighbourhoodUrl,
      did: s.did,
    });
  }
}

export interface ClusterNodeAuth {
  /** Cluster identifier (matches the DID/label of the SFU node). */
  nodeId: string;
  /** Admin client to this executor (already connected). */
  admin: InstrumentedClient;
  /** WS port for this executor. */
  port: number;
  /** Host (defaults to 127.0.0.1). */
  host?: string;
}

export interface ClusterPeerSession {
  /** Stable label, e.g. `t3-peer-3`. */
  label: string;
  /** Per-node tenant state.  Each node has its own tenant (own identity, own DID)
   *  and its own token, and we open a fresh client per node so any node can be
   *  used for callJoin / callLeave. */
  byNode: Map<string, { token: string; did: string; client: InstrumentedClient }>;
}

/**
 * Provision N peers across an entire SFU cluster.  Each peer is a tenant
 * of every cluster node so it can callJoin to any node (handy for cascade
 * scenarios where peers may follow redirects).  Each node mints its own
 * identity, DID and token for the peer.
 *
 * Returns the sessions plus a convenience helper `pickClient(peer,
 * nodeId)` for scenario code.
 */
export async function provisionClusterPeers(opts: {
  nodes: ClusterNodeAuth[];
  /** Mints the tenants; every node started with its `executorEnv()`. */
  tenants: TenantFactory;
  count: number;
  labelPrefix?: string;
}): Promise<ClusterPeerSession[]> {
  const labelPrefix = opts.labelPrefix ?? "peer";
  const out: ClusterPeerSession[] = Array.from({ length: opts.count }, (_, i) => ({
    label: `${labelPrefix}-${i}`,
    byNode: new Map(),
  }));
  for (const node of opts.nodes) {
    const minted = await mintTenants(opts.tenants, node, `${labelPrefix}-${node.nodeId}`, opts.count);
    minted.forEach((peer, i) => out[i].byNode.set(node.nodeId, peer));
  }
  return out;
}

export async function disconnectClusterPeers(sessions: ClusterPeerSession[]): Promise<void> {
  for (const s of sessions) {
    for (const [, entry] of s.byNode) {
      try {
        await entry.client.disconnect();
      } catch {
        /* best-effort */
      }
    }
  }
}

/**
 * A cluster peer's endpoint on one node, as `joinWithRenegotiation` takes it.
 * `nodeKey` is the `nodeId` the peer was provisioned under on that node.
 */
export function clusterJoinNode(
  session: ClusterPeerSession,
  node: { did: string; port: number },
  nodeKey: string,
): JoinNode {
  const entry = session.byNode.get(nodeKey);
  if (!entry) {
    throw new Error(`${session.label}: no cluster auth for node ${nodeKey}`);
  }
  return {
    client: entry.client,
    token: entry.token,
    port: node.port,
    host: entry.client.config.host,
    nodeDid: node.did,
  };
}

/**
 * Register cluster-provisioned peers as neighbourhood members on every
 * node via `sfu.ensureMembership`.
 *
 * Each node generates its own DID for each user (independent keypairs),
 * so we must register EACH node's DID on EVERY node.  A peer calling
 * `callJoin` on node B presents node B's JWT, which carries node B's
 * DID — if we only registered node A's DID, node B would reject.
 */
export async function registerClusterSfuMembers(opts: {
  nodes: { nodeId: string; admin: InstrumentedClient }[];
  neighbourhoodUrl: string;
  sessions: ClusterPeerSession[];
}): Promise<void> {
  for (const session of opts.sessions) {
    // Collect ALL DIDs this user has across the cluster.
    const allDids = new Set<string>();
    for (const [, entry] of session.byNode) {
      allDids.add(entry.did);
    }
    // Register every DID on every node so the user can join anywhere.
    for (const did of allDids) {
      for (const node of opts.nodes) {
        await node.admin.call("sfu.ensureMembership", {
          neighbourhoodUrl: opts.neighbourhoodUrl,
          did,
        });
      }
    }
  }
}
