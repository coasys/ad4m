/**
 * Wires the SFU server-pushed renegotiation pipeline into a wind tunnel peer.
 * Scenarios join through `joinWithRenegotiation`, which attaches the wire
 * before the join.
 *
 * The SFU emits an `sfu-call-renegotiation-offer` event per participant
 * whenever the set of outbound tracks for that participant changes (a
 * new peer joins the room, so the relay now has more tracks to forward).
 * The event carries a fresh SDP offer the client must apply, then post
 * back an answer via `sfu.callAnswerServerOffer`.
 *
 * This module subscribes to the per-peer events_ws stream, filters for
 * the renegotiation topic (the server already targets per-DID), applies
 * the offer to the peer's `RTCPeerConnection`, and pushes the answer.
 */
import type { SfuRoomTarget } from "@coasys/ad4m";
import type { WebRtcPeer } from "./peer.js";
import type { InstrumentedClient } from "./client.js";
import { EventsClient, EventFrame } from "./events.js";

/** What the wire and the join need of a `WebRtcPeer`. */
export type RenegotiationPeer = Pick<WebRtcPeer, "id" | "createOffer" | "createAnswer" | "acceptAnswer">;

interface RenegotiationWireConfig {
  /** Authenticated client used to post the server's answer back. */
  client: InstrumentedClient;
  /** The peer whose `RTCPeerConnection` is being renegotiated. */
  peer: RenegotiationPeer;
  /** Per-user JWT — same as `client.adminToken`, used by the events WS. */
  token: string;
  /** Executor WS port. */
  port: number;
  host?: string;
  neighbourhoodUrl: string;
  roomName: string;
  /**
   * Offers wait for this promise before they are applied, so an offer meets a
   * peer that has applied the join answer. `false` drops them: that join made
   * no session here.
   */
  holdUntil: Promise<boolean>;
}

export interface RenegotiationWire {
  /** Disconnects the events WS and stops listening. */
  detach: () => Promise<void>;
  /** Number of renegotiations applied so far. */
  count: () => number;
  /** Number of renegotiation attempts that failed. */
  failures: () => number;
}

async function wireRenegotiation(cfg: RenegotiationWireConfig): Promise<RenegotiationWire> {
  const events = new EventsClient({
    port: cfg.port,
    host: cfg.host,
    token: cfg.token,
  });
  await events.connect();

  let applied = 0;
  let failed = 0;
  let pending: Promise<void> = Promise.resolve();

  const off = events.on("sfu-call-renegotiation-offer", (frame: EventFrame) => {
    pending = pending.then(() => applyOffer(frame).catch((e) => {
      failed += 1;
      console.error(`[renegotiation:${cfg.peer.id}] apply failed:`, e);
    }));
  });
  // The executor sends no event until it applied this socket's watch.
  await events.watchApplied();

  async function applyOffer(frame: EventFrame): Promise<void> {
    if (frame.neighbourhoodUrl !== cfg.neighbourhoodUrl) return;
    if (frame.roomName !== cfg.roomName) return;
    if ((await cfg.holdUntil) === false) return;
    const sdpOfferJson = frame.sdpOffer;
    if (typeof sdpOfferJson !== "string") return;
    const offer = JSON.parse(sdpOfferJson) as RTCSessionDescriptionInit;
    const answer = await cfg.peer.createAnswer(offer);
    await cfg.client.call("sfu.callAnswerServerOffer", {
      neighbourhoodUrl: cfg.neighbourhoodUrl,
      roomName: cfg.roomName,
      offerId: frame.offerId,
      sdpAnswer: JSON.stringify(answer),
    });
    applied += 1;
  }

  return {
    async detach() {
      off();
      // Drain in-flight renegotiations before tearing the WS down so
      // the SFU doesn't see an orphaned offer.
      try {
        await pending;
      } catch {
        /* logged above */
      }
      await events.disconnect();
    },
    count() {
      return applied;
    },
    failures() {
      return failed;
    },
  };
}

/** One node a peer can join: the user's connection and credentials there. */
export interface JoinNode {
  client: InstrumentedClient;
  token: string;
  /** Executor WS port. */
  port: number;
  host?: string;
  /** The node's cascade DID, which a redirect names. */
  nodeDid?: string;
}

export interface JoinReply {
  sdpAnswer: string;
  participantId: string;
  /** The room the session is in; its rosters, data and migrations name it. */
  roomInstance: string;
  redirectTo?: string;
  streamMapping: string[];
  /** Where the joined room is, with its key: another executor's join takes it as `target`. */
  room?: SfuRoomTarget;
}

export interface WiredJoinConfig<N extends JoinNode> {
  peer: RenegotiationPeer;
  /** The node the first `sfu.callJoin` goes to. */
  node: N;
  neighbourhoodUrl: string;
  roomName: string;
  /** The nodes a cascade redirect may name. Without them a redirect throws. */
  redirectTargets?: N[];
  /** The room to join, as the `room` of another member's join gives it. */
  room?: SfuRoomTarget;
}

export interface WiredJoin<N extends JoinNode> {
  /** The reply of the join that was not redirected. */
  session: JoinReply;
  /** The node that answered it. */
  landed: N;
  /** The wire on that node. The caller detaches it. */
  wire: RenegotiationWire;
  /** Number of redirects followed. */
  redirects: number;
  /** Time spent in the `sfu.callJoin` calls. */
  joinMs: number;
}

/**
 * Joins a room with the renegotiation wire attached first.
 *
 * The SFU publishes a joining peer's first offer as soon as it processes the
 * join. A wire attached after the join misses that offer, and the SFU sends it
 * again only after its retry delay. So the wire listens on a node before the
 * join goes there, moves with each cascade redirect, and holds offers until
 * the join answer is applied. A join that throws leaves no wire behind.
 */
export async function joinWithRenegotiation<N extends JoinNode>(
  cfg: WiredJoinConfig<N>,
): Promise<WiredJoin<N>> {
  const offer = await cfg.peer.createOffer();
  const maxRedirects = cfg.redirectTargets?.length ?? 0;
  let node = cfg.node;
  let redirects = 0;
  let joinMs = 0;

  for (;;) {
    let settle!: (apply: boolean) => void;
    const holdUntil = new Promise<boolean>((resolve) => (settle = resolve));
    const wire = await wireRenegotiation({
      client: node.client,
      peer: cfg.peer,
      token: node.token,
      port: node.port,
      host: node.host,
      neighbourhoodUrl: cfg.neighbourhoodUrl,
      roomName: cfg.roomName,
      holdUntil,
    });
    const detachUnused = async () => {
      // Drops a held offer, which `detach` otherwise waits for.
      settle(false);
      await wire.detach();
    };

    try {
      const sent = Date.now();
      const session = await node.client.call<JoinReply>("sfu.callJoin", {
        neighbourhoodUrl: cfg.neighbourhoodUrl,
        roomName: cfg.roomName,
        sdpOffer: JSON.stringify(offer),
        ...(cfg.room ? { target: cfg.room } : {}),
      });
      joinMs += Date.now() - sent;

      if (!session.redirectTo) {
        await cfg.peer.acceptAnswer(JSON.parse(session.sdpAnswer));
        settle(true);
        return { session, landed: node, wire, redirects, joinMs };
      }

      const target = cfg.redirectTargets?.find((t) => t.nodeDid === session.redirectTo);
      if (!target) {
        throw new Error(`${cfg.peer.id}: unexpected cascade redirect to ${session.redirectTo}`);
      }
      redirects += 1;
      if (redirects > maxRedirects) {
        throw new Error(`${cfg.peer.id}: redirected ${redirects} times, a cascade cycle`);
      }
      node = target;
    } catch (e) {
      await detachUnused();
      throw e;
    }
    await detachUnused();
  }
}
