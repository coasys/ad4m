/**
 * `joinWithRenegotiation` against a server on a real socket that stands in for
 * the executor: it publishes a joining peer's first offer while it processes
 * `sfu.callJoin`, only to sockets that already watch for it, and never again.
 */
import { expect } from "chai";
import WebSocket from "ws";
import type { AddressInfo } from "node:net";
import { createRequire } from "node:module";

import { InstrumentedClient } from "../helpers/sfu/client.js";
import { joinWithRenegotiation, JoinNode, RenegotiationPeer } from "../helpers/sfu/renegotiation.js";

// The server class by its name: `ws` exports it so to CommonJS and ESM alike,
// while the installed types declare it only as `WebSocket.Server`.
const { WebSocketServer } = createRequire(import.meta.url)("ws");

const OFFER_EVENT = "sfu-call-renegotiation-offer";
const ROOM = { neighbourhoodUrl: "windtunnel://unit", roomName: "unit-room" };

type JoinBehaviour = { redirectTo: string } | { error: string } | "admit";

class FakeNode {
  private readonly server: WebSocket.Server = new WebSocketServer({ port: 0, host: "127.0.0.1" });
  private readonly watching = new Set<WebSocket>();
  private client!: InstrumentedClient;
  /** Resolves with the params of the first `sfu.callAnswerServerOffer`. */
  readonly answered: Promise<Record<string, unknown>>;
  private resolveAnswered!: (params: Record<string, unknown>) => void;
  /**
   * Resolves when a watcher answers the ping sent after its offer. Client and
   * server share one process, so by then the client has handled the offer frame.
   */
  readonly offerDelivered: Promise<void>;
  private resolveOfferDelivered!: () => void;

  constructor(readonly nodeDid: string, private readonly onJoin: JoinBehaviour) {
    this.answered = new Promise((resolve) => (this.resolveAnswered = resolve));
    this.offerDelivered = new Promise((resolve) => (this.resolveOfferDelivered = resolve));
    this.server.on("connection", (socket: WebSocket) => {
      socket.on("message", (data: WebSocket.Data) => this.handle(socket, JSON.parse(data.toString())));
      socket.on("close", () => this.watching.delete(socket));
    });
  }

  private handle(socket: WebSocket, { id, type, params }: any): void {
    const reply = (body: object) => socket.send(JSON.stringify({ id, ...body }));
    if (type === "events.watch") {
      if (JSON.stringify(params).includes(OFFER_EVENT)) this.watching.add(socket);
      else this.watching.delete(socket);
      reply({ result: true });
    } else if (type === "sfu.callJoin") {
      if (typeof this.onJoin === "object" && "redirectTo" in this.onJoin) {
        reply({ result: { redirectTo: this.onJoin.redirectTo } });
        return;
      }
      for (const watcher of this.watching) {
        watcher.send(JSON.stringify({
          type: OFFER_EVENT,
          ...ROOM,
          offerId: `offer-${this.nodeDid}`,
          sdpOffer: JSON.stringify({ type: "offer", sdp: "server-offer" }),
        }));
        watcher.once("pong", () => this.resolveOfferDelivered());
        watcher.ping();
      }
      if (this.onJoin === "admit") {
        reply({
          result: {
            participantId: `participant-${this.nodeDid}`,
            sdpAnswer: JSON.stringify({ type: "answer", sdp: "join-answer" }),
            streamMapping: [],
          },
        });
      } else {
        reply({ error: { message: this.onJoin.error } });
      }
    } else if (type === "sfu.callAnswerServerOffer") {
      reply({ result: true });
      this.resolveAnswered(params);
    }
  }

  async join(): Promise<JoinNode> {
    if (!this.server.address()) await new Promise((r) => this.server.once("listening", r));
    const port = (this.server.address() as AddressInfo).port;
    this.client = new InstrumentedClient({ port, adminToken: "unit" });
    await this.client.connect();
    return { client: this.client, token: "unit", port, nodeDid: this.nodeDid };
  }

  /** Resolves once the only socket left is the RPC client's. */
  async onlyClientConnected(): Promise<void> {
    while (this.server.clients.size > 1) await new Promise((r) => setTimeout(r, 10));
  }

  async close(): Promise<void> {
    await this.client?.disconnect();
    for (const socket of this.server.clients) socket.terminate();
    await new Promise((r) => this.server.close(r));
  }
}

/** Records the order of the SDP steps. `acceptAnswer` waits for `gate`. */
function recordingPeer(gate: Promise<void> = Promise.resolve()): { peer: RenegotiationPeer; steps: string[] } {
  const steps: string[] = [];
  return {
    steps,
    peer: {
      id: "unit-peer",
      async createOffer() {
        steps.push("createOffer");
        return { type: "offer", sdp: "client-offer" };
      },
      async acceptAnswer(answer) {
        await gate;
        steps.push(`acceptAnswer:${answer.sdp}`);
      },
      async createAnswer(offer) {
        steps.push(`createAnswer:${offer.sdp}`);
        return { type: "answer", sdp: "client-answer" };
      },
    },
  };
}

describe("SFU: join with the renegotiation wire attached first", function () {
  this.timeout(20_000);
  const nodes: FakeNode[] = [];
  const fakeNode = (did: string, onJoin: JoinBehaviour) => {
    const node = new FakeNode(did, onJoin);
    nodes.push(node);
    return node;
  };

  afterEach(async () => {
    await Promise.all(nodes.splice(0).map((n) => n.close()));
  });

  it("answers the offer published during the join, after the join answer", async () => {
    const server = fakeNode("did:a", "admit");
    let openGate!: () => void;
    const { peer, steps } = recordingPeer(new Promise((r) => (openGate = r)));

    const joining = joinWithRenegotiation({ peer, node: await server.join(), ...ROOM });
    await server.offerDelivered;
    // The offer reached the wire while the join answer is still being applied.
    expect(steps).to.deep.equal(["createOffer"]);
    openGate();
    const joined = await joining;
    const answer = await server.answered;
    await joined.wire.detach();

    expect(steps).to.deep.equal([
      "createOffer",
      "acceptAnswer:join-answer",
      "createAnswer:server-offer",
    ]);
    expect(answer.offerId).to.equal("offer-did:a");
    expect(answer.participantId).to.equal("participant-did:a");
    expect(joined.redirects).to.equal(0);
    expect(joined.wire.count()).to.equal(1);
  });

  it("moves the wire to the node a redirect names", async () => {
    const first = fakeNode("did:a", { redirectTo: "did:b" });
    const second = fakeNode("did:b", "admit");
    const targets = [await first.join(), await second.join()];
    const { peer } = recordingPeer();

    const joined = await joinWithRenegotiation({ peer, node: targets[0], redirectTargets: targets, ...ROOM });
    const answer = await second.answered;
    await first.onlyClientConnected();
    await joined.wire.detach();

    expect(joined.landed).to.equal(targets[1]);
    expect(joined.redirects).to.equal(1);
    expect(answer.offerId).to.equal("offer-did:b");
  });

  it("throws on a redirect it has no target for, and leaves no wire", async () => {
    const server = fakeNode("did:a", { redirectTo: "did:elsewhere" });
    const { peer } = recordingPeer();

    const error = await joinWithRenegotiation({ peer, node: await server.join(), ...ROOM })
      .then(() => null, (e: Error) => e);

    expect(error?.message).to.contain("unexpected cascade redirect to did:elsewhere");
    await server.onlyClientConnected();
  });

  it("ends a redirect cycle", async () => {
    const server = fakeNode("did:a", { redirectTo: "did:a" });
    const node = await server.join();
    const { peer } = recordingPeer();

    const error = await joinWithRenegotiation({ peer, node, redirectTargets: [node], ...ROOM })
      .then(() => null, (e: Error) => e);

    expect(error?.message).to.contain("cascade cycle");
    await server.onlyClientConnected();
  });

  it("rejects a failed join while an offer is held, and leaves no wire", async () => {
    const server = fakeNode("did:a", { error: "room is full" });
    const { peer, steps } = recordingPeer();

    const error = await joinWithRenegotiation({ peer, node: await server.join(), ...ROOM })
      .then(() => null, (e: Error) => e);

    expect(error?.message).to.contain("room is full");
    expect(steps).to.deep.equal(["createOffer"]);
    await server.onlyClientConnected();
  });
});
