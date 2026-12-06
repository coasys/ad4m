/**
 * T20: The SDK's `MeshManager` on real libwebrtc, over a signalling channel
 * that loses, delays and reorders messages.
 *
 * T18 and T19 drive peer connections by hand. This scenario runs the SDK's own
 * mesh — the code a `Session` uses in mesh topology — with three agents, each
 * a `MeshManager` on `@roamhq/wrtc` peer connections. The channel between them
 * models telepresence as it behaves: delivery is delayed and reordered, the
 * publisher hears a result for every send, the first description each agent
 * sends to each peer is lost, and so is the first renegotiating offer sent on
 * a connection whose handshake is through.
 *
 *   3 agents join → every pair connects despite the lost handshakes →
 *   audio flows on every pair, both ways → one agent's network changes and one
 *   of its ICE restart offers is lost, then sent again and answered → one pair
 *   is rebuilt by hand and its audio comes back → one agent leaves → the other
 *   two stay connected.
 *
 * The opening offer and answer carry both sides' media, so a connected pair
 * renegotiates only when something asks it to: here a network change, which
 * restarts ICE on each of that agent's pairs. A pair whose restart offer is
 * lost still reads `connected`, and only the offerer can see the offer is
 * pending, so its sweep has to send it again.
 *
 * No executor: the signalling is in-process, so what is under test is the
 * negotiation, the recovery ladder and the media, not the transport.
 *
 * Asserts:
 *   - Every pair reaches `connected` with the opening descriptions dropped.
 *   - The mesh repaired at least one pair to get there.
 *   - Every agent receives audio from both others.
 *   - The renegotiating offer the channel lost is answered by its peer, on the
 *     same connection, and audio still flows on every pair, both ways.
 *   - `reconnect()` rebuilds a pair and its audio comes back both ways.
 *   - After one agent leaves, the remaining pair is still connected.
 */

import { fork } from "node:child_process";
import { createRequire } from "node:module";
import { fileURLToPath } from "node:url";
import { MeshManager, type SignallingChannel } from "@coasys/ad4m";
import { Scenario, ScenarioContext, ScenarioResult } from "../scenario.js";

const require_ = createRequire(import.meta.url);
let wrtc: any;
try {
  wrtc = require_("@roamhq/wrtc");
} catch (_e) {
  wrtc = null;
}

const CALL_ID = "t20-mesh-manager-lossy";
const AGENTS = ["did:test:t20-alice", "did:test:t20-bob", "did:test:t20-carol"];
const CONNECT_TIMEOUT_MS = 90_000;
/** How long the audio frames of each pair are counted for the nightly history. */
const FRAME_WINDOW_MS = 3_000;

/**
 * A `@roamhq/wrtc` peer connection with the spec behaviours the binding lacks
 * and every current browser has, and which perfect negotiation relies on:
 *
 * - `setLocalDescription()` with no argument creates the offer or answer the
 *   signalling state calls for *when it runs*;
 * - an incoming offer in `have-local-offer` rolls the local one back;
 * - both run on one operations chain, so a description applied while an offer
 *   is being created waits its turn instead of racing it.
 */
export function specPeerConnection(configuration: RTCConfiguration): RTCPeerConnection {
  // Host candidates only: the agents share a machine, and CI has no STUN route.
  const pc = new wrtc.RTCPeerConnection({ ...configuration, iceServers: [] });
  const setLocal = pc.setLocalDescription.bind(pc);
  const setRemote = pc.setRemoteDescription.bind(pc);
  let operations: Promise<unknown> = Promise.resolve();
  const chain = <T>(operation: () => Promise<T>): Promise<T> => {
    const result = operations.then(operation);
    operations = result.catch(() => {});
    return result;
  };
  pc.setLocalDescription = (description?: RTCSessionDescriptionInit) =>
    chain(async () => {
      if (description?.sdp) return setLocal(description);
      const type = description?.type ?? (pc.signalingState === "have-remote-offer" ? "answer" : "offer");
      if (type === "rollback") return setLocal({ type: "rollback" });
      return setLocal(type === "offer" ? await pc.createOffer() : await pc.createAnswer());
    });
  pc.setRemoteDescription = (description: RTCSessionDescriptionInit) =>
    chain(async () => {
      if (description.type === "offer" && pc.signalingState === "have-local-offer") {
        await setLocal({ type: "rollback" });
      }
      return setRemote(description);
    });

  /*
   * The binding segfaults when a connection is closed under an operation that
   * is still running, or asked to do anything after it closed — both of which
   * the mesh does on purpose when it rebuilds a pair. A browser answers those
   * with an InvalidStateError, so do that, and close only once the chain has
   * drained.
   */
  let closed = false;
  const refuse = () => Promise.reject(new Error("InvalidStateError: the connection is closed"));
  const closeNative = pc.close.bind(pc);
  const addCandidate = pc.addIceCandidate.bind(pc);
  const guarded = <A extends unknown[], T>(op: (...args: A) => Promise<T>) => (...args: A): Promise<T> =>
    closed ? refuse() : op(...args);
  pc.setLocalDescription = guarded(pc.setLocalDescription);
  pc.setRemoteDescription = guarded(pc.setRemoteDescription);
  pc.addIceCandidate = guarded((candidate: RTCIceCandidateInit) => chain(() => addCandidate(candidate)));
  pc.restartIce = ((restart) => () => {
    if (!closed) restart();
  })(pc.restartIce.bind(pc));
  pc.close = () => {
    if (closed) return;
    closed = true;
    void operations.then(closeNative);
  };
  return pc as RTCPeerConnection;
}

/**
 * Telepresence as the mesh meets it. Every message is delivered after a random
 * delay, so messages overtake each other. The first description each agent
 * sends to each peer is lost, and so is the first renegotiating offer. Every
 * send is reported to its publisher, lost or not — the executor took it, which
 * is all the real transport confirms.
 */
class LossyHub {
  private listeners = new Map<string, Set<(from: string, payload: unknown) => void>>();
  private results = new Map<string, Set<(result: { ok: boolean; ms: number }) => void>>();
  private droppedPairs = new Set<string>();
  /** The connections (`gen`) at either end of a delivered answer: an offer from one renegotiates. */
  private negotiated = new Set<string>();
  dropped = 0;
  delivered = 0;
  /** The renegotiating offer this channel lost, and whether an answer to it has arrived since. */
  lostRenegotiation: { from: string; to: string; gen: string; offer: number; answered: boolean } | null = null;
  private timers = new Set<ReturnType<typeof setTimeout>>();

  channel(selfId: string): SignallingChannel {
    return {
      publish: (payload) => {
        const delay = 20 + Math.random() * 400;
        const { to, kind, gen, peerGen, offer, description } = payload as {
          to?: string;
          kind?: string;
          gen?: string;
          peerGen?: string;
          offer?: number;
          description?: RTCSessionDescriptionInit;
        };
        const pair = `${selfId}->${to}`;
        let lose = kind === "description" && typeof to === "string" && !this.droppedPairs.has(pair);
        if (lose) this.droppedPairs.add(pair);
        // And once, the first renegotiating offer on any pair.
        if (!lose && !this.lostRenegotiation && description?.type === "offer" && this.negotiated.has(gen!)) {
          lose = true;
          this.lostRenegotiation = { from: selfId, to: to!, gen: gen!, offer: offer!, answered: false };
        }

        const timer = setTimeout(() => {
          this.timers.delete(timer);
          for (const cb of this.results.get(selfId) ?? []) cb({ ok: true, ms: delay });
          if (lose) {
            this.dropped += 1;
            return;
          }
          if (description?.type === "answer") {
            this.negotiated.add(gen!).add(peerGen!);
            // Naming the lost offer's connection and number: that offer was
            // sent again, not replaced by a rebuilt pair's.
            const lost = this.lostRenegotiation;
            if (lost && selfId === lost.to && peerGen === lost.gen && offer === lost.offer) lost.answered = true;
          }
          for (const [id, cbs] of this.listeners) {
            if (id === selfId) continue;
            for (const cb of cbs) cb(selfId, JSON.parse(JSON.stringify(payload)));
          }
          this.delivered += 1;
        }, delay);
        this.timers.add(timer);
      },
      onMessage: (cb) => {
        if (!this.listeners.has(selfId)) this.listeners.set(selfId, new Set());
        this.listeners.get(selfId)!.add(cb);
        return () => this.listeners.get(selfId)?.delete(cb);
      },
      onPublishResult: (cb) => {
        if (!this.results.has(selfId)) this.results.set(selfId, new Set());
        this.results.get(selfId)!.add(cb);
        return () => this.results.get(selfId)?.delete(cb);
      },
    };
  }

  close() {
    for (const timer of this.timers) clearTimeout(timer);
    this.timers.clear();
  }
}

interface Agent {
  id: string;
  mesh: MeshManager;
  stopAudio: () => void;
  /** Tell this agent's mesh the network changed, as the API client does. */
  changeNetwork: () => void;
  recoveries: { peer: string; rung: string }[];
  /** Audio frames received, per remote agent. */
  frames: Map<string, number>;
  sinks: any[];
}

export function syntheticAudio(toneHz: number): { stream: MediaStream; stop: () => void } {
  const source = new wrtc.nonstandard.RTCAudioSource();
  const track = source.createTrack();
  const sampleRate = 48_000;
  const samplesPerFrame = sampleRate / 100;
  let t = 0;
  const timer = setInterval(() => {
    const samples = new Int16Array(samplesPerFrame);
    for (let i = 0; i < samplesPerFrame; i++) {
      samples[i] = Math.round(Math.sin(2 * Math.PI * toneHz * t) * 8000);
      t += 1 / sampleRate;
    }
    source.onData({ samples, sampleRate, bitsPerSample: 16, channelCount: 1, numberOfFrames: samplesPerFrame });
  }, 10);
  return {
    stream: new wrtc.MediaStream([track]),
    stop: () => {
      clearInterval(timer);
      track.stop();
    },
  };
}

function allConnected(agents: Agent[]): boolean {
  return agents.every((agent) => {
    const states = agent.mesh.peerStates();
    return agents.every((other) => other === agent || states.get(other.id) === "connected");
  });
}

async function waitFor(condition: () => boolean, timeoutMs: number, what: string): Promise<number> {
  const start = Date.now();
  while (!condition()) {
    if (Date.now() - start > timeoutMs) throw new Error(`Timed out after ${timeoutMs}ms waiting for ${what}`);
    await sleep(100);
  }
  return Date.now() - start;
}

/**
 * Count audio frames arriving from each remote agent, on whatever audio
 * tracks that agent's stream holds now. Called repeatedly: a rebuilt pair has
 * a new stream, and its tracks arrive as it negotiates.
 */
function listen(agent: Agent): void {
  // A sink left on a track whose connection a rebuild closed is another way
  // to crash the binding, so drop sinks for tracks no participant holds.
  const current = new Set(agent.mesh.getParticipants().flatMap((p) => p.stream.getAudioTracks()));
  agent.sinks = agent.sinks.filter((sink) => {
    if (current.has(sink.track)) return true;
    sink.stop();
    return false;
  });
  for (const participant of agent.mesh.getParticipants()) {
    if (!agent.frames.has(participant.did)) agent.frames.set(participant.did, 0);
    for (const track of participant.stream.getAudioTracks()) {
      if (agent.sinks.some((sink) => sink.track === track)) continue;
      const sink = new wrtc.nonstandard.RTCAudioSink(track);
      sink.track = track;
      sink.ondata = () => agent.frames.set(participant.did, (agent.frames.get(participant.did) ?? 0) + 1);
      agent.sinks.push(sink);
    }
  }
}

function hearsEveryone(agents: Agent[]): boolean {
  for (const agent of agents) listen(agent);
  return agents.every((agent) => agents.every((other) => other === agent || (agent.frames.get(other.id) ?? 0) > 0));
}

/**
 * How many times a run may be lost to the binding crashing before the
 * scenario fails. An assertion failure is never retried.
 */
const BINDING_CRASH_RETRIES = 1;

export const t20MeshManagerLossy: Scenario = {
  id: "t20",
  name: "Mesh manager over a lossy channel",
  description: "SDK MeshManager, 3 agents on libwebrtc, with lost, delayed and reordered signalling",
  managesOwnEnvironment: true,

  /*
   * In a child process. About one run in fifteen, `@roamhq/wrtc` segfaults
   * inside its own native code while the mesh rebuilds connections — a
   * crash in the test binding, which no browser shares. In-process, that
   * takes down every other SFU scenario in the mocha run with it.
   */
  async run(ctx: ScenarioContext): Promise<ScenarioResult> {
    const child = fileURLToPath(new URL("./t20-child.ts", import.meta.url));
    const crashes: string[] = [];
    for (let attempt = 0; attempt <= BINDING_CRASH_RETRIES; attempt += 1) {
      const outcome = await new Promise<{ result?: ScenarioResult; signal?: string | null; code?: number | null }>((resolve) => {
        const proc = fork(child, [ctx.branch], { execArgv: process.execArgv, stdio: "inherit" });
        let result: ScenarioResult | undefined;
        proc.on("message", (message) => { result = message as ScenarioResult; });
        proc.on("exit", (code, signal) => resolve({ result, signal, code }));
      });
      if (outcome.result) {
        if (crashes.length) outcome.result.metrics["binding_crashes"] = crashes;
        return outcome.result;
      }
      crashes.push(outcome.signal ?? `exit ${outcome.code}`);
      console.warn(`[t20] run ${attempt + 1} lost to the libwebrtc binding (${crashes.at(-1)})`);
    }
    throw new Error(`T20 never completed: the libwebrtc binding crashed every run (${crashes.join(", ")})`);
  },
};

/** The scenario itself, run in the child (see `t20-child.ts`). */
export async function runLossyMesh(branch: string): Promise<ScenarioResult> {
  const startTime = Date.now();
  const samples: ScenarioResult["samples"] = [];
  const metrics: Record<string, unknown> = {};
  const failures: string[] = [];

  if (!wrtc?.nonstandard) {
    throw new Error("T20 needs @roamhq/wrtc (npm install --include=optional).");
  }

  // The mesh constructs `MediaStream`s for its outbound and inbound tracks.
  const previousMediaStream = (globalThis as any).MediaStream;
  (globalThis as any).MediaStream = wrtc.MediaStream;

  const hub = new LossyHub();
  const agents: Agent[] = [];

  try {
    for (const [i, id] of AGENTS.entries()) {
      const audio = syntheticAudio(440 + 220 * i);
      const networkListeners = new Set<() => void>();
      const mesh = new MeshManager({
        channel: hub.channel(id),
        callId: CALL_ID,
        selfId: id,
        createPeerConnection: specPeerConnection,
        sweepMs: 500,
        onNetworkChange: (callback) => {
          networkListeners.add(callback);
          return () => networkListeners.delete(callback);
        },
      });
      const changeNetwork = () => {
        for (const callback of networkListeners) callback();
      };
      const agent: Agent = { id, mesh, stopAudio: audio.stop, changeNetwork, recoveries: [], frames: new Map(), sinks: [] };
      mesh.on("peer-recovery", (peer: string, attempt: { rung: string }) => {
        agent.recoveries.push({ peer, rung: attempt.rung });
      });
      mesh.on("error", (error: Error) => console.warn(`[t20] ${id}: ${error.message}`));
      await mesh.join(audio.stream);
      agents.push(agent);
    }

    // ── Every pair connects, though every opening description was lost ──
    for (const agent of agents) agent.mesh.setRoster(AGENTS);
    const connectMs = await waitFor(() => allConnected(agents), CONNECT_TIMEOUT_MS, "every pair to connect");
    samples.push({ name: "mesh_connected", durationMs: connectMs, timestamp: Date.now() });

    const repairs = agents.flatMap((agent) => agent.recoveries);
    metrics["descriptions_dropped"] = hub.dropped;
    metrics["messages_delivered"] = hub.delivered;
    metrics["repairs"] = repairs.length;
    metrics["repair_rungs"] = [...new Set(repairs.map((repair) => repair.rung))];
    if (hub.dropped === 0) failures.push("the channel dropped no description, so recovery was not exercised");
    if (repairs.length === 0) failures.push("every pair connected without a repair, despite lost descriptions");

    // ── Audio flows on every pair, both ways ─────────────────────────
    try {
      const audioMs = await waitFor(() => hearsEveryone(agents), CONNECT_TIMEOUT_MS, "audio on every pair");
      samples.push({ name: "audio_everywhere", durationMs: connectMs + audioMs, timestamp: Date.now() });
    } catch (error) {
      failures.push(error instanceof Error ? error.message : String(error));
    }
    // A rate, over a window the same length every run. The count at the moment the
    // last pair is first heard is the poll's, not the mesh's: it reads about ten frames.
    for (const agent of agents) agent.frames.clear();
    await new Promise((resolve) => setTimeout(resolve, FRAME_WINDOW_MS));
    for (const agent of agents) {
      for (const other of agents) {
        if (other !== agent) metrics[`window_frames_${short(agent.id)}_from_${short(other.id)}`] = agent.frames.get(other.id) ?? 0;
      }
    }

    // ── A connected pair recovers a lost renegotiating offer ─────────
    // Carol is the polite side of both her pairs: the repair of a connected
    // pair does not wait for the impolite one, which cannot see the offer.
    const [alice, bob, carol] = agents;
    try {
      carol.changeNetwork();
      // Without this wait failing, the scenario could pass having never lost
      // the renegotiation it exists to test.
      await waitFor(() => hub.lostRenegotiation !== null, CONNECT_TIMEOUT_MS, "a renegotiating offer to lose");
      const recoveryMs = await waitFor(
        () => hub.lostRenegotiation!.answered,
        CONNECT_TIMEOUT_MS,
        "the lost renegotiating offer to be answered",
      );
      samples.push({ name: "renegotiation_recovery", durationMs: recoveryMs, timestamp: Date.now() });
      for (const agent of agents) agent.frames.clear();
      await waitFor(() => hearsEveryone(agents), CONNECT_TIMEOUT_MS, "audio on every pair after the renegotiation");
    } catch (error) {
      failures.push(error instanceof Error ? error.message : String(error));
    }
    metrics["renegotiations_dropped"] = hub.lostRenegotiation ? 1 : 0;
    metrics["renegotiation_answered"] = hub.lostRenegotiation?.answered ?? false;

    // ── A pair rebuilt by hand reconnects, and its audio comes back ──
    const before = alice.mesh.getParticipants().find((p) => p.did === bob.id)?.stream;
    // Off the tracks this rebuild is about to close (see `listen`).
    for (const agent of [alice, bob]) {
      for (const sink of agent.sinks) sink.stop();
      agent.sinks = [];
    }
    alice.mesh.reconnect(bob.id);
    alice.frames.delete(bob.id);
    bob.frames.delete(alice.id);
    try {
      const reconnectMs = await waitFor(() => hearsEveryone([alice, bob]), CONNECT_TIMEOUT_MS, "alice and bob to hear each other again");
      samples.push({ name: "reconnect", durationMs: reconnectMs, timestamp: Date.now() });
    } catch (error) {
      failures.push(error instanceof Error ? error.message : String(error));
    }
    const after = alice.mesh.getParticipants().find((p) => p.did === bob.id)?.stream;
    if (!after || after === before) failures.push("reconnect did not give alice a new stream from bob");

    // ── One agent leaves; the others stay connected ───────────────────
    await carol.mesh.leave();
    alice.mesh.setRoster([alice.id, bob.id]);
    bob.mesh.setRoster([alice.id, bob.id]);
    await sleep(1_000);
    if (alice.mesh.getParticipants().length !== 1) failures.push("alice still holds carol after she left");
    if (alice.mesh.peerStates().get(bob.id) !== "connected") failures.push("alice and bob dropped when carol left");
  } catch (error) {
    failures.push(error instanceof Error ? error.message : String(error));
  } finally {
    for (const agent of agents) {
      for (const sink of agent.sinks) sink.stop();
      agent.stopAudio();
      await agent.mesh.destroy();
    }
    hub.close();
    (globalThis as any).MediaStream = previousMediaStream;
  }

  const passed = failures.length === 0;
  metrics["failures"] = failures;
  const endTime = Date.now();
  return {
    scenario: "t20",
    branch,
    startTime,
    endTime,
    durationMs: endTime - startTime,
    passed,
    metrics,
    samples,
    summary: passed
      ? `3-agent mesh connected over a lossy channel (${metrics["repairs"]} repairs), audio on every pair, a lost renegotiation recovered, reconnect and leave clean`
      : `FAILED: ${failures.join("; ")} — ${JSON.stringify(metrics)}`,
  };
}

function short(did: string): string {
  return did.split("-").pop() ?? did;
}

function sleep(ms: number): Promise<void> {
  return new Promise((resolve) => setTimeout(resolve, ms));
}
