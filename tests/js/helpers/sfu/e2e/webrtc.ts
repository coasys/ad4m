/**
 * Browser WebRTC for the SDK under Node, from `@roamhq/wrtc`.
 *
 * The SDK builds its connections from the globals a browser provides. The
 * binding lacks three behaviours every current browser has, and the mesh's
 * perfect negotiation relies on all three, so the connection it hands out
 * adds them:
 *
 * - `setLocalDescription()` with no argument creates the offer or answer
 *   the signalling state calls for when it runs;
 * - an offer arriving in `have-local-offer` rolls the local one back;
 * - operations run one at a time on one chain.
 *
 * It also guards two ways the binding crashes where a browser would throw:
 * an operation on a closed connection, and closing under a running
 * operation. ICE uses host candidates only: every agent here shares a
 * machine, and test hosts may have no route to a STUN server. The exception
 * is a process that asked for the relay only (`useRelayOnly`): it keeps the
 * ICE servers the SDK passes and uses nothing but their relay.
 *
 * It fires `iceconnectionstatechange` for each ICE state it reports, as a
 * browser does. The binding fires the event when libwebrtc's legacy ICE
 * state changes, but `iceConnectionState` returns the standardized state,
 * which libwebrtc changes just after. A listener can read the old state,
 * and then no event comes for the new one (see `ICE_STATE_RECHECK_MS`).
 */

import { wrtc } from "./media.js";
import type { LocalCandidate, SentMedia } from "./protocol.js";

/** The peer connections this process holds open. */
const open = new Set<RTCPeerConnection>();

/**
 * After each ICE state event, look at the state again at these times and
 * fire one more event if it is not the state the last event showed. In E17
 * the event of a cut read "completed" and the state was "disconnected" 2 ms
 * later; without a second event the SDK never restarted ICE.
 */
const ICE_STATE_RECHECK_MS = [10, 100, 1_000];

/** The next offer a connection of this process creates fails (`failNextOffer`). */
let offerFails = false;

/** Make the next `createOffer` in this process fail, as one a browser cannot make. */
export function failNextOffer(): void {
  offerFails = true;
}

/** The connections this process makes from now on use only the relay of their ICE servers. */
let relayOnly = false;

/** As for a caller whose UDP to the SFU is blocked: only relay candidates, from the configured ICE servers. */
export function useRelayOnly(): void {
  relayOnly = true;
}

/** Each open connection's selected candidate pair, read from WebRTC's own stats. */
async function selectedPairs(): Promise<{ local: any; remote: any }[]> {
  const pairs: { local: any; remote: any }[] = [];
  for (const pc of open) {
    const stats = (await pc.getStats().catch(() => new Map())) as Map<string, any>;
    const transport = [...stats.values()].find((s) => s.type === "transport");
    const pair =
      stats.get(transport?.selectedCandidatePairId) ??
      [...stats.values()].find((s) => s.type === "candidate-pair" && s.nominated && s.state === "succeeded");
    if (pair) pairs.push({ local: stats.get(pair.localCandidateId), remote: stats.get(pair.remoteCandidateId) });
  }
  return pairs;
}

/**
 * Where this process's media goes: for each open connection, the remote
 * address (`ip:port`) of its selected candidate pair.
 */
export async function selectedRemoteAddresses(): Promise<string[]> {
  return (await selectedPairs()).flatMap(({ remote }) => (remote ? [`${remote.ip ?? remote.address}:${remote.port}`] : []));
}

/**
 * How this process's media leaves it: the local candidate of each open
 * connection's selected pair.
 */
export async function selectedLocalCandidates(): Promise<LocalCandidate[]> {
  return (await selectedPairs()).flatMap(({ local }) =>
    local ? [{ candidateType: local.candidateType, relayProtocol: local.relayProtocol ?? null }] : []);
}

/**
 * What this process's connections have sent so far, from WebRTC's outbound-rtp
 * stats: the payload bytes and RTP packets of its audio, and of each video
 * simulcast layer by rid. Two reads give a layer's rate over the time between.
 */
export async function sentMedia(): Promise<SentMedia> {
  const sent: SentMedia = { audio: { bytes: 0, packets: 0 }, video: {} };
  for (const pc of open) {
    const stats = (await pc.getStats().catch(() => new Map())) as Map<string, any>;
    for (const s of stats.values()) {
      if (s.type !== "outbound-rtp") continue;
      const bytes = s.bytesSent ?? 0;
      const packets = s.packetsSent ?? 0;
      if (s.kind === "audio") {
        sent.audio.bytes += bytes;
        sent.audio.packets += packets;
      } else if (s.kind === "video" && s.rid) {
        const layer = (sent.video[s.rid] ??= { bytes: 0, packets: 0 });
        layer.bytes += bytes;
        layer.packets += packets;
      }
    }
  }
  return sent;
}

export function specPeerConnection(configuration: RTCConfiguration = {}): RTCPeerConnection {
  const pc = new wrtc.RTCPeerConnection(
    relayOnly ? { ...configuration, iceTransportPolicy: "relay" } : { ...configuration, iceServers: [] },
  );
  open.add(pc);
  const setLocal = pc.setLocalDescription.bind(pc);
  const setRemote = pc.setRemoteDescription.bind(pc);
  const addCandidate = pc.addIceCandidate.bind(pc);
  const closeNative = pc.close.bind(pc);
  const restartIce = pc.restartIce.bind(pc);
  const createOffer = pc.createOffer.bind(pc);

  let operations: Promise<unknown> = Promise.resolve();
  const chain = <T>(operation: () => Promise<T>): Promise<T> => {
    const result = operations.then(operation);
    operations = result.catch(() => {});
    return result;
  };
  let closed = false;
  const guarded = <A extends unknown[], T>(op: (...args: A) => Promise<T>) => (...args: A): Promise<T> =>
    closed ? Promise.reject(new Error("InvalidStateError: the connection is closed")) : op(...args);

  pc.setLocalDescription = guarded((description?: RTCSessionDescriptionInit) =>
    chain(async () => {
      if (description?.sdp) return setLocal(description);
      const type = description?.type ?? (pc.signalingState === "have-remote-offer" ? "answer" : "offer");
      if (type === "rollback") return setLocal({ type: "rollback" });
      return setLocal(type === "offer" ? await pc.createOffer() : await pc.createAnswer());
    }));
  pc.setRemoteDescription = guarded((description: RTCSessionDescriptionInit) =>
    chain(async () => {
      if (description.type === "offer" && pc.signalingState === "have-local-offer") {
        await setLocal({ type: "rollback" });
      }
      return setRemote(description);
    }));
  pc.addIceCandidate = guarded((candidate: RTCIceCandidateInit) => chain(() => addCandidate(candidate)));
  pc.createOffer = ((options?: RTCOfferOptions) => {
    if (!offerFails) return createOffer(options);
    offerFails = false;
    return Promise.reject(new Error("OperationError: the offer could not be created"));
  }) as RTCPeerConnection["createOffer"];
  pc.restartIce = () => {
    if (!closed) restartIce();
  };
  pc.close = () => {
    if (closed) return;
    closed = true;
    open.delete(pc);
    void operations.then(closeNative);
  };
  // Always, not only with E2E_DEBUG: a session that does not recover from an
  // outage is a flake to diagnose from CI's log, and the SDK acts on these
  // states (E6, CI job 53158). A handful of lines per connection.
  const who = process.env.E2E_WHO ?? String(process.pid);
  (pc as any).addEventListener?.("iceconnectionstatechange", () => {
    console.log(`[e2e ${who}] ${new Date().toISOString().slice(11, 23)} ICE ${pc.iceConnectionState}`);
  });
  let shown = pc.iceConnectionState;
  let events = 0;
  (pc as any).addEventListener?.("iceconnectionstatechange", () => {
    shown = pc.iceConnectionState;
    const event = (events += 1);
    for (const ms of ICE_STATE_RECHECK_MS) {
      setTimeout(() => {
        if (closed || event !== events || pc.iceConnectionState === shown) return;
        (pc as any).dispatchEvent({ type: "iceconnectionstatechange", target: pc });
      }, ms).unref();
    }
  });
  if (process.env.E2E_DEBUG) trace(pc);
  return pc as RTCPeerConnection;
}

/**
 * With `E2E_DEBUG` set: log each description's media sections (with their
 * simulcast rids), each arriving track, and every 5 s the video layers sent.
 */
let traced = 0;

function trace(pc: any): void {
  const who = process.env.E2E_WHO ?? String(process.pid);
  const sections = (sdp?: string) =>
    (sdp ?? "").split(/^m=/m).slice(1).map((s) => {
      const rids = [...s.matchAll(/^a=rid:(\S+) (send|recv)/gm)].map((m) => `${m[1]}/${m[2]}`).join(",");
      return `${s.split(" ")[0]}:${/a=mid:(\S+)/.exec(s)?.[1]}:${/a=(sendrecv|sendonly|recvonly|inactive)/.exec(s)?.[1]}:${/a=msid:(\S+)/.exec(s)?.[1]?.slice(0, 8) ?? "-"}${rids ? `[${rids}]` : ""}`;
    }).join(" ");
  const layers: NodeJS.Timeout = setInterval(async () => {
    if (pc.connectionState === "closed") return clearInterval(layers);
    const sent: string[] = [];
    (await pc.getStats().catch(() => new Map())).forEach((s: any) => {
      if (s.type === "outbound-rtp" && s.kind === "video") sent.push(`${s.rid ?? "-"}:${s.frameWidth ?? "?"}x${s.frameHeight ?? "?"}:${s.framesSent ?? 0}f`);
    });
    if (sent.length) console.log(`[e2e ${who}] video sent ${sent.join(" ")}`);
  }, 5_000);
  layers.unref();
  // Which connection, which session version, which DTLS role: enough to tell
  // a description applied to the wrong offer.
  const id = `pc${(traced += 1)}`;
  const origin = (sdp?: string) =>
    `o=${/^o=\S+ (\S+) (\S+)/m.exec(sdp ?? "")?.slice(1).join("/") ?? "?"} setup=${/a=setup:(\S+)/.exec(sdp ?? "")?.[1] ?? "?"}`;
  const setLocal = pc.setLocalDescription;
  pc.setLocalDescription = async (d?: RTCSessionDescriptionInit) => {
    const result = await setLocal(d);
    const local = pc.localDescription;
    console.log(`[e2e ${who}] ${id} local ${local?.type} ${origin(local?.sdp)}: ${sections(local?.sdp)}`);
    if (process.env.E2E_DEBUG === "stack") console.log(`[e2e ${who}] ${id} caller:${new Error().stack?.split("\n").slice(2, 7).join(" <")}`);
    return result;
  };
  const setRemote = pc.setRemoteDescription;
  pc.setRemoteDescription = async (d: RTCSessionDescriptionInit) => {
    console.log(`[e2e ${who}] ${id} remote ${d.type} ${origin(d.sdp)} in ${pc.signalingState}: ${sections(d.sdp)}`);
    try {
      return await setRemote(d);
    } catch (error) {
      console.log(`[e2e ${who}] ${id} remote ${d.type} refused: ${(error as Error).message}`);
      throw error;
    }
  };
  let handler: any = null;
  pc.addEventListener("track", (e: any) => {
    console.log(`[e2e ${who}] track ${e.track.kind} mid=${e.transceiver?.mid} stream=${e.streams[0]?.id?.slice(0, 8)}`);
    handler?.(e);
  });
  Object.defineProperty(pc, "ontrack", {
    configurable: true,
    get: () => handler,
    set: (fn) => { handler = fn; },
  });
}

/** Give this process the WebRTC globals the SDK expects of a browser. */
export function installWebRtc(observe?: (pc: RTCPeerConnection) => void): void {
  const g = globalThis as any;
  // A function returning an object works with `new`, which is how the SDK calls it.
  g.RTCPeerConnection = function RTCPeerConnection(configuration?: RTCConfiguration) {
    const pc = specPeerConnection(configuration);
    observe?.(pc);
    return pc;
  };
  g.RTCSessionDescription = wrtc.RTCSessionDescription;
  g.RTCIceCandidate = wrtc.RTCIceCandidate;
  g.MediaStream = wrtc.MediaStream;
  g.MediaStreamTrack = wrtc.MediaStreamTrack;
}
