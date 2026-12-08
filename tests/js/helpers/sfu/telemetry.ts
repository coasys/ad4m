/** Read-only test instrumentation. Self-contained so Playwright can serialize this factory. */
import type { Connection, Failure, Rebuild, RpcLatency, RpcPending, Tick } from "./invariants.js";
export type Telemetry = ReturnType<typeof createTelemetry>;
export function createTelemetry(api: any) {
  let next = 0;
  const rpcEpoch = `${Date.now()}-${Math.random().toString(36).slice(2)}`;
  let incarnation = 0;
  let participantId: string | null = null;
  const identities: { at: number; participantId: string }[] = [];
  const identify = (id: string | null) => { participantId = id; if (id) identities.push({ at: Date.now(), participantId: id }); };
  let explicitJoin = true;
  let connectionId = 0;
  let sessionId = 0;
  let sfu = false;
  const connections = new Map<RTCPeerConnection, Connection>();
  const connectionHistory: Connection[] = [];
  const pending = new Map<string, RpcPending>();
  const completed: RpcLatency[] = [];
  const rebuildEvents: Rebuild[] = [];
  const failures: Failure[] = [];
  const left: Tick["left"] = [];
  const roster = new Set<string>();
  let observedSession: any;
  // Match physical receivers to public participant streams, independently of
  // peer-recovery events. Initial mesh negotiation may reseat an unused PC.
  const bindConnections = () => {
    for (const [pc, c] of connections) {
      if (c.session !== sessionId) continue;
      c.ice = pc.iceConnectionState;
      if (sfu) { c.peers = ["sfu"]; continue; }
      const tracks = new Set(pc.getReceivers().map((r) => r.track.id));
      for (const p of observedSession?.participants ?? []) {
        const peer = p.participantId ?? p.did ?? p.agentDid;
        if (p.stream?.getTracks().some((t: MediaStreamTrack) => tracks.has(t.id)) && !c.peers.includes(peer)) c.peers.push(peer);
      }
    }
  };
  const intent: Tick["intent"] = { audio: "receive-only", video: "receive-only" };
  const ice = new Map<object, string>();
  const methods: Record<string, string> = {
    sfuCallJoin: "sfu.callJoin", sfuCallLeave: "sfu.callLeave", sfuCallResume: "sfu.callResume",
    sfuCallAnswerServerOffer: "sfu.callAnswerServerOffer", sfuCallRestartIce: "sfu.callRestartIce",
    sfuAddIceCandidate: "sfu.addIceCandidate", sfuCallSetQualityPreference: "sfu.callSetQualityPreference",
    sendSignalU: "neighbourhood.sendSignal", sendBroadcastU: "neighbourhood.sendBroadcast", setOnlineStatusU: "neighbourhood.setOnlineStatus",
    sendSignal: "neighbourhood.sendSignal",
    sendBroadcast: "neighbourhood.sendBroadcast", onlineAgents: "neighbourhood.onlineAgents",
    ownOnlineStatus: "neighbourhood.ownOnlineStatus", setOnlineStatus: "neighbourhood.setOnlineStatus",
  };
  const rebuild = (reason: string, peer?: string) => {
    incarnation++;
    rebuildEvents.push({ at: Date.now(), incarnation: String(incarnation), reason, peer, connection: `${rpcEpoch}:${connectionId}` });
  };
  for (const [name, method] of Object.entries(methods)) {
    if (typeof api[name] !== "function") continue;
    const original = api[name].bind(api);
    api[name] = async (...args: any[]) => {
      const start = Date.now(), id = `${rpcEpoch}:${++next}`, joinSession = sessionId;
      pending.set(id, { id, method, start });
      if (name === "sfuCallJoin") {
        sfu = true; bindConnections();
        if (!explicitJoin) rebuild("SFU requested another join for the active call");
        explicitJoin = false;
      }
      try {
        const result = await original(...args);
        if (name === "sfuCallJoin" && joinSession === sessionId) identify(result.participantId);
        return result;
      } finally {
        pending.delete(id);
        completed.push({ id, method, start, at: Date.now(), ms: Date.now() - start });
      }
    };
  }
  return {
    intent,
    beginJoin(id: string | null, audio: boolean, video: boolean) {
      sessionId++; sfu = false;
      explicitJoin = true; identify(id);
      intent.audio = audio ? "send" : "receive-only"; intent.video = video ? "send" : "removed";
    },
    attach(session: any) {
      observedSession = session;
      const key = (p: any) => p.participantId ?? p.did ?? p.agentDid;
      session.on("participant-joined", (p: any) => roster.add(key(p)));
      session.on("participant-left", (p: any) => { roster.delete(key(p)); left.push({ at: Date.now(), participantId: key(p) }); });
      for (const event of ["participant-joined", "participant-updated", "stream-added"]) session.on(event, bindConnections);
      session.on("peer-recovery", (peer: string, attempt: { rung: string }) => {
        if (attempt?.rung === "rebuild") rebuild(`mesh rebuild of ${peer}`, peer);
      });
    },
    connection(pc: RTCPeerConnection) {
      const record: Connection = { incarnation: `${rpcEpoch}:${++connectionId}`, at: Date.now(), session: sessionId, peers: [], ice: pc.iceConnectionState };
      connections.set(pc, record); connectionHistory.push(record);
      const close = pc.close.bind(pc);
      pc.close = () => { bindConnections(); record.ice = "closed"; connections.delete(pc); ice.delete(pc); close(); };
      const changed = () => {
        bindConnections();
        ice.set(pc, pc.iceConnectionState);
        if (pc.iceConnectionState === "failed") failures.push({ connection: record.incarnation, at: Date.now(), kind: "ice", reason: "ICE failed" });
        if (pc.iceConnectionState === "closed") { ice.delete(pc); connections.delete(pc); }
      };
      pc.addEventListener("iceconnectionstatechange", changed);
      changed();
      for (const method of ["createOffer", "createAnswer", "setLocalDescription", "setRemoteDescription"] as const) {
        const original = (pc[method] as Function).bind(pc);
        (pc as any)[method] = async (...args: any[]) => {
          try { return await original(...args); }
          catch (error) { failures.push({ connection: record.incarnation, at: Date.now(), kind: "sdp", reason: `${method}: ${String(error)}` }); throw error; }
        };
      }
    },
    read(): Pick<Tick, "participantId" | "identities" | "incarnation" | "connections" | "rebuilds" | "rebuildEvents" | "failures" | "left" | "roster" | "participantIds" | "ice" | "rpcLatencyMs" | "rpcInFlight" | "intent"> {
      bindConnections();
      // Events are cumulative within this evidence horizon; repeated reads never consume them.
      const cutoff = Date.now() - 20_000;
      // Failures, like rebuilds, live for the call: Monitor owns the recovery bound.
      for (const list of [completed, left] as { at: number }[][]) while (list.length && list[0].at < cutoff) list.shift();
      return { identities: [...identities], connections: connectionHistory.map((c) => ({ ...c, peers: [...c.peers] })), participantId, incarnation: String(incarnation), rebuilds: incarnation, rebuildEvents: [...rebuildEvents], failures: [...failures],
        left: [...left], roster: [...roster], participantIds: (observedSession?.participants ?? []).map((p: any) => p.participantId ?? p.did ?? p.agentDid), ice: [...ice.values()], rpcLatencyMs: [...completed], rpcInFlight: [...pending.values()], intent: { ...intent } };
    },
  };
}
