/**
 * One participant: a managed user's SDK session, in its own process.
 *
 * Driven only the way an app drives a call — `createSession` on the user's
 * neighbourhood proxy, `join` with local media, `replaceTrack`, `sendData`,
 * `leave` — and reporting only what an app can observe: the session's
 * events, its participants, and the media that arrives on their streams.
 *
 * Its own process, so killing it is a closed tab, and a crash in the
 * libwebrtc binding ends this participant rather than the run.
 */

import { Ad4mClient, sfuRefusal, type Session, type SfuRoomTarget } from "@coasys/ad4m";
import { Hearing, PauseWatch, SCREEN, Source, toneSource, videoSource, wrtc } from "./media.js";
import type { Command, JoinOptions, Snapshot } from "./protocol.js";
import { failNextOffer, installWebRtc, selectedLocalCandidates, selectedRemoteAddresses, sentMedia, useRelayOnly } from "./webrtc.js";

installWebRtc();

// A browser's global object is an EventTarget that fires `online` when a
// network comes up; Node's is not. Give it that much, so the SDK hears a
// scenario's network change where it listens for one in a browser.
if (typeof (globalThis as any).addEventListener !== "function") {
  const target = new EventTarget();
  Object.assign(globalThis, {
    addEventListener: target.addEventListener.bind(target),
    removeEventListener: target.removeEventListener.bind(target),
    dispatchEvent: target.dispatchEvent.bind(target),
  });
}

let client: Ad4mClient | null = null;
let session: Session | null = null;
/** The room target `session` was made with, as JSON. */
let sessionTarget: string | undefined;
let options: JoinOptions | null = null;
let tone: Source | null = null;
let camera: Source | null = null;
let screen: Source | null = null;
/** Pauses of this process, from its start: a fresh process on a loaded host stalls most. */
const pauses = new PauseWatch();
/**
 * How long after a pause a receiver can still miss the tone: the half second
 * it analyses, the jitter buffer, and the spread of one round of snapshots.
 */
const PAUSE_RECENT_MS = 2_000;

const state = {
  topology: null as string | null,
  room: null as SfuRoomTarget | null,
  /** Who the session's events say is in the call: DID per participant (an agent on two devices is two). */
  roster: new Map<string, string>(),
  left: new Set<string>(),
  /** `participant-left` events so far; a rebuilt connection fires one per participant. */
  departures: 0,
  hearing: new Hearing(),
  data: [] as { from: string; label: string; data: string; binary: boolean }[],
  errors: [] as string[],
  peerStates: {} as Record<string, string>,
  recoveries: 0,
  replaced: false,
};

function didOf(participant: any): string {
  return participant?.did ?? participant?.agentDid;
}

/** The participant's session: a mesh participant is its DID. */
function keyOf(participant: any): string {
  return participant?.participantId ?? didOf(participant);
}

/** Attach a receiver to every track of every participant that has none yet. */
function receiveAll(): void {
  if (session) state.hearing.attach(session.participants);
}

async function snapshot(): Promise<Snapshot> {
  const participants = session?.participants ?? [];
  const remotes = state.hearing.remotes(participants, options?.tones ?? []);
  const bySession = state.hearing.remotes(participants, options?.tones ?? [], keyOf);
  const sessions = participants.map((p: any) => ({ ...bySession[keyOf(p)], agentDid: p.agentDid }));
  return {
    joined: session?.getState() === "active",
    state: session?.getState() ?? "none",
    topology: state.topology,
    room: state.room,
    roster: [...state.roster.values()],
    participants: participants.map((p) => p.agentDid),
    left: [...state.left],
    departures: state.departures,
    remotes,
    sessions,
    replaced: state.replaced,
    data: state.data,
    errors: state.errors,
    peerStates: state.peerStates,
    recoveries: state.recoveries,
    selectedRemotes: await selectedRemoteAddresses(),
    selectedLocals: await selectedLocalCandidates(),
    sent: await sentMedia(),
    pausedMs: pauses.longestWithin(PAUSE_RECENT_MS),
  };
}

/** The user's session for the space, created as an app creates it, not joined. */
async function open(opts: JoinOptions): Promise<Session> {
  options = opts;
  if (opts.relayOnly) useRelayOnly();
  client ??= new Ad4mClient(`http://127.0.0.1:${opts.port}`, opts.token);
  const perspective = (await client.perspective.all()).find((p) =>
    opts.perspectiveUuid ? p.uuid === opts.perspectiveUuid : p.sharedUrl === opts.neighbourhoodUrl);
  if (!perspective) throw new Error(`no perspective for ${opts.perspectiveUuid ?? opts.neighbourhoodUrl}`);
  const proxy = perspective.getNeighbourhoodProxy();

  // A session joins the target it was made with: an app that joins another
  // room's target makes a new session.
  if (session?.getState() === "idle" && opts.sfu && JSON.stringify(opts.sfu) !== sessionTarget) {
    await session.destroy();
    session = null;
  }
  if (!session) {
    sessionTarget = JSON.stringify(opts.sfu);
    // As an app does (WE's call adapter): the space's stored policy decides the topology.
    // The executor always has a config, so an error here is a failure to report,
    // not a reason to join in mesh.
    const sfuConfig = await proxy.sfuConfig(opts.neighbourhoodUrl);
    session = await proxy.createSession(opts.room, {
      neighbourhoodUrl: opts.neighbourhoodUrl,
      topology: sfuConfig.mode === "mesh" ? "mesh" : "auto",
      sfuConfig,
      ...(opts.deviceId ? { deviceId: opts.deviceId } : {}),
      ...(opts.sfu ? { sfu: opts.sfu } : {}),
    });
    session.on("topology-changed", (topology: string, room?: SfuRoomTarget | null) => {
      state.topology = topology;
      state.room = room ?? null;
    });
    session.on("participant-joined", (p: any) => { state.roster.set(keyOf(p), didOf(p)); state.left.delete(didOf(p)); receiveAll(); });
    session.on("participant-updated", () => receiveAll());
    session.on("stream-added", () => receiveAll());
    session.on("participant-left", (p: any) => { state.roster.delete(keyOf(p)); state.left.add(didOf(p)); state.departures += 1; });
    session.on("ended", (ended: { reason: string }) => { if (ended.reason === "replaced") state.replaced = true; });
    const debug = (line: string) => {
      if (process.env.E2E_DEBUG) console.log(`[e2e ${process.env.E2E_WHO}] ${new Date().toISOString().slice(17, 23)} ${line}`);
    };
    session.on("peer-state", (did: string, peerState: string) => {
      state.peerStates[did] = peerState;
      debug(`peer ${did.slice(-6)} ${peerState}`);
    });
    session.on("peer-recovery", (did: string, attempt: { rung: string }) => {
      state.recoveries += 1;
      debug(`peer ${did.slice(-6)} recovery: ${attempt?.rung}`);
    });
    session.on("error", (error: unknown) => {
      state.errors.push(error instanceof Error ? error.message : String(error));
      console.error(`[${process.env.E2E_WHO}] session error:`, error);
    });
    session.onData((message: any) => {
      state.data.push({ from: message.senderDid, label: message.channelLabel, data: message.data, binary: message.binary });
    });
  }
  return session;
}

async function join(opts: JoinOptions): Promise<void> {
  const session = await open(opts);
  if (opts.failOffer) failNextOffer();

  tone ??= toneSource(opts.tone);
  if (opts.video) camera ??= videoSource(opts.video.width, opts.video.height);
  const tracks = [tone.track, ...(camera ? [camera.track] : [])];
  await session.join(new wrtc.MediaStream(tracks));
}

async function run(command: Command): Promise<unknown> {
  switch (command.kind) {
    case "join":
      return join(command.options);
    case "open":
      await open(command.options);
      return;
    case "rejoin":
      return join({ ...options!, ...(command.sfu ? { sfu: command.sfu } : {}) });
    case "leave":
      await session?.leave();
      state.roster.clear();
      return;
    case "mute":
      return session!.replaceTrack(command.media, null);
    case "unmute":
      return session!.replaceTrack(command.media, command.media === "audio" ? tone!.track : camera!.track);
    case "shareScreen":
      screen ??= videoSource(SCREEN.width, SCREEN.height);
      return session!.replaceTrack("video", screen.track);
    case "stopScreen":
      return session!.replaceTrack("video", camera?.track ?? null);
    case "quality":
      return session!.setQualityPreference(command.preference);
    case "send":
      return session!.sendData(command.label, command.data, command.binary);
    case "networkChanged":
      (globalThis as unknown as EventTarget).dispatchEvent(new Event("online"));
      return;
    case "probe":
      await client!.agent.me();
      return;
    case "snapshot":
      return snapshot();
    case "close":
      state.hearing.stop();
      await session?.destroy().catch(() => {});
      for (const source of [tone, camera, screen]) source?.stop();
      pauses.stop();
      setTimeout(() => process.exit(0), 50);
      return;
  }
}

process.on("message", async ({ id, command }: { id: number; command: Command }) => {
  try {
    const result = await run(command);
    process.send!({ id, ok: true, result });
  } catch (error) {
    process.send!({ id, ok: false, error: error instanceof Error ? error.message : String(error), refusal: sfuRefusal(error) });
  }
});
// The channel closes when the run that forked this process ends, however it ends (mocha
// `--exit`, a crash, a SIGKILLed CI job), and nobody is left to close this participant. Mid-join,
// its open sockets would keep it running, holding the CI log pipe open until the job's time
// limit (#1485).
process.on("disconnect", () => process.exit(0));
process.send!({ ready: true });
