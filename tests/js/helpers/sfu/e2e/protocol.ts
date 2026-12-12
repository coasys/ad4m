/** Messages between a scenario and its participant processes. */

import type { SfuQualityPreference, SfuRoomTarget } from "@coasys/ad4m";

export interface JoinOptions {
  port: number;
  token: string;
  neighbourhoodUrl: string;
  room: string;
  /** This participant's tone. */
  tone: number;
  /** Every participant's tone, so a receiver can name what it hears. */
  tones: number[];
  /** The camera's size, or null for no camera. */
  video: Size | null;
  /** The device this client calls from; unset, the SDK's own (one per process here). */
  deviceId?: string;
  /** The join fails before it reaches the executor, as one whose offer cannot be made. */
  failOffer?: boolean;
  /** The process may only use the relay of the ICE servers the SDK passes. */
  relayOnly?: boolean;
  /** The room to join (`SessionCreateOptions.sfu`), as another member's `topology-changed` gave it. */
  sfu?: SfuRoomTarget;
  /**
   * The perspective whose neighbourhood proxy creates the session. Unset, the
   * perspective shared at `neighbourhoodUrl`; a synthetic neighbourhood has none.
   */
  perspectiveUuid?: string;
}

export interface Size {
  width: number;
  height: number;
}

export type Command =
  | { kind: "join"; options: JoinOptions }
  /** Create the session, as a tab that shows the space, without joining the call. */
  | { kind: "open"; options: JoinOptions }
  /** Join again after a leave, to the room the call has now (`sfu`), as an app does from the call's pin. */
  | { kind: "rejoin"; sfu?: SfuRoomTarget }
  | { kind: "leave" }
  | { kind: "mute"; media: "audio" | "video" }
  | { kind: "unmute"; media: "audio" | "video" }
  | { kind: "shareScreen" }
  | { kind: "stopScreen" }
  | { kind: "quality"; preference: SfuQualityPreference }
  | { kind: "send"; label: string; data: string; binary: boolean }
  /** The platform says the network changed: `online` on the global object, as a browser fires it. */
  | { kind: "networkChanged" }
  /** One RPC over the client's app socket, answered: which socket carries it is the caller's to see. */
  | { kind: "probe" }
  | { kind: "snapshot" }
  | { kind: "close" };

/** What arrives from one remote participant. */
export interface Remote {
  /** Audio frames received from this participant: a total that never falls, retired receivers' frames included. */
  audioFrames: number;
  /** Audio frames in the last second. */
  audioRecent: number;
  /** The tone this audio carries, or null for silence. */
  tone: number | null;
  /** Video frames received from this participant: a total that never falls, retired receivers' frames included. */
  videoFrames: number;
  videoRecent: number;
  width: number;
  height: number;
}

/** Payload bytes and RTP packets sent. */
export interface Sent {
  bytes: number;
  packets: number;
}

/** What a participant's connections sent: its audio, and each video simulcast layer by rid. */
export interface SentMedia {
  audio: Sent;
  video: Record<string, Sent>;
}

/** A local ICE candidate, as WebRTC's stats report it. */
export interface LocalCandidate {
  /** `host`, `srflx`, `prflx` or `relay`. */
  candidateType: string;
  /** For a relay candidate, how the process reaches the relay: `udp`, `tcp` or `tls`. */
  relayProtocol: string | null;
}

export interface Snapshot {
  joined: boolean;
  state: string;
  topology: string | null;
  /** The SFU room of the last `topology-changed`, or null (mesh, or no event yet). */
  room: SfuRoomTarget | null;
  /** DIDs the session's `participant-joined` / `participant-left` events say are in the call. */
  roster: string[];
  /** DIDs in `session.participants`. */
  participants: string[];
  left: string[];
  /** How many `participant-left` events the session has fired. */
  departures: number;
  /** Media per remote DID, as the SDK attributed it. */
  remotes: Record<string, Remote>;
  /** Media per remote participant (one per session: an agent on two devices is two). */
  sessions: (Remote & { agentDid: string })[];
  /** The session said another session of this agent on this device took the call over. */
  replaced: boolean;
  data: { from: string; label: string; data: string; binary: boolean }[];
  errors: string[];
  peerStates: Record<string, string>;
  recoveries: number;
  /** The remote address (`ip:port`) of each connection's selected candidate pair: where media goes. */
  selectedRemotes: string[];
  /** The local candidate of each connection's selected candidate pair: how media leaves. */
  selectedLocals: LocalCandidate[];
  /** What this participant's connections sent since the start (outbound-rtp stats). */
  sent: SentMedia;
  /**
   * The longest this participant's process stood still in the last 2 s, the
   * current pause included: meanwhile it sent no tone and took in no audio.
   */
  pausedMs: number;
}
