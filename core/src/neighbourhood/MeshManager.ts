/**
 * Peer-to-peer WebRTC mesh transport for the AD4M SDK Session interface.
 *
 * Ported from WE Framework's call module (`mesh.ts` and `protocol.ts`), which
 * stays wire-compatible with it: a WE mesh peer and an SDK mesh peer in the
 * same call negotiate with each other.
 *
 * ## Mesh, not SFU
 *
 * Every participant connects to every other, so N participants means N−1
 * connections each and each peer uploads its video N−1 times. That caps at
 * roughly four to six peers before upstream bandwidth becomes the limit. The
 * SFU path (`SfuManager`) handles larger rooms; this path needs no server.
 *
 * ## Membership comes from the roster; this class only negotiates
 *
 * {@link MeshManager.setRoster} receives whoever presence says is in the call.
 * Connections are reconciled against it: appear → connect, disappear → tear
 * down. There is no join or leave message, because a peer that crashes never
 * sends one.
 *
 * ## Perfect negotiation
 *
 * Both peers see each other join at slightly different moments and both fire
 * `negotiationneeded`, so offers collide. Each pair has a **polite** peer and
 * an **impolite** one, decided by comparing DIDs, which needs no agreement
 * round-trip. On collision the impolite peer ignores the incoming offer and
 * the polite peer rolls back its own.
 *
 * ## The signalling channel is not reliable
 *
 * Perfect negotiation assumes a reliable ordered channel. Telepresence is
 * neither: the executor confirms it took a message and nothing confirms a peer
 * received it, sends are dispatched concurrently, and the first broadcast on a
 * freshly joined neighbourhood has been measured at eighteen seconds. Against
 * that, a lost offer deadlocks a pair, a candidate overtaking its description
 * gets discarded, and concurrent handling corrupts the state machine. The
 * executor also refuses a send when its queue for other nodes is full, so a
 * description leaves with the candidates inside it rather than one message each
 * ({@link MeshManager.sendDescription}), and a refused message for one peer is
 * sent again ({@link createTelepresenceChannel}). Four mechanisms fix the rest:
 *
 * 1. **Per-peer serialisation.** Signalling for one peer runs one message at a
 *    time ({@link MeshManager.enqueue}).
 * 2. **Candidate buffering.** Candidates arriving before the remote description
 *    they belong to wait for it.
 * 3. **A recovery ladder.** ICE restart → resend the description → rebuild the
 *    pair, escalating, on a sweep ({@link MeshManager.tick}).
 * 4. **A `reset` message**, so a rebuild is agreed rather than unilateral.
 *
 * ## Which connection a message is about
 *
 * A pair has many connections over its life — a rebuild, a reset, a peer that
 * reloads — and the two sides routinely disagree for a moment about which one
 * is current. Applied to the wrong connection, a description is refused by the
 * browser ("The order of m-lines in subsequent offer doesn't match order from
 * previous offer/answer"). So every connection names itself
 * ({@link PeerSlot.generation}) and every message says which connection sent it
 * and which it is for ({@link CallGenerations}). See {@link MeshManager.placeOf}.
 *
 * ## Who repairs
 *
 * Recovery uses the same tie-break as offers: the impolite peer acts first.
 * The polite peer runs the same ladder on a doubled deadline, which covers the
 * case where the impolite side has no slot for the pair at all.
 *
 * ## Signalling via telepresence
 *
 * SDP and ICE travel through the neighbourhood's telepresence channel
 * (`sendBroadcastU` / `addSignalHandler`). See {@link createTelepresenceChannel}.
 */

import type { PerspectiveExpression, PerspectiveUnsignedInput } from "../perspectives/Perspective"
import type { SfuDataMessage } from "./SfuTypes"
import { withoutVp9ReceiveLimits } from "./meshSdp"

// ── Protocol ────────────────────────────────────────────────────────

/**
 * Checked on receipt; a mismatch is dropped. New message kinds and the
 * generation fields were added without a bump: an old peer ignores a kind it
 * does not know and never reads the generations, so old and new peers still
 * converge. A bump would make them drop every message from each other.
 */
export const CALL_PROTOCOL_VERSION = 1

/**
 * Which of the sender's connections a message comes from, and which of the
 * receiver's it is for. Both are optional; a message without them is read as
 * it was before generations existed.
 */
export interface CallGenerations {
    /** The sender's connection, an id it chose when it made the connection. */
    gen?: string
    /** The receiver's connection as the sender last heard it named. */
    peerGen?: string
}

export type CallBody =
    /**
     * `offer` numbers the offers of one connection: an offer carries its own,
     * an answer the one it answers. An answer to an offer this side has since
     * replaced is refused by the browser, so it is dropped instead.
     *
     * `superseded`, on an answer, is the number of the sender's own last offer.
     * Answering ends every offer the sender made before: a polite sender drops
     * the one it had out, and the connection it came from may be closed. Such
     * an offer arriving after the answer is dropped.
     *
     * Both are optional: a message without them is applied as it arrives.
     */
    | { kind: "description"; description: RTCSessionDescriptionInit; offer?: number; superseded?: number }
    | { kind: "ice"; candidate: RTCIceCandidateInit }
    /** Throw this pair's connection away and build a new one. */
    | { kind: "reset" }
    /** Application data, relayed over signalling because the mesh has no server. SDK-only. */
    | { kind: "data"; label: string; data: string; binary: boolean }
    /**
     * The sender is still in the call: sent to all on a timer by the session
     * (`MeshManager.beat`), reported as the `beat` event. Not persisted. An SDK
     * from before it parses it to nothing and drops it without a word.
     */
    | { kind: "beat" }

export interface CallEnvelope extends CallGenerations {
    v: number
    call: string
}

export type CallMessage = CallEnvelope & CallBody

/**
 * Narrow an untrusted payload off the transport.
 *
 * Everything arriving here was published by another agent, so it gets
 * shape-checked before use. The sender id comes from the transport rather
 * than the payload — a self-reported `from` would lack authentication.
 */
export function parseCallMessage(payload: unknown): CallMessage | null {
    if (typeof payload !== "object" || payload === null) return null
    const msg = payload as Partial<CallMessage>

    if (msg.v !== CALL_PROTOCOL_VERSION) return null
    if (typeof msg.call !== "string" || !msg.call) return null

    // A malformed generation is dropped rather than failing the message,
    // which leaves it read as a message from a peer that predates them.
    const envelope: CallEnvelope = { v: msg.v, call: msg.call }
    if (typeof msg.gen === "string" && msg.gen) envelope.gen = msg.gen
    if (typeof msg.peerGen === "string" && msg.peerGen) envelope.peerGen = msg.peerGen

    if (msg.kind === "description") {
        const description = (msg as { description?: unknown }).description
        if (typeof description !== "object" || description === null) return null
        const { type, sdp } = description as RTCSessionDescriptionInit
        if (type !== "offer" && type !== "answer" && type !== "pranswer" && type !== "rollback") return null
        if (sdp !== undefined && typeof sdp !== "string") return null
        const { offer, superseded } = msg as { offer?: unknown; superseded?: unknown }
        return {
            ...envelope,
            kind: "description",
            description: { type, sdp },
            ...(Number.isSafeInteger(offer) ? { offer: offer as number } : {}),
            ...(Number.isSafeInteger(superseded) ? { superseded: superseded as number } : {}),
        }
    }

    if (msg.kind === "ice") {
        const candidate = (msg as { candidate?: unknown }).candidate
        if (typeof candidate !== "object" || candidate === null) return null
        return { ...envelope, kind: "ice", candidate: candidate as RTCIceCandidateInit }
    }

    if (msg.kind === "reset") return { ...envelope, kind: "reset" }

    if (msg.kind === "beat") return { ...envelope, kind: "beat" }

    if (msg.kind === "data") {
        const { label, data, binary } = msg as { label?: unknown; data?: unknown; binary?: unknown }
        if (typeof label !== "string" || typeof data !== "string") return null
        return { ...envelope, kind: "data", label, data, binary: !!binary }
    }

    return null
}

// ── Signalling channel ──────────────────────────────────────────────

const RTC_PREDICATE = "ad4m://session/rtc"
const TARGET_ALL = "*"

/** Structurally an ephemeral channel, restated so this module carries
 *  no import-time dependency on any particular transport. */
export interface SignallingChannel {
    /**
     * `signal` aborts when the connection the message is from is discarded. A
     * transport that sends a message again must not do so after that.
     */
    publish(payload: unknown, to?: { agentId?: string }, options?: { signal?: AbortSignal }): void
    onMessage(cb: (from: string, payload: unknown) => void): () => void
    /**
     * One result per publish, uncorrelated with the message, for the listeners
     * subscribed when it was published: a later one never counted it. Optional: a
     * transport that cannot tell what became of a send must not pretend.
     * Where present, the mesh uses it to tell "the message was lost" from
     * "the message has not gone yet" — see {@link MeshManager.outstanding}.
     */
    onPublishResult?(cb: (result: { ok: boolean; ms: number }) => void): () => void
}

/** Minimal telepresence surface the channel bridge needs. */
export interface TelepresenceProxy {
    /** `signal` drops a send that has not left yet. */
    sendBroadcastU(status: PerspectiveUnsignedInput, loopback?: boolean, options?: { signal?: AbortSignal }): Promise<boolean>
    addSignalHandler(handler: (payload: PerspectiveExpression) => void): void
    removeSignalHandler(handler: (payload: PerspectiveExpression) => void): void
}

/**
 * A mesh peer: one agent on one device. An agent calling from two devices is
 * two peers, each with its own connection to everyone else, so neither device's
 * media or teardown can stand in for the other's.
 */
export function meshPeerId(did: string, device: string): string {
    if (!isMeshDevice(device)) throw new Error(`mesh: device id must be non-empty and without '#': ${JSON.stringify(device)}`)
    return `${did}#${device}`
}

/** A device id a mesh peer id can carry: `#` would move the split in {@link agentOfMeshPeer}. */
function isMeshDevice(device: unknown): device is string {
    return typeof device === "string" && device.length > 0 && !device.includes("#")
}

/** The agent a mesh peer id belongs to. */
export function agentOfMeshPeer(peerId: string): string {
    const at = peerId.lastIndexOf("#")
    return at === -1 ? peerId : peerId.slice(0, at)
}

/**
 * Bridge NeighbourhoodProxy telepresence to the SignallingChannel
 * the mesh consumes, as the peer `selfDid` on `selfDevice`.
 *
 * ## Peers are devices
 *
 * The sender a message reports is a {@link meshPeerId}: the link's author,
 * which the executor verified, and the device the author's payload names. A
 * device is only the author's own claim, so it can tell this agent's devices
 * apart but never speak for another agent. Only this device's own echo is
 * dropped: a broadcast from another device of this agent — the executor hands
 * one to every client of the agent — is a peer like any other.
 *
 * ## Why unicast runs emulated over broadcast
 *
 * AD4M exposes real directed send (`sendSignalU`), but it remains
 * broken in current executor builds. This adapter addresses over
 * broadcast: the recipient DID goes in the link's `target` and
 * receivers drop anything not addressed to them. That provides
 * **addressing, not privacy** — every peer still receives the payload.
 *
 * ## A refused send is sent again
 *
 * The executor fails a broadcast while its queue for other nodes is full, and
 * only this call knows which message that was. One addressed to a peer is sent
 * again, waiting twice as long each time; none is scheduled for
 * {@link HANDSHAKE_GRACE_MS} or later after the first send, though the last
 * one's own reply can come after that. It reports one result, at the end, so
 * the mesh counts it outstanding until then. A peer drops or re-answers a copy it
 * already has, which the agents on this executor do: they got it before the
 * refusal. A message for all (application data, a beat) is not sent again,
 * because they would get it twice.
 *
 * No copy is sent once `signal` has aborted, because a peer cannot always tell
 * a late one is old: the offer of a connection it never heard from names no
 * connection of the peer's and none the peer has retired, so it reads as a
 * newer one and replaces the pair that works. A copy takes `signal` with it, so
 * one still waiting for the socket to the executor is dropped too. The first
 * send does not: a `reset` is published as its connection is discarded. The
 * result goes to the registrations that were there for the publish, so a mesh
 * that joins on this channel does not count the sends of the one that left.
 */
export function createTelepresenceChannel(
    proxy: TelepresenceProxy,
    selfDid: string,
    selfDevice: string,
): SignallingChannel {
    const self = meshPeerId(selfDid, selfDevice)
    // One object per registration: the same function registered again is a new listener.
    const resultListeners = new Set<{ cb: (result: { ok: boolean; ms: number }) => void }>()
    let warnedNoDevice = false

    return {
        publish(payload, to, { signal } = {}) {
            const started = Date.now()
            const listeners = [...resultListeners]
            const report = (ok: boolean) => {
                const result = { ok, ms: Date.now() - started }
                for (const listener of listeners) {
                    if (!resultListeners.has(listener)) continue
                    try { listener.cb(result) } catch (e) {
                        console.error("mesh: publish result listener error:", e)
                    }
                }
            }
            const status: PerspectiveUnsignedInput = {
                links: [{
                    source: JSON.stringify({ device: selfDevice, message: payload }),
                    predicate: RTC_PREDICATE,
                    target: to?.agentId ?? TARGET_ALL,
                }],
            }
            const attempt = (wait: number, options?: { signal?: AbortSignal }) => {
                // Every publish must report, or the mesh counts it outstanding forever
                // and never repairs again — so a synchronous throw becomes a rejection.
                let sent: Promise<boolean>
                try {
                    sent = proxy.sendBroadcastU(status, false, options)
                } catch (err) {
                    sent = Promise.reject(err)
                }
                sent.then(
                    (ok) => report(ok !== false),
                    (err) => {
                        if (to?.agentId && !signal?.aborted && Date.now() - started + wait < HANDSHAKE_GRACE_MS) {
                            setTimeout(() => (signal?.aborted ? report(false) : attempt(wait * 2, { signal })), wait)
                            return
                        }
                        console.error("mesh: telepresence publish failed:", err)
                        report(false)
                    },
                )
            }
            attempt(FIRST_RESEND_MS)
        },

        onMessage(cb) {
            const handler = (signal: PerspectiveExpression) => {
                const link = signal?.data?.links?.[0]
                if (!link?.author) return

                /*
                 * The sender is the link's author, so it has to be one: the
                 * mesh acts on it (offers, answers, `reset`, rebuilds), and an
                 * author is only a claim until a signature backs it. The
                 * executor verifies both signatures on receipt and records the
                 * result in `proof.valid`. Accept a link only when the signal's
                 * signature and the link's own both hold, and both are by the
                 * same agent — a valid link relayed inside another agent's
                 * signal speaks for its author, not for whoever relayed it.
                 */
                if (signal.proof?.valid !== true || link.proof?.valid !== true) return
                if (link.author !== signal.author) return

                const { source, predicate, target } = link.data ?? {}
                if (typeof predicate !== "string" || predicate !== RTC_PREDICATE) return

                // Emulated unicast: drop messages addressed to someone else
                if (target && target !== TARGET_ALL && target !== self) return

                let parsed: { device?: unknown; message?: unknown }
                try {
                    parsed = JSON.parse(source as string)
                } catch {
                    return
                }
                if (typeof parsed !== "object" || parsed === null) return
                const { device, message } = parsed
                if (!isMeshDevice(device)) {
                    // An SDK from before peers were devices sends none: say so once, or a mixed call just looks empty.
                    if (device === undefined && !warnedNoDevice) {
                        warnedNoDevice = true
                        console.warn(`mesh: ${link.author} sends no device id (an older SDK); its mesh messages are ignored`)
                    }
                    return
                }

                const from = meshPeerId(link.author, device)
                // Drop this device's own echo, and only that.
                if (from === self) return

                cb(from, message)
            }

            proxy.addSignalHandler(handler)

            return () => proxy.removeSignalHandler(handler)
        },

        onPublishResult(cb) {
            const listener = { cb }
            resultListeners.add(listener)
            return () => resultListeners.delete(listener)
        },
    }
}

// ── Mesh manager ────────────────────────────────────────────────────

export type MeshEvent =
    | "participant-joined"
    | "participant-left"
    /** A participant's stream object or the liveness of its tracks changed:
     *  a rebuilt connection, or a remote track muted or unmuted. */
    | "participant-updated"
    | "stream-added"
    | "stream-removed"
    /** `(did, RTCPeerConnectionState)` */
    | "peer-state"
    /** `(did, { rung, attempts })` — a repair was attempted on this pair. */
    | "peer-recovery"
    /** `(did)` — a peer of this call beat ({@link MeshManager.beat}), listed in the roster or not. */
    | "beat"
    | "error"

export type MeshEventCallback = (...args: any[]) => void

/** Which rung of the recovery ladder an attempt was on. */
export type RecoveryRung = "ice-restart" | "resend" | "rebuild"

export interface MeshParticipant {
    did: string
    stream: MediaStream
    hasAudio: boolean
    hasVideo: boolean
    isActiveSpeaker: boolean
}

export interface MeshManagerOptions {
    channel: SignallingChannel
    callId: string
    selfId: string
    /** NAT traversal. Defaults to {@link DEFAULT_ICE_SERVERS} — public STUN, no TURN. */
    iceServers?: RTCIceServer[]
    /**
     * Reads the executor's current ICE servers. A TURN login expires and the relay
     * refuses a new allocation with an expired one, so a connection made or restarted
     * late in a long call reads them first. A read that fails or takes too long keeps
     * the servers the mesh has. Without it the mesh keeps `iceServers` for the whole call.
     */
    fetchIceServers?: () => Promise<RTCIceServer[]>
    /** Injected so tests can supply a fake. Receives the configuration the mesh decided on. */
    createPeerConnection?: (configuration: RTCConfiguration) => RTCPeerConnection
    /** Injectable clock, so the recovery ladder is testable without waiting out real deadlines. */
    now?: () => number
    /** How often the mesh looks at its own connections. `0` disables the timer;
     *  {@link MeshManager.tick} still works, which is how tests drive it. */
    sweepMs?: number
    /** Called after a network change (see `ApiClient.onNetworkChange`): every
     *  pair restarts ICE then, rather than waiting for each to notice. */
    onNetworkChange?: (callback: () => void) => () => void
}

/** Public STUN, and no TURN. Two servers, because ICE queries them in parallel. */
export const DEFAULT_ICE_SERVERS: RTCIceServer[] = [
    { urls: ["stun:stun.l.google.com:19302", "stun:stun1.l.google.com:19302"] },
]

/**
 * How long a pair may sit unconnected before the impolite side intervenes.
 * Only has to outlast a healthy negotiation: a send still in flight defers
 * repair on its own (see {@link MeshManager.outstanding}).
 */
export const HANDSHAKE_GRACE_MS = 10_000

/**
 * How long a description waits for ICE gathering before it is sent. Host
 * candidates take milliseconds and a reachable STUN server a round trip; one
 * that does not answer holds gathering open for many seconds, so what comes
 * after this bound is sent on its own.
 */
export const GATHERING_BOUND_MS = 300

/** The wait before a refused message is first sent again; see {@link createTelepresenceChannel}. */
const FIRST_RESEND_MS = 250

/** How long each rung of the ladder is given before escalating to the next. */
export const RECOVERY_INTERVAL_MS = 8_000

/**
 * How long `disconnected` is tolerated before an ICE restart. Shorter than the
 * others: `disconnected` often recovers by itself within a second or two.
 */
export const DISCONNECT_GRACE_MS = 5_000

/**
 * How many times a pair is repaired before the mesh stops and lets `failed`
 * stand. A pair that failed a full ladder four times needs TURN or a network,
 * and neither is fixed by a fifth attempt. Reset by a successful connection.
 */
export const MAX_RECOVERY_ATTEMPTS = 4

/** How often the mesh looks at its own connections, when not driven by hand. */
export const SWEEP_INTERVAL_MS = 2_000

/**
 * The shortest gap between two repairs, whatever asks for them. A settled send
 * calls `tick` and a repair publishes, so without a floor the two chase each
 * other through every pair in the call. Below {@link SWEEP_INTERVAL_MS} so the
 * ordinary cadence is never throttled.
 */
export const REPAIR_SPACING_MS = 1_500

/** Candidates held for a remote description that has not arrived. */
const MAX_EARLY_CANDIDATES = 64

/** How many of a peer's replaced connections are remembered, so a late message from one is refused. */
const MAX_RETIRED_PER_PEER = 16

/** Signalling held from agents the roster has not listed yet. Bounded: it buffers for strangers. */
const MAX_PENDING_PEERS = 16
const MAX_PENDING_PER_PEER = 32

/** A name for a new connection. Unique enough among one peer's connections, which is all it is compared with. */
const newGeneration = () => Math.random().toString(36).slice(2, 10)

/**
 * Whether `description` is the one a candidate belongs to, by its ICE username
 * fragment. A browser refuses a candidate of any other: after an ICE restart,
 * one can arrive before the description that names its fragment. True where
 * either side names none, which leaves the browser to judge.
 */
function describes(description: RTCSessionDescriptionInit | null | undefined, candidate: RTCIceCandidateInit): boolean {
    const fragments = description?.sdp?.match(/^a=ice-ufrag:[^\r\n]*/gm)
    return !candidate.usernameFragment || !fragments || fragments.includes(`a=ice-ufrag:${candidate.usernameFragment}`)
}

/** The `RTCStats` fields {@link MeshManager.transportOf} reads. */
interface RtcStatReport {
    type?: string
    id?: string
    state?: string
    localCandidateId?: string
    candidateType?: string
}

interface PeerSlot {
    pc: RTCPeerConnection
    /** Settles once `pc` holds the executor's current ICE servers; negotiation waits for it. Absent without `fetchIceServers`. */
    ice?: Promise<void>
    /** Aborted when this slot is discarded: nothing it sent is sent again after that. */
    abort: AbortController
    /** This connection's name, sent on everything it says. */
    generation: string
    /** The peer's connection this one is talking to, once the peer has named it. */
    remoteGeneration: string | null
    /** Decided by DID comparison — symmetric, so the two peers always disagree. */
    polite: boolean
    makingOffer: boolean
    ignoreOffer: boolean
    stream: MediaStream
    /**
     * The sender carrying each kind, remembered rather than looked up:
     * `getSenders().find((s) => s.track?.kind === kind)` cannot find a sender
     * whose track is `null`, which `replaceTrack(null)` leaves behind when a
     * screen share stops. Sharing again then added a second video track and
     * the peer's view froze on the dead first one.
     */
    senders: Map<"audio" | "video", RTCRtpSender>
    /** The tail of this peer's signalling, so messages are applied one at a time. */
    work: Promise<void>
    /** A remote description has been applied, so candidates can be too. */
    remoteReady: boolean
    /** Candidates that cannot be applied yet, each with the peer connection that gathered it. */
    earlyCandidates: { gen?: string; candidate: RTCIceCandidateInit }[]
    /** A local description waiting for ICE gathering; see {@link MeshManager.sendDescription}. */
    unsent: { type: RTCSdpType; send: () => void; timer: ReturnType<typeof setTimeout> } | null
    /** The last description this side sent, so a lost one can be sent again rather than rebuilt. */
    lastSent: Extract<CallBody, { kind: "description" }> | null
    /** How many offers this connection has made: the last one's `offer` number. */
    offers: number
    /** The `offer` number of the peer's last applied offer, which this side's answer names. */
    remoteOffer: number | undefined
    /** The peer's offers up to this number ended with an answer it sent; see {@link CallBody}. */
    supersededOffer: number
    /** The `sdp` already resent once. Resending is worth exactly one try per description. */
    lastResent: string | null
    /** Connected at least once: what broke is the transport, not a message. */
    everConnected: boolean
    /**
     * When this side sent an offer that has had no answer yet, or 0. Tracked
     * apart from the connection state because a connected pair can renegotiate
     * and stays `connected` while that offer is out. See
     * {@link MeshManager.dueForRepair}.
     */
    offeredAt: number
    /** The pending offer was made while the pair was already connected: a renegotiation. */
    renegotiating: boolean
    /** An offer this side held back until the pair connects; see `onnegotiationneeded`. */
    offerDeferred: boolean
    /** When this slot was created or last rebuilt — where the handshake deadline counts from. */
    since: number
    /** When the last repair was attempted, so rungs are spaced rather than fired in a burst. */
    lastAttempt: number
    /** How many repairs this pair has had. Reset by a successful connection. */
    attempts: number
    /** When ICE first reported `disconnected`, or 0. */
    disconnectedAt: number
}

/** Whether a remote track currently carries media. A peer that leaves without
 *  saying so leaves its tracks `live` but `muted`. */
const isLive = (track: MediaStreamTrack) => track.readyState !== "ended" && !track.muted

/** Direction an offer gives one media section. */
type OfferDirection = "sendrecv" | "sendonly" | "recvonly" | "inactive"

/** The offerer receives on this section, so the answer may send. RFC 3264 §6.1. */
const offerAcceptsSend = (direction: OfferDirection) => direction === "sendrecv" || direction === "recvonly"

/**
 * Direction of each `a=mid` in an offer. A media section with no direction
 * line takes the one stated for the session, above the first m-line, and is
 * sendrecv when neither states one (RFC 3264 §6.1). An offer with no m-lines
 * yields an empty map, and the caller treats an absent mid as sendrecv.
 */
const offeredDirections = (sdp: string | undefined): Map<string, OfferDirection> => {
    const found = new Map<string, OfferDirection>()
    if (!sdp) return found
    let inMedia = false
    let mid: string | null = null
    let direction: OfferDirection | null = null
    let sessionDirection: OfferDirection = "sendrecv"
    const finish = () => {
        if (!inMedia || !mid) return
        found.set(mid, direction ?? sessionDirection)
    }
    for (const line of sdp.split(/\r?\n/)) {
        if (line.startsWith("m=")) {
            finish()
            inMedia = true
            mid = null
            direction = null
            continue
        }
        if (line === "a=sendrecv" || line === "a=sendonly" || line === "a=recvonly" || line === "a=inactive") {
            const stated = line.slice("a=".length) as OfferDirection
            if (inMedia) direction = stated
            else sessionDirection = stated
            continue
        }
        if (inMedia && line.startsWith("a=mid:")) mid = line.slice("a=mid:".length).trim()
    }
    finish()
    return found
}

export class MeshManager {
    private channel: SignallingChannel
    private callId: string
    private selfId: string
    private configuration: RTCConfiguration
    private fetchIceServers?: () => Promise<RTCIceServer[]>
    /** The read in flight: connections that need the servers together share it. */
    private iceRead: Promise<void> | null = null
    private iceReadFailed = false
    private static readonly ICE_READ_TIMEOUT_MS = 5_000
    private createPeerConnection: (configuration: RTCConfiguration) => RTCPeerConnection
    private now: () => number
    private sweepMs: number
    private sweep: ReturnType<typeof setInterval> | null = null
    private callbacks: Map<MeshEvent, MeshEventCallback[]> = new Map()
    private slots: Map<string, PeerSlot> = new Map()
    private states: Map<string, RTCPeerConnectionState> = new Map()
    private outbound: Map<"audio" | "video", MediaStreamTrack | null> = new Map()
    /** One stream for all outbound tracks, so a peer receives mic and camera grouped. */
    private outboundStream: MediaStream | null = null
    /**
     * The clone each sender encodes, and the camera or mic it was cloned from.
     * Recorded only after `replaceTrack` accepts the clone. See {@link putTrack}.
     */
    private owned = new Map<RTCRtpSender, { source: MediaStreamTrack; clone: MediaStreamTrack }>()
    /**
     * A clone minted for a `replaceTrack` that has not accepted it yet.
     * Closing the connection aborts that call without settling its promise, so
     * {@link releaseSenders} stops these itself. See {@link putTrack}.
     */
    private inflight = new Map<RTCRtpSender, MediaStreamTrack>()
    /**
     * Replacements of one sender, one at a time. The `sender.track` check and
     * live-clone reuse both read what the previous replacement committed.
     * Dropped with the sender ({@link dropSenderWork}), so a call queued behind
     * one the browser will never settle does not wait on it.
     */
    private senderTail = new Map<RTCRtpSender, Promise<void>>()
    /** Senders that will not send again: connection closed or replaced, or section rejected. */
    private droppedSenders = new WeakSet<RTCRtpSender>()
    /** Wakes a `replaceTrack` that is still pending when its sender is dropped. */
    private droppedWaiters = new Map<RTCRtpSender, Array<() => void>>()
    private closed = false
    private channelUnsubscribe: (() => void) | null = null
    private unwatchPublish: (() => void) | null = null
    private pending: Map<string, CallMessage[]> = new Map()
    /** The peer connections each peer has replaced. Kept past a slot, so a late message cannot revive one. */
    private retired: Map<string, string[]> = new Map()
    private dataListeners: Set<(msg: SfuDataMessage) => void> = new Set()
    /**
     * Sends published and not yet reported on. With an unreliable transport,
     * "the peer never answered" and "the message has not left yet" look the
     * same, and repairing the second piles sends onto a stalled executor. Stays
     * zero on a transport without `onPublishResult`.
     */
    private outstanding = 0
    /** When a sweep last repaired something — see {@link REPAIR_SPACING_MS}. */
    private lastRepairAt = 0
    /**
     * Repairs of a connected pair's unanswered renegotiation, per peer, kept
     * across rebuilds. A slot's `attempts` resets when its connection connects,
     * which a rebuilt pair does before it renegotiates again — so a peer that
     * never answers a renegotiation would be resent to and rebuilt forever.
     * Cleared only when a renegotiation is answered.
     */
    private renegotiationRepairs: Map<string, number> = new Map()
    private onNetworkChange: MeshManagerOptions["onNetworkChange"]
    private unwatchNetwork: (() => void) | null = null

    constructor(options: MeshManagerOptions) {
        this.channel = options.channel
        this.callId = options.callId
        this.selfId = options.selfId
        this.configuration = {
            iceServers: options.iceServers?.length ? options.iceServers : DEFAULT_ICE_SERVERS,
            // Gather one candidate set before the handshake asks for it, so the
            // STUN round trip is spent while the user reads the permission prompt.
            iceCandidatePoolSize: 1,
        }
        this.fetchIceServers = options.fetchIceServers
        this.createPeerConnection = options.createPeerConnection
            ?? ((configuration) => new RTCPeerConnection(configuration))
        this.now = options.now ?? (() => Date.now())
        this.sweepMs = options.sweepMs ?? SWEEP_INTERVAL_MS
        this.onNetworkChange = options.onNetworkChange
    }

    // ── Events ──────────────────────────────────────────────────────

    on(event: MeshEvent, callback: MeshEventCallback): void {
        if (!this.callbacks.has(event)) this.callbacks.set(event, [])
        this.callbacks.get(event)!.push(callback)
    }

    off(event: MeshEvent, callback?: MeshEventCallback): void {
        if (!callback) { this.callbacks.delete(event); return }
        const cbs = this.callbacks.get(event)
        if (cbs) {
            const idx = cbs.indexOf(callback)
            if (idx !== -1) cbs.splice(idx, 1)
            if (cbs.length === 0) this.callbacks.delete(event)
        }
    }

    private emit(event: MeshEvent, ...args: any[]): void {
        const cbs = this.callbacks.get(event)
        if (cbs) for (const cb of cbs) {
            try { cb(...args) } catch (e) {
                console.error(`mesh event handler error (${event}):`, e)
            }
        }
    }

    private fail(context: string, error: unknown): void {
        this.emit("error", new Error(`${context}: ${error}`))
    }

    /** Read the executor's ICE servers into the configuration. Never rejects; a failed or slow read keeps the last servers. */
    private readIceServers(): Promise<void> {
        const fetch = this.fetchIceServers
        if (!fetch) return Promise.resolve()
        this.iceRead ??= (async () => {
            let timer: ReturnType<typeof setTimeout> | undefined
            try {
                // The race subscribes to `fetch()`, so a rejection after the timeout won is handled.
                const servers = await Promise.race([
                    fetch(),
                    new Promise<never>((_, reject) => {
                        timer = setTimeout(() => reject(new Error("timed out")), MeshManager.ICE_READ_TIMEOUT_MS)
                    }),
                ])
                this.configuration = {
                    ...this.configuration,
                    iceServers: servers?.length ? servers : DEFAULT_ICE_SERVERS,
                }
                this.iceReadFailed = false
            } catch (error) {
                if (!this.iceReadFailed) {
                    this.iceReadFailed = true
                    console.warn("Mesh: reading the ICE servers failed, keeping the last ones:", error)
                }
            } finally {
                clearTimeout(timer)
                this.iceRead = null
            }
        })()
        return this.iceRead
    }

    /** Give `peerId`'s `pc` the executor's current ICE servers, before it gathers or restarts. Never rejects.
     *  A connection closed or replaced during the read gets nothing: a closed one refuses new servers. */
    private freshIce(peerId: string, pc: RTCPeerConnection): Promise<void> | undefined {
        if (!this.fetchIceServers) return undefined
        return this.readIceServers().then(() => {
            if (this.closed || typeof pc.setConfiguration !== "function") return
            if (this.slots.get(peerId)?.pc !== pc || pc.connectionState === "closed") return
            try {
                pc.setConfiguration(this.configuration)
            } catch (error) {
                this.fail("applying the ICE servers", error)
            }
        })
    }

    /** Restart ICE on `peerId`'s `pc`. With a server read, the restart waits for it, so its new allocation
     *  uses a live login. A connection closed or replaced during the read gets no restart and no error. */
    private restartIceOf(peerId: string, pc: RTCPeerConnection, onError: (error: unknown) => void): boolean {
        const fresh = this.freshIce(peerId, pc)
        if (!fresh) {
            try { pc.restartIce() } catch (error) { onError(error); return false }
            return true
        }
        void fresh.then(() => {
            if (this.closed || this.slots.get(peerId)?.pc !== pc || pc.connectionState === "closed") return
            try { pc.restartIce() } catch (error) { onError(error) }
        })
        return true
    }

    private participant(peerId: string, slot: PeerSlot): MeshParticipant {
        return {
            did: peerId,
            stream: slot.stream,
            hasAudio: slot.stream.getAudioTracks().some(isLive),
            hasVideo: slot.stream.getVideoTracks().some(isLive),
            isActiveSpeaker: false,
        }
    }

    // ── Lifecycle ───────────────────────────────────────────────────

    async join(localStream: MediaStream): Promise<void> {
        this.outboundStream = new MediaStream()

        for (const track of localStream.getAudioTracks()) {
            this.outbound.set("audio", track)
            this.outboundStream.addTrack(track)
        }
        for (const track of localStream.getVideoTracks()) {
            this.outbound.set("video", track)
            this.outboundStream.addTrack(track)
        }

        if (typeof this.channel.onPublishResult === "function") {
            this.unwatchPublish = this.channel.onPublishResult(() => {
                this.outstanding = Math.max(0, this.outstanding - 1)
                // A send whose outcome is known is a reason to look now. Deferred,
                // because a transport may report from inside `publish` and a repair
                // publishes — a direct call would re-enter the sweep mid-repair.
                queueMicrotask(() => this.tick())
            })
        }

        this.channelUnsubscribe = this.channel.onMessage((from, payload) => {
            if (this.closed || from === this.selfId) return

            const message = parseCallMessage(payload)
            if (!message || message.call !== this.callId) return

            // The recipient is carried in the payload too, so a fanout-only
            // transport cannot make a bystander negotiate. Data goes to all.
            const to = (payload as { to?: unknown }).to
            if (typeof to === "string" && to !== TARGET_ALL && to !== this.selfId) return

            // Liveness, not signalling: reported for any sender, never held.
            if (message.kind === "beat") {
                this.emit("beat", from)
                return
            }

            // Only peers the roster placed in the call. Without this, anyone on
            // the channel could open a connection by sending an offer.
            const slot = this.slots.get(from)

            if (message.kind === "data") {
                if (slot) this.handleData(from, message)
                return
            }

            if (!slot) {
                this.hold(from, message)
                return
            }

            this.enqueue(from, slot, message)
        })
        // A session announces itself once `join` returns; peers offer at once. A peer's offer
        // reaches the handler: the signal subscription is on the wire ahead of the announce, on
        // the same socket, and the executor applies it before it reads the announce's frame.

        /*
         * Spend the transport's first-send cost on something that does not
         * matter. The first broadcast on a freshly joined neighbourhood has
         * been measured at eighteen seconds and every one after it at tens of
         * milliseconds. Without this, the message paying that cost is the
         * first SDP offer. It parses to nothing on every peer — no `kind`.
         */
        this.publish({ v: CALL_PROTOCOL_VERSION, call: this.callId, warm: true })

        if (this.sweepMs > 0) this.sweep = setInterval(() => this.tick(), this.sweepMs)
        this.unwatchNetwork = this.onNetworkChange?.(() => this.restartAll()) ?? null
    }

    async leave(): Promise<void> {
        this.closed = true
        if (this.sweep) { clearInterval(this.sweep); this.sweep = null }
        this.unwatchNetwork?.()
        this.unwatchNetwork = null
        this.unwatchPublish?.()
        this.unwatchPublish = null
        if (this.channelUnsubscribe) {
            this.channelUnsubscribe()
            this.channelUnsubscribe = null
        }
        this.pending.clear()
        this.renegotiationRepairs.clear()
        for (const peerId of [...this.slots.keys()]) this.removePeer(peerId)
        this.outbound.clear()
        this.outboundStream = null
    }

    async destroy(): Promise<void> {
        await this.leave()
        this.callbacks.clear()
        this.dataListeners.clear()
    }

    // ── Roster management ───────────────────────────────────────────

    /**
     * Reconcile connections against who presence says belongs in the
     * call. Excludes this agent.
     */
    setRoster(peerIds: string[]): void {
        if (this.closed) return
        const wanted = new Set(peerIds.filter((id) => id !== this.selfId))

        for (const peerId of [...this.slots.keys()]) {
            if (!wanted.has(peerId)) this.removePeer(peerId)
        }
        for (const peerId of wanted) {
            if (this.slots.has(peerId)) continue
            const slot = this.connect(peerId)
            this.emit("participant-joined", this.participant(peerId, slot))
            this.release(peerId, slot)
        }
        // Anything held for an agent the roster does not list will not get wanted.
        for (const peerId of [...this.pending.keys()]) {
            if (!wanted.has(peerId)) this.pending.delete(peerId)
        }
    }

    // ── Participants and diagnostics ────────────────────────────────

    getParticipants(): MeshParticipant[] {
        return [...this.slots].map(([peerId, slot]) => this.participant(peerId, slot))
    }

    peerStates(): Map<string, RTCPeerConnectionState> {
        return new Map(this.states)
    }

    /**
     * Throw one pair's connection away and negotiate it again, telling the
     * peer to do the same. The manual rung of the ladder: reachable from either
     * side regardless of politeness, and it resets the automatic budget.
     */
    reconnect(peerId: string): void {
        const slot = this.slots.get(peerId)
        if (this.closed || !slot) return
        slot.attempts = 0
        this.renegotiationRepairs.delete(peerId)
        this.rebuild(peerId, { announce: true, rung: "rebuild" })
    }

    /**
     * How this pair's media reaches the other end — `host` on a LAN, `srflx`
     * through NAT, `relay` through TURN — or `null` when nothing is connected.
     * Separates "this pair needs TURN" from "the handshake never finished".
     */
    async transportOf(peerId: string): Promise<string | null> {
        const slot = this.slots.get(peerId)
        if (!slot || typeof slot.pc.getStats !== "function") return null
        try {
            const reports: RtcStatReport[] = []
            ;(await slot.pc.getStats()).forEach((report: RtcStatReport) => reports.push(report))

            const winner = reports.find((report) => report.type === "candidate-pair" && report.state === "succeeded")
            const localId = winner?.localCandidateId
            if (!localId) return null

            const local = reports.find((report) => report.type === "local-candidate" && report.id === localId)
            return local?.candidateType ?? null
        } catch (error) {
            this.fail(`reading transport stats for ${peerId}`, error)
            return null
        }
    }

    // ── Track replacement ────────────────────────────────────────────

    /**
     * Replace the outbound track of a given kind on every peer connection.
     * Uses `RTCRtpSender.replaceTrack` on the sections declared up front, so
     * muting, unmuting and camera↔screen swaps never renegotiate. Pass `null`
     * to stop sending that kind. Each sender encodes a clone of `track`; the
     * track handed in is left running.
     *
     * Resolves when a connection closes or is replaced while its native
     * `replaceTrack` is still pending. The browser does not settle that
     * promise. The track is already stored here, and the connection that
     * takes over sends it. The call does not reject for that.
     */
    async replaceTrack(kind: "audio" | "video", track: MediaStreamTrack | null): Promise<void> {
        const previous = this.outbound.get(kind)
        this.outbound.set(kind, track)
        if (this.outboundStream) {
            if (previous) this.outboundStream.removeTrack(previous)
            if (track) this.outboundStream.addTrack(track)
        }
        if (this.closed) return

        await Promise.all(
            [...this.slots.entries()].map(async ([peerId, slot]) => {
                const pc = slot.pc
                try {
                    const sender = slot.senders.get(kind)
                    if (sender) {
                        await this.putTrack(sender, track)
                        // Left, or an offer adopted a different sender, while this
                        // one was accepting the track. The clone was recorded after
                        // `releaseClones` had already run, and that release only
                        // stops a clone the sender already owned.
                        if (!this.slotCurrent(peerId, slot, pc) || slot.senders.get(kind) !== sender) this.releaseSender(sender)
                    } else if (track) {
                        if (!this.slotCurrent(peerId, slot, pc)) return
                        // No section to send on: `addTransceiver` failed, or the
                        // peer rejected it. This fires `negotiationneeded`, which
                        // perfect negotiation resolves.
                        const clone = track.clone()
                        try {
                            const added = slot.pc.addTrack(clone, new MediaStream([clone]))
                            if (!this.slotCurrent(peerId, slot, pc)) {
                                this.stopClone(clone)
                                return
                            }
                            slot.senders.set(kind, added)
                            this.owned.set(added, { source: track, clone })
                        } catch (error) {
                            this.stopClone(clone)
                            throw error
                        }
                    }
                } catch (error) {
                    this.fail(`replacing ${kind} track for ${peerId}`, error)
                }
            }),
        )
    }

    // ── Data channel ────────────────────────────────────────────────

    /**
     * Send data to all other participants via the signalling channel.
     * The mesh has no server-side relay — data rides the same
     * telepresence broadcast the SDP/ICE messages use.
     */
    sendData(label: string, data: string, binary: boolean = false): void {
        this.publish({ v: CALL_PROTOCOL_VERSION, call: this.callId, to: TARGET_ALL, kind: "data", label, data, binary })
    }

    /**
     * Tell every peer of the call that this one is still in it. Through
     * {@link publish}, so a beat's publish result is counted like any other
     * send. Nothing once the mesh has left.
     */
    beat(): void {
        if (this.closed) return
        this.publish({ v: CALL_PROTOCOL_VERSION, call: this.callId, to: TARGET_ALL, kind: "beat" })
    }

    subscribeDataChannel(callback: (msg: SfuDataMessage) => void): () => void {
        this.dataListeners.add(callback)
        return () => this.dataListeners.delete(callback)
    }

    private handleData(from: string, message: { label: string; data: string; binary: boolean }): void {
        const msg: SfuDataMessage = {
            senderDid: from,
            // The mesh keys its peers by DID: one session per agent.
            senderParticipantId: from,
            neighbourhoodUrl: "",
            roomName: this.callId,
            channelLabel: message.label,
            binary: message.binary,
            data: message.data,
        }
        for (const cb of this.dataListeners) {
            try { cb(msg) } catch (e) {
                console.error("mesh: data listener error:", e)
            }
        }
    }

    // ── Sending ─────────────────────────────────────────────────────

    /** Every publish goes through here, so {@link outstanding} counts exactly the reported ones. */
    private publish(payload: object, to?: { agentId?: string }, options?: { signal?: AbortSignal }): void {
        if (this.unwatchPublish) this.outstanding += 1
        this.channel.publish(payload, to, options)
    }

    /** Which connections a message from this slot is between. */
    private stamp(slot: PeerSlot): CallGenerations {
        return slot.remoteGeneration ? { gen: slot.generation, peerGen: slot.remoteGeneration } : { gen: slot.generation }
    }

    /**
     * Send to one peer, from one connection to it.
     *
     * Addressed twice, on purpose: `to` on the publish lets a transport with
     * native unicast send to one peer, and `to` in the payload makes a
     * fanout-only transport filter on receipt.
     */
    private sendFrom(peerId: string, slot: PeerSlot, message: CallBody): void {
        this.publish(
            { v: CALL_PROTOCOL_VERSION, call: this.callId, to: peerId, ...message, ...this.stamp(slot) },
            { agentId: peerId },
            { signal: slot.abort.signal },
        )
    }

    /**
     * Send the connection's local description, numbered as {@link CallBody}
     * describes, once it holds this connection's candidates: when ICE gathering
     * completes, or after {@link GATHERING_BOUND_MS}. One message then carries
     * what a message per candidate would, and those overrun the executor's
     * broadcast queue. Candidates gathered later go one by one.
     * A connection that reports no gathering state has nothing to wait for.
     *
     * A new offer replaces an offer still waiting. An answer still waiting goes
     * first: the peer has its own offer out until the answer lands, and an
     * impolite one ignores ours as glare.
     */
    private sendDescription(peerId: string, slot: PeerSlot): void {
        if (slot.unsent?.type === "answer") slot.unsent.send()
        this.dropUnsent(slot)
        const pc = slot.pc
        const { type } = pc.localDescription!
        // Numbered now, so a late answer to the offer before is refused while this one waits.
        const offer = type === "offer" ? ++slot.offers : slot.remoteOffer
        const superseded = type === "answer" && slot.offers > 0 ? slot.offers : undefined
        const send = () => {
            this.dropUnsent(slot)
            // Read now: it includes the candidates gathered since it was set. A newer
            // offer hides an answer from `localDescription`, not from the current one.
            const local = type === "answer" ? (pc.currentLocalDescription ?? pc.localDescription) : pc.localDescription
            slot.lastSent = {
                kind: "description",
                description: { type, sdp: local!.sdp },
                ...(offer !== undefined ? { offer } : {}),
                ...(superseded !== undefined ? { superseded } : {}),
            }
            this.sendFrom(peerId, slot, slot.lastSent)
        }
        // "complete" with no candidate in the description is the gathering before an ICE restart.
        const gathered =
            pc.iceGatheringState === undefined ||
            (pc.iceGatheringState === "complete" && /^a=candidate:/m.test(pc.localDescription!.sdp ?? ""))
        if (gathered) send()
        else slot.unsent = { type, send, timer: setTimeout(send, GATHERING_BOUND_MS) }
    }

    private dropUnsent(slot: PeerSlot): void {
        if (slot.unsent) clearTimeout(slot.unsent.timer)
        slot.unsent = null
    }

    private retire(peerId: string, generation: string | null | undefined): void {
        if (!generation) return
        const list = this.retired.get(peerId) ?? []
        if (list.includes(generation)) return
        list.push(generation)
        if (list.length > MAX_RETIRED_PER_PEER) list.shift()
        this.retired.set(peerId, list)
    }

    // ── Peer connection management ──────────────────────────────────

    private connect(peerId: string): PeerSlot {
        const existing = this.slots.get(peerId)
        if (existing) return existing

        const pc = this.createPeerConnection(this.configuration)
        const slot: PeerSlot = {
            pc,
            abort: new AbortController(),
            generation: newGeneration(),
            remoteGeneration: null,
            // Comparing DIDs gives each pair exactly one polite side
            // without a round trip.
            polite: this.selfId > peerId,
            makingOffer: false,
            ignoreOffer: false,
            stream: new MediaStream(),
            senders: new Map(),
            work: Promise.resolve(),
            remoteReady: false,
            earlyCandidates: [],
            unsent: null,
            lastSent: null,
            offers: 0,
            remoteOffer: undefined,
            supersededOffer: 0,
            lastResent: null,
            everConnected: false,
            offeredAt: 0,
            renegotiating: false,
            offerDeferred: false,
            since: this.now(),
            lastAttempt: 0,
            attempts: 0,
            disconnectedAt: 0,
        }
        slot.ice = this.freshIce(peerId, pc)
        this.slots.set(peerId, slot)
        this.arm(peerId, slot)

        /*
         * Sections, and who creates them.
         *
         * A connection can only carry media of a kind it negotiated a section
         * for. Declaring both up front makes a later mute or camera swap a
         * `replaceTrack` on an existing section.
         *
         * With the tracks already attached. `replaceTrack` applies on a later
         * turn, so an offer made in between describes sections with nothing
         * to send. The other side answers recvonly, and the offer that
         * follows — once the track is on the sender — adds a second section
         * of that kind. Firefox will not reuse a section this side already
         * created for the peer's offer, so the pair ends sendonly on the
         * first video section and recvonly on the second. Firefox then
         * delivers the new section's packets to the first (bug 1874471) and
         * this side stops receiving video, while audio on its own section
         * and the ICE transport keep going. Attaching the track here makes
         * the first offer sendrecv. A peer's first offer that arrives before
         * this side has offered, or that the polite side accepts across its
         * own, is answered on a new connection ({@link reseat}), so Firefox and
         * Chromium — which will not reuse these sections — cannot leave them
         * beside the offer's. Stopping the unused ones instead
         * makes `negotiationneeded` fire on every return to stable: an offer
         * cannot name a section that never had a mid, so the need is never
         * met and the pair renegotiates until the browser falls over.
         *
         * Each connection gets its own stream. One stream shared by every
         * connection is dropped from the survivors when one connection closes.
         * It also gets its own clone of the camera and the mic. A track shared by
         * two connections has been seen to stop on the survivor when one
         * connection closes: the receiver's video packet count freezes while
         * audio on the same transport and the connection stay up. A clone per
         * connection is what stopped that. A shared encoder changing the SSRC
         * is a likely account of it, and was not measured.
         */
        this.declareSending(peerId, slot)

        return slot
    }

    /**
     * Handlers for one peer connection. {@link reseat} binds them again on the
     * replacement, so a handler closed over the connection it was given and
     * does nothing once that connection is no longer the slot's.
     */
    private arm(peerId: string, slot: PeerSlot): void {
        const pc = slot.pc

        const negotiate = async () => {
            if (slot.pc !== pc) return
            if (slot.ice) {
                await slot.ice
                if (slot.pc !== pc) return
            }
            /*
             * An answerer's first offer waits until the pair connects. Before
             * that this side cannot know its answer arrived; if it was lost,
             * the peer still has its offer out, reads this offer as glare and
             * negotiates afresh, and both sides take the same DTLS role
             * ("Failed to set SSL role"). Connecting proves the peer applied
             * the answer: DTLS needs the fingerprint it carries. Once
             * connected the roles are fixed, so later offers go at once.
             * Read from the connection: the browser can fire this while the
             * peer's offer is being applied, before any answer exists.
             */
            if (pc.remoteDescription?.type === "offer" && !slot.everConnected) {
                slot.offerDeferred = true
                return
            }
            slot.offerDeferred = false
            try {
                slot.makingOffer = true
                /*
                 * Always an offer, never "whatever the state calls for". The
                 * browser can fire this during the rollback that accepting the
                 * peer's offer starts; a description picked from the state when
                 * the call runs is then the answer, and the answering path
                 * makes an offer in its place. If the peer's offer got here
                 * first the browser refuses, and asks again once stable.
                 */
                await pc.setLocalDescription({ type: "offer" })
                if (slot.pc !== pc) return
                slot.offeredAt = this.now()
                slot.renegotiating = pc.connectionState === "connected"
                this.sendDescription(peerId, slot)
            } catch (error) {
                if (slot.pc === pc && pc.signalingState === "stable") this.fail(`negotiating with ${peerId}`, error)
            } finally {
                if (slot.pc === pc) slot.makingOffer = false
            }
        }
        pc.onnegotiationneeded = negotiate

        pc.onicecandidate = ({ candidate }) => {
            if (slot.pc !== pc) return
            // A description still waiting will carry this one; no candidate means that was the last.
            if (slot.unsent) {
                if (!candidate) slot.unsent.send()
                return
            }
            if (candidate) this.sendFrom(peerId, slot, { kind: "ice", candidate: candidate.toJSON() })
        }

        pc.ontrack = ({ track }) => {
            slot.stream.addTrack(track)
            // Track events outlive the connection; a replaced one reports nothing.
            const current = () => this.slots.get(peerId) === slot
            const updated = () => {
                if (current()) this.emit("participant-updated", this.participant(peerId, slot))
            }
            // A replaced track (camera → screen) arrives as a new track and
            // the old one ends. Without this the tile would keep rendering it.
            track.addEventListener("ended", () => {
                slot.stream.removeTrack(track)
                if (!current()) return
                this.emit("stream-removed", slot.stream, track)
                updated()
            })
            /*
             * A remote track that stops receiving goes MUTED, not ended. When a
             * peer leaves, crashes or drops off the network the track stays
             * `live` for as long as the connection exists, and a `<video>`
             * goes on painting the last decoded frame. Both edges, because a
             * connection that recovers unmutes the same track.
             */
            track.addEventListener("mute", updated)
            track.addEventListener("unmute", updated)
            this.emit("stream-added", slot.stream, track)
        }

        pc.onconnectionstatechange = () => {
            if (slot.pc !== pc) return
            const state = pc.connectionState
            this.states.set(peerId, state)
            if (state === "connected") {
                slot.everConnected = true
                // The budget bounds one failure, not a session: a call that
                // drops and recovers twice must not run out of repairs.
                slot.attempts = 0
                slot.disconnectedAt = 0
                if (slot.offerDeferred && pc.signalingState === "stable") void negotiate()
            }
            if (state === "disconnected" && !slot.disconnectedAt) {
                slot.disconnectedAt = this.now()
            }
            if (state === "connected" || state === "failed") slot.disconnectedAt = 0
            this.emit("peer-state", peerId, state)
            // `failed` is actionable at once — there is nothing in flight to wait for.
            if (state === "failed") this.tick()
        }
    }

    /** One section per kind, a clone of each track already on it. */
    private declareSending(peerId: string, slot: PeerSlot): void {
        const pc = slot.pc
        const group = new MediaStream()
        for (const kind of ["audio", "video"] as const) {
            const source = this.outbound.get(kind) ?? null
            // Cloned before `addTransceiver`: the sender's track has to be set
            // synchronously, or the first offer describes a section with nothing
            // to send. See {@link putTrack} for why it is a clone.
            const sending = source ? source.clone() : null
            if (sending) group.addTrack(sending)
            try {
                const transceiver = sending
                    ? pc.addTransceiver(sending, { direction: "sendrecv", streams: [group] })
                    : pc.addTransceiver(kind, { direction: "sendrecv" })
                slot.senders.set(kind, transceiver.sender)
                if (source && sending) this.owned.set(transceiver.sender, { source, clone: sending })
            } catch (error) {
                if (sending) this.stopClone(sending)
                this.fail(`preparing ${kind} for ${peerId}`, error)
            }
        }
    }

    /**
     * Put `source` on `sender`, or nothing when `source` is null.
     *
     * Each sender gets its own clone. A track shared by two connections has
     * been seen to stop on the survivor when one connection closes, while
     * audio on that transport and the connection stay up. A clone per
     * connection is what stopped that. A shared encoder changing the SSRC is
     * a likely account of it, and was not measured. A later offer for the
     * same source reuses the live clone, so renegotiating does not replace it
     * on purpose. The previous clone is stopped only after the sender accepts
     * the new track. A refusal stops the clone that was just minted and leaves
     * the one the sender still holds. The source is never stopped.
     *
     * A fresh clone is remembered in {@link inflight} for the await. Disconnect,
     * reseat and an offer that rejects the sender's section stop it there. The
     * browser aborts a pending `replaceTrack` when the connection closes and
     * does not settle the promise, so this resolves without waiting for it
     * and does not reject. The caller has
     * already stored the track, and the connection that takes over sends it.
     * A replacement queued on that sender finds the sender gone and does not
     * mint a clone.
     *
     * Calls on one sender run in order while the connection is live.
     * `sender.track` changes only when `replaceTrack` settles, so a mute that
     * looks while a camera is still attaching would otherwise see a null
     * track and skip `replaceTrack(null)`.
     */
    private async putTrack(sender: RTCRtpSender, source: MediaStreamTrack | null): Promise<void> {
        const previous = this.senderTail.get(sender) ?? Promise.resolve()
        let release = () => {}
        const gate = new Promise<void>((resolve) => { release = resolve })
        // A refusal must not strand the next replacement behind a rejected tail.
        const finished = previous.then(() => gate, () => gate)
        this.senderTail.set(sender, finished)
        try {
            await previous
            await this.applyTrack(sender, source)
        } finally {
            release()
            if (this.senderTail.get(sender) === finished) this.senderTail.delete(sender)
        }
    }

    /** Prepare, replace and commit one track. Caller serialises this per sender. */
    private async applyTrack(sender: RTCRtpSender, source: MediaStreamTrack | null): Promise<void> {
        // A queued call whose predecessor was dropped must not mint a clone
        // for a sender that no longer belongs to a live connection.
        if (!this.senderLive(sender)) return
        const prepared = this.prepareTrack(sender, source)
        if (!this.senderLive(sender)) {
            if (prepared.fresh && prepared.track) this.stopClone(prepared.track)
            return
        }
        if (prepared.fresh && prepared.track) this.inflight.set(sender, prepared.track)
        try {
            if (sender.track !== prepared.track) await this.replaceOrDrop(sender, prepared.track)
        } catch (error) {
            this.abandonInflight(sender, prepared)
            throw error
        }
        // Teardown took the clone while `replaceTrack` was pending. Recording
        // it now would undo that, and the promise may equally never settle.
        if (!this.senderLive(sender)) return
        if (prepared.fresh && prepared.track && this.inflight.get(sender) !== prepared.track) return
        if (prepared.fresh && prepared.track) this.inflight.delete(sender)
        this.commitTrack(sender, source, prepared.track, prepared.fresh)
    }

    /**
     * `sender.replaceTrack`, or a resolution when the sender is dropped first.
     * The native promise is left pending in that case. The browser does not
     * settle it, and a later rejection must not surface.
     */
    private async replaceOrDrop(sender: RTCRtpSender, track: MediaStreamTrack | null): Promise<void> {
        let wake = () => {}
        const dropped = new Promise<void>((resolve) => {
            wake = resolve
            if (this.droppedSenders.has(sender)) {
                resolve()
                return
            }
            const waiters = this.droppedWaiters.get(sender) ?? []
            waiters.push(resolve)
            this.droppedWaiters.set(sender, waiters)
        })
        const native = sender.replaceTrack(track)
        void native.catch(() => undefined)
        try {
            await Promise.race([native, dropped])
        } finally {
            this.forgetDroppedWaiter(sender, wake)
        }
    }

    /** `sender` is not dropped, and is on a connection this mesh still holds. */
    private senderLive(sender: RTCRtpSender): boolean {
        if (this.closed || this.droppedSenders.has(sender)) return false
        for (const slot of this.slots.values()) {
            if (this.sendersOf(slot).includes(sender)) return true
        }
        return false
    }

    private forgetDroppedWaiter(sender: RTCRtpSender, wake: () => void): void {
        const waiters = this.droppedWaiters.get(sender)
        if (!waiters) return
        const index = waiters.indexOf(wake)
        if (index !== -1) waiters.splice(index, 1)
        if (waiters.length === 0) this.droppedWaiters.delete(sender)
    }

    /** Unblock replacements on senders that will not send again, and drop their queue. */
    private dropSenderWork(senders: RTCRtpSender[]): void {
        for (const sender of senders) {
            this.droppedSenders.add(sender)
            this.senderTail.delete(sender)
            const waiters = this.droppedWaiters.get(sender)
            this.droppedWaiters.delete(sender)
            if (waiters) for (const wake of waiters) wake()
        }
    }

    /** Stop a fresh clone `replaceTrack` refused, unless teardown already did. */
    private abandonInflight(
        sender: RTCRtpSender,
        prepared: { track: MediaStreamTrack | null; fresh: boolean },
    ): void {
        if (!prepared.fresh || !prepared.track) return
        if (this.inflight.get(sender) !== prepared.track) return
        this.inflight.delete(sender)
        this.stopClone(prepared.track)
    }

    /** The track to give `sender`. A fresh clone is not owned until {@link commitTrack}. */
    private prepareTrack(
        sender: RTCRtpSender,
        source: MediaStreamTrack | null,
    ): { track: MediaStreamTrack | null; fresh: boolean } {
        if (!source) return { track: null, fresh: false }
        const held = this.owned.get(sender)
        if (held && held.source === source && held.clone.readyState === "live") return { track: held.clone, fresh: false }
        return { track: source.clone(), fresh: true }
    }

    /** Record what `sender` encodes, once `replaceTrack` has accepted it. */
    private commitTrack(sender: RTCRtpSender, source: MediaStreamTrack | null, track: MediaStreamTrack | null, fresh: boolean): void {
        const held = this.owned.get(sender)
        if (!source || !track) {
            if (held) {
                this.stopClone(held.clone)
                this.owned.delete(sender)
            }
            return
        }
        if (!fresh) return
        if (held && held.clone !== track) this.stopClone(held.clone)
        this.owned.set(sender, { source, clone: track })
    }

    /** `stop` on a clone. Never the camera or the mic the caller handed in. */
    private stopClone(clone: MediaStreamTrack): void {
        if (clone.readyState === "ended") return
        try {
            clone.stop()
        } catch {
            // Already ended, or a sender the browser has dropped.
        }
    }

    /** Stop one sender's clone and forget it. The source stays live. */
    private releaseSender(sender: RTCRtpSender): void {
        const held = this.owned.get(sender)
        if (!held) return
        this.stopClone(held.clone)
        this.owned.delete(sender)
    }

    /**
     * Every sender on this connection, not only the one `slot.senders` remembers
     * per kind. An offer can carry two sections of one kind; the kind map holds
     * one of them.
     */
    private sendersOf(slot: PeerSlot): RTCRtpSender[] {
        const mine: RTCRtpSender[] = []
        const seen = new Set<RTCRtpSender>()
        const add = (sender: RTCRtpSender) => {
            if (seen.has(sender)) return
            seen.add(sender)
            mine.push(sender)
        }
        for (const sender of slot.senders.values()) add(sender)
        if (typeof slot.pc.getSenders === "function") {
            for (const sender of slot.pc.getSenders()) add(sender)
        }
        return mine
    }

    /**
     * Stop the clones one connection was encoding, including one `replaceTrack`
     * has not accepted. The sources stay live for the others.
     */
    private releaseClones(slot: PeerSlot): void {
        this.releaseSenders(this.sendersOf(slot))
    }

    /** {@link releaseClones} for some senders: ones that will not send again. */
    private releaseSenders(senders: RTCRtpSender[]): void {
        for (const sender of senders) {
            const pending = this.inflight.get(sender)
            if (pending) {
                this.inflight.delete(sender)
                this.stopClone(pending)
            }
            this.releaseSender(sender)
        }
        // After the clones are stopped. Waking a waiter before that would let
        // it record a clone this loop is about to drop.
        this.dropSenderWork(senders)
    }

    /** This slot still owns `pc`. False after a disconnect or a reseat during an await. */
    private slotCurrent(peerId: string, slot: PeerSlot, pc: RTCPeerConnection): boolean {
        return !this.closed && this.slots.get(peerId) === slot && slot.pc === pc
    }

    /**
     * Release the senders of sections a description rejected, and forget
     * them. The browser stops such a transceiver: `replaceTrack` on its sender
     * rejects and `getSenders` leaves it out, so no teardown would reach a
     * clone on it. An answer also takes the transceiver out of
     * `getTransceivers`, so a held sender that no transceiver carries is one
     * of them.
     */
    private releaseRejectedSenders(slot: PeerSlot): void {
        const pc = slot.pc
        if (typeof pc.getTransceivers !== "function") return
        const transceivers = pc.getTransceivers()
        const rejected = transceivers
            .filter((transceiver) => transceiver.direction === "stopped")
            .map((transceiver) => transceiver.sender)
        for (const [kind, sender] of slot.senders) {
            if (transceivers.some((item) => item.sender === sender && item.direction !== "stopped")) continue
            slot.senders.delete(kind)
            rejected.push(sender)
        }
        this.releaseSenders(rejected)
    }

    private sectionKind(transceiver: RTCRtpTransceiver): "audio" | "video" | null {
        const kind = transceiver.receiver?.track?.kind ?? transceiver.sender?.track?.kind
        return kind === "audio" || kind === "video" ? kind : null
    }

    /**
     * This is the first description from the peer, and this side had already
     * created sections for an offer of its own: not made yet, or crossing the
     * peer's, which applying the peer's rolls back. A rollback only takes their
     * mids away, and a remote offer does not reuse an `addTransceiver` section,
     * so answer on a connection that has none.
     * A connection that has already applied a remote description is
     * renegotiating: its sections have mids and the offer names them.
     */
    private shouldReseatForOffer(slot: PeerSlot): boolean {
        const pc = slot.pc
        if (pc.remoteDescription) return false
        if (typeof pc.getTransceivers !== "function") return false
        return pc.getTransceivers().some((transceiver) => transceiver.direction !== "stopped")
    }

    /** Swap in a connection with no sections. The slot, and its generation, stay. */
    private reseat(peerId: string, slot: PeerSlot): void {
        // Stop this connection's clones. The replacement encodes new ones, and
        // the camera the caller holds is not one of them.
        this.releaseClones(slot)
        const old = slot.pc
        old.onnegotiationneeded = null
        old.onicecandidate = null
        old.ontrack = null
        old.onconnectionstatechange = null
        try { old.close() } catch (error) {
            this.fail(`replacing the connection to ${peerId}`, error)
        }
        slot.pc = this.createPeerConnection(this.configuration)
        slot.ice = this.freshIce(peerId, slot.pc)
        slot.senders.clear()
        slot.makingOffer = false
        slot.ignoreOffer = false
        slot.offerDeferred = false
        slot.renegotiating = false
        slot.offeredAt = 0
        // The description this connection sent described sections it no longer has.
        slot.lastSent = null
        slot.lastResent = null
        this.arm(peerId, slot)
    }

    /**
     * Send on the offer's sections, before the answer.
     *
     * The connection {@link reseat} installed has only the sections the offer
     * created, and they arrive recvonly. One section of each kind carries our
     * track, and only a section whose offered direction still lets us send
     * (`sendrecv` or `recvonly`, RFC 3264 §6.1). The sender already in use is
     * kept when it is still one of those. Another section is used only when
     * it is not, and then the last such section in the offer — the one added
     * beside a section that can no longer carry local media. A `sendonly` or
     * `inactive` section cannot: the answer intersects to recvonly or
     * inactive. Every adopted audio and video section is sendrecv, with or
     * without a track, so a camera or mic turned on later is a `replaceTrack`
     * and does not need a new offer. The answer still intersects with the
     * offer's direction. A section we are not sending on is not given a clone.
     */
    private async adoptOfferSections(peerId: string, slot: PeerSlot, sdp?: string): Promise<void> {
        const pc = slot.pc
        if (!this.slotCurrent(peerId, slot, pc)) return
        if (typeof pc.getTransceivers !== "function") return
        const kept = pc.getTransceivers().filter((transceiver) => transceiver.mid != null)
        const sections = kept.length > 0 ? kept : pc.getTransceivers()
        const offered = offeredDirections(sdp)
        const directionOf = (transceiver: RTCRtpTransceiver): OfferDirection => {
            const mid = transceiver.mid
            if (mid && offered.has(mid)) return offered.get(mid)!
            return "sendrecv"
        }
        const canSend = (transceiver: RTCRtpTransceiver) =>
            transceiver.direction !== "stopped" && offerAcceptsSend(directionOf(transceiver))

        const chosen = new Map<"audio" | "video", RTCRtpTransceiver>()
        const adopted: RTCRtpTransceiver[] = []
        for (const transceiver of sections) {
            if (transceiver.direction === "stopped") continue
            const kind = this.sectionKind(transceiver)
            if (!kind) continue
            adopted.push(transceiver)
            // Last eligible section. Replaced below when the current sender is still eligible.
            if (canSend(transceiver)) chosen.set(kind, transceiver)
        }
        for (const kind of ["audio", "video"] as const) {
            const current = slot.senders.get(kind)
            const currentSection = sections.find((transceiver) => transceiver.sender === current)
            if (currentSection && canSend(currentSection)) chosen.set(kind, currentSection)
        }

        // Drop a clone on any section of this kind we are not going to send on.
        for (const kind of ["audio", "video"] as const) {
            const transceiver = chosen.get(kind)
            const sender = transceiver?.sender
            const displaced = slot.senders.get(kind)
            if (!sender) {
                if (displaced) {
                    this.releaseSender(displaced)
                    slot.senders.delete(kind)
                }
                continue
            }
            if (displaced && displaced !== sender) this.releaseSender(displaced)
            for (const other of this.sendersOf(slot)) {
                if (other === sender) continue
                const held = this.owned.get(other)
                if (held?.clone.kind === kind) this.releaseSender(other)
            }
            slot.senders.set(kind, sender)
        }

        for (const transceiver of adopted) {
            if (!this.slotCurrent(peerId, slot, pc)) return
            const kind = this.sectionKind(transceiver)!
            const sending = chosen.get(kind)?.sender === transceiver.sender
            try {
                if (sending) {
                    await this.putTrack(transceiver.sender, this.outbound.get(kind) ?? null)
                    // `putTrack` records the clone after this await. A disconnect
                    // in between has already released whatever was owned then.
                    if (!this.slotCurrent(peerId, slot, pc)) {
                        this.releaseSender(transceiver.sender)
                        return
                    }
                }
                transceiver.direction = "sendrecv"
            } catch (error) {
                if (!this.slotCurrent(peerId, slot, pc)) {
                    this.releaseSender(transceiver.sender)
                    return
                }
                this.fail(`sending ${kind} to ${peerId}`, error)
            }
        }
    }

    /** Close one pair's connection, without telling anyone it happened. */
    private disconnect(peerId: string): void {
        const slot = this.slots.get(peerId)
        if (!slot) return
        // Stop this connection's clones before it goes. The other connections
        // keep theirs, and the camera the caller holds is not one of them.
        this.releaseClones(slot)
        this.dropUnsent(slot)
        slot.abort.abort()
        slot.pc.onnegotiationneeded = null
        slot.pc.onicecandidate = null
        slot.pc.ontrack = null
        slot.pc.onconnectionstatechange = null
        try { slot.pc.close() } catch (error) {
            this.fail(`closing connection to ${peerId}`, error)
        }
        this.slots.delete(peerId)
        this.states.delete(peerId)
        // A late message from the peer's connection must not be mistaken for a
        // new one when the peer returns.
        this.retire(peerId, slot.remoteGeneration)
        // Held signalling belongs to the connection going away.
        this.pending.delete(peerId)
    }

    /** The peer left the call. */
    private removePeer(peerId: string): void {
        const slot = this.slots.get(peerId)
        if (!slot) return
        this.disconnect(peerId)
        this.renegotiationRepairs.delete(peerId)
        this.emit("participant-left", this.participant(peerId, slot))
    }

    // ── Pending message buffer ──────────────────────────────────────

    /**
     * Signalling that arrived before the roster caught up, kept until it does.
     *
     * A peer who denied the microphone has no outbound tracks, so it never
     * fires `negotiationneeded` again after its offer is dropped. It joined and
     * connected to nobody. Bounded on both axes, because this buffers messages
     * from agents the roster has not vouched for. Overflow drops the oldest.
     */
    private hold(peerId: string, message: CallMessage): void {
        if (!this.pending.has(peerId) && this.pending.size >= MAX_PENDING_PEERS) return
        const queue = this.pending.get(peerId) ?? []
        queue.push(message)
        // An offer is followed by its candidates; dropping the oldest message
        // would drop the offer, which the pair cannot start without. Drop the
        // oldest message that is not a description or a reset instead.
        while (queue.length > MAX_PENDING_PER_PEER) {
            const spare = queue.findIndex((held) => held.kind !== "description" && held.kind !== "reset")
            queue.splice(spare === -1 ? 0 : spare, 1)
        }
        this.pending.set(peerId, queue)
    }

    /** Replay what this peer sent while we were still learning it belongs here. */
    private release(peerId: string, slot: PeerSlot): void {
        const queue = this.pending.get(peerId)
        if (!queue) return
        this.pending.delete(peerId)
        // Enqueued rather than started all at once, on a connection that is
        // also about to fire `negotiationneeded` for its new transceivers.
        for (const message of queue) this.enqueue(peerId, slot, message)
    }

    // ── Message handling ────────────────────────────────────────────

    /** Put one message on this peer's queue. The chain never rejects — `handle` reports its own failures. */
    private enqueue(peerId: string, slot: PeerSlot, message: CallMessage): void {
        slot.work = slot.work.then(async () => {
            if (this.closed) return
            await slot.ice
            const current = this.slots.get(peerId)
            if (!current) return
            // The pair was rebuilt while this waited. A message that names its
            // connections follows the pair to its replacement and gets judged
            // there; one that does not is about a connection that is gone.
            if (current !== slot) {
                if (message.gen) this.enqueue(peerId, current, message)
                return
            }
            await this.handle(peerId, slot, message)
        })
    }

    /**
     * Where a message stands against the connection this side holds for its sender.
     *
     * - `current` — from the peer connection this one talks to, or the first to
     *   name itself, or it names nothing (a peer predating generations).
     * - `stale` — for a connection of this side's that was replaced, or from
     *   one of the peer's that was. Nothing it says applies.
     * - `newer` — from a peer connection this side has not met: the peer has started over.
     */
    private placeOf(peerId: string, slot: PeerSlot, message: CallMessage): "current" | "stale" | "newer" {
        if (message.peerGen && message.peerGen !== slot.generation) return "stale"
        if (!message.gen) return "current"
        if (this.retired.get(peerId)?.includes(message.gen)) return "stale"
        if (!slot.remoteGeneration || slot.remoteGeneration === message.gen) return "current"
        return "newer"
    }

    private async handle(peerId: string, slot: PeerSlot, message: CallMessage): Promise<void> {
        try {
            const place = this.placeOf(peerId, slot, message)
            if (place === "stale") return
            if (place === "current" && message.gen && !slot.remoteGeneration) slot.remoteGeneration = message.gen

            if (message.kind === "reset") {
                // The peer is starting over. Rebuild to match and say nothing
                // back — two peers answering resets with resets is a loop.
                this.retire(peerId, message.gen)
                this.rebuild(peerId, { announce: false, rung: "rebuild" })
                return
            }

            if (place === "newer") {
                // A candidate can overtake the offer it belongs to, so it waits.
                if (message.kind === "ice") {
                    if (slot.earlyCandidates.length < MAX_EARLY_CANDIDATES) {
                        slot.earlyCandidates.push({ gen: message.gen, candidate: message.candidate })
                    }
                    return
                }
                /*
                 * The peer has a connection this side never heard from: a
                 * reload, a rebuild whose reset was lost, a reset this offer
                 * overtook. Applying its offer here is the "order of m-lines"
                 * refusal, so this side starts over too, and applies the offer
                 * at once — an offer of its own would collide with it. An
                 * answer from an unknown connection has nothing to apply to;
                 * the rebuilt side offers afresh.
                 */
                const next = this.rebuild(peerId, { announce: false, rung: "rebuild" })
                next.earlyCandidates = slot.earlyCandidates.filter((held) => held.gen === message.gen)
                if (message.kind === "description" && message.description.type === "offer") {
                    next.remoteGeneration = message.gen ?? null
                    next.work = this.handle(peerId, next, message)
                }
                return
            }

            if (message.kind === "description") {
                const { description } = message
                // An offer overtaken on this unordered transport, by a later
                // offer or by an answer, describes a negotiation, or a whole
                // connection, the peer has moved past. The number last applied
                // arriving again is the resend rung's copy, and is answered.
                if (
                    description.type === "offer" &&
                    message.offer !== undefined &&
                    ((slot.remoteOffer !== undefined && message.offer < slot.remoteOffer) ||
                        message.offer <= slot.supersededOffer)
                ) return
                const collision =
                    description.type === "offer" &&
                    (slot.makingOffer || slot.pc.signalingState !== "stable")

                // The impolite peer wins a collision by ignoring the other's
                // offer; the polite peer yields, and `setRemoteDescription`
                // performs the implicit rollback that lets it accept.
                slot.ignoreOffer = !slot.polite && collision
                if (slot.ignoreOffer) return
                // An answer with no offer out is a late duplicate — the
                // resend rung got one answer for each copy. Expected on this
                // transport, so not an error.
                if (description.type === "answer" && slot.pc.signalingState === "stable") return
                // An answer to an earlier offer of this connection — a late copy
                // from the resend rung — would be refused against the current one.
                if (description.type === "answer" && message.offer !== undefined && message.offer !== slot.offers) return

                /*
                 * Before the description is applied. Afterwards the offer's
                 * sections are already on this connection, beside any it created.
                 */
                // A description of ours still waiting is rolled back or replaced by this one:
                // an answer here means that was an offer, and an offer here is one we
                // answer anew (a waiting answer was to the peer's earlier offer).
                this.dropUnsent(slot)
                if (description.type === "offer" && this.shouldReseatForOffer(slot)) this.reseat(peerId, slot)
                // The answer gathers with the connection's ICE servers. A connection that a rebuild or
                // a reseat made just now can still be reading them: the queue did not wait for it.
                if (description.type === "offer" && slot.ice) {
                    const pc = slot.pc
                    await slot.ice
                    if (!this.slotCurrent(peerId, slot, pc)) return
                }
                await slot.pc.setRemoteDescription(
                    description.sdp === undefined
                        ? description
                        : { type: description.type, sdp: withoutVp9ReceiveLimits(description.sdp) },
                )
                this.releaseRejectedSenders(slot)
                if (description.type === "offer") slot.remoteOffer = message.offer
                if (description.type === "answer" && message.superseded !== undefined) {
                    slot.supersededOffer = message.superseded
                }
                // An answer settles this side's offer, and accepting the
                // peer's offer rolled it back. Either way none is pending.
                // An answered renegotiation is the evidence the connected-pair
                // repair waits for, so only that clears its budget.
                if (description.type === "answer" && slot.renegotiating) {
                    this.renegotiationRepairs.delete(peerId)
                    if (slot.pc.connectionState === "connected") slot.attempts = 0
                }
                slot.offeredAt = 0
                slot.renegotiating = false
                // Candidates become applicable exactly here. On an unordered
                // transport a candidate overtaking its offer is the normal case.
                slot.remoteReady = true
                await this.flushCandidates(peerId, slot)

                if (description.type === "offer") {
                    const pc = slot.pc
                    await this.adoptOfferSections(peerId, slot, description.sdp)
                    // The peer can leave while the offer's sections are adopted.
                    // Answering then would describe a connection that is gone.
                    if (!this.slotCurrent(peerId, slot, pc)) return
                    await slot.pc.setLocalDescription({ type: "answer" })
                    if (!this.slotCurrent(peerId, slot, pc)) return
                    this.sendDescription(peerId, slot)
                }
                return
            }

            if (message.kind !== "ice") return

            if (!slot.remoteReady || !describes(slot.pc.remoteDescription, message.candidate)) {
                if (slot.earlyCandidates.length < MAX_EARLY_CANDIDATES) {
                    slot.earlyCandidates.push({ gen: message.gen, candidate: message.candidate })
                }
                return
            }

            try {
                await slot.pc.addIceCandidate(message.candidate)
            } catch (error) {
                // Candidates for an offer we deliberately ignored will fail,
                // and that is expected. Anything else is real.
                if (!slot.ignoreOffer) throw error
            }
        } catch (error) {
            this.fail(`handling ${message.kind} from ${peerId}`, error)
        }
    }

    private async flushCandidates(peerId: string, slot: PeerSlot): Promise<void> {
        if (!slot.earlyCandidates.length) return
        // Only this connection's, for the description now applied. A candidate from a peer
        // connection it has not met, or from an ICE restart still to land, stays held.
        const mine = (held: { gen?: string; candidate: RTCIceCandidateInit }) =>
            (!held.gen || held.gen === slot.remoteGeneration) && describes(slot.pc.remoteDescription, held.candidate)
        const ready = slot.earlyCandidates.filter(mine).map((held) => held.candidate)
        slot.earlyCandidates = slot.earlyCandidates.filter((held) => !mine(held))
        for (const candidate of ready) {
            try {
                await slot.pc.addIceCandidate(candidate)
            } catch (error) {
                // One stale candidate must not stop the rest.
                this.fail(`applying a held candidate from ${peerId}`, error)
            }
        }
    }

    // ── Recovery ────────────────────────────────────────────────────

    /**
     * Throw this pair away and start again. Attempts carry over to the new
     * slot, or a pair that rebuilds every time would never reach
     * {@link MAX_RECOVERY_ATTEMPTS}.
     */
    private rebuild(peerId: string, opts: { announce: boolean; rung: RecoveryRung }): PeerSlot {
        const previous = this.slots.get(peerId)
        const attempts = (previous?.attempts ?? 0) + 1
        // Sent from the connection being thrown away, so the peer can tell a late reset
        // from a new one. Once: a copy sent after the replacement's offer would end the
        // replacement, and that offer tells a peer that missed the reset to start over.
        if (previous && opts.announce) this.sendFrom(peerId, previous, { kind: "reset" })
        this.disconnect(peerId)
        const slot = this.connect(peerId)
        slot.attempts = attempts
        slot.lastAttempt = this.now()
        // The participant's stream is a new object; consumers holding the old one render a dead stream.
        this.emit("participant-updated", this.participant(peerId, slot))
        this.emit("peer-recovery", peerId, { rung: opts.rung, attempts })
        return slot
    }

    /**
     * One pair, one repair, on whichever rung its state calls for, cheapest first:
     *
     * 1. **ICE restart.** Keeps the connection and DTLS session; only
     *    re-gathers the transport. For `failed` and a `disconnected` that did
     *    not come back.
     * 2. **Resend the description.** For a handshake that never completed,
     *    which on this transport means a message was dropped — either half.
     * 3. **Rebuild.** When there is nothing to resend, or the rungs above were tried.
     */
    private repair(peerId: string, slot: PeerSlot): void {
        slot.lastAttempt = this.now()
        const attempts = slot.attempts + 1
        slot.attempts = attempts

        const state = slot.pc.connectionState
        const canRestart = typeof slot.pc.restartIce === "function"

        if ((state === "failed" || state === "disconnected") && canRestart && slot.remoteReady) {
            if (this.restartIceOf(peerId, slot.pc, (error) => this.fail(`restarting ice with ${peerId}`, error))) {
                this.emit("peer-recovery", peerId, { rung: "ice-restart", attempts })
                return
            }
        }

        const unanswered = slot.offeredAt > 0 && slot.pc.signalingState === "have-local-offer"
        if (state === "connected") {
            this.renegotiationRepairs.set(peerId, (this.renegotiationRepairs.get(peerId) ?? 0) + 1)
        }
        if ((!slot.everConnected || unanswered) && slot.lastSent && slot.lastSent.description.sdp !== slot.lastResent) {
            slot.lastResent = slot.lastSent.description.sdp ?? null
            this.sendFrom(peerId, slot, slot.lastSent)
            this.emit("peer-recovery", peerId, { rung: "resend", attempts })
            return
        }

        // Undo the increment `rebuild` is about to make again, so one repair counts once.
        slot.attempts = attempts - 1
        this.rebuild(peerId, { announce: true, rung: "rebuild" })
    }

    /**
     * The network changed: every pair's path is likely gone, though ICE has
     * noticed on none yet. Each negotiated pair takes the ladder's first rung
     * now, all at once — an ICE restart is one offer per pair, and waiting
     * for each to time out costs seconds of silence. Pairs still negotiating
     * have nothing to restart; the sweep keeps looking after them.
     *
     * It skips the sweep's guards (`outstanding`, one pair per sweep) on
     * purpose. They stop the sweep reading a slow send as a lost one and
     * escalating every pair at once. Here nothing is judged lost, and the
     * rung is the first one: one offer per pair, each to a different peer.
     * A restart offer that is lost falls to the sweep, guards and all.
     */
    private restartAll(): void {
        if (this.closed) return
        const at = this.now()
        for (const [peerId, slot] of this.slots) {
            if (!slot.remoteReady || typeof slot.pc.restartIce !== "function") continue
            // Spaced from the sweep's next rung, but not charged to the pair's
            // budget: a network change judges no pair lost.
            slot.lastAttempt = at
            if (this.restartIceOf(peerId, slot.pc, (error) => this.fail(`restarting ice with ${peerId}`, error))) {
                this.emit("peer-recovery", peerId, { rung: "ice-restart", attempts: slot.attempts })
            }
        }
        this.lastRepairAt = at
    }

    /** Whether this pair has been given long enough, and whether it is this side's turn to act. */
    private dueForRepair(peerId: string, slot: PeerSlot, at: number): boolean {
        const state = slot.pc.connectionState
        if (slot.attempts >= MAX_RECOVERY_ATTEMPTS) return false
        /*
         * Connected, with an offer of this side's never answered: an ICE
         * restart, or the offer for a section `replaceTrack` had to add. It
         * can be lost, or reach an impolite peer before an answer it follows,
         * which reads it as glare and ignores it. Nothing else revisits a
         * connected pair, so what the offer asked for would never happen.
         * Only this side can see the offer is pending, so it acts without the
         * polite wait.
         */
        if (state === "connected") {
            if (!slot.offeredAt || slot.pc.signalingState !== "have-local-offer") return false
            if ((this.renegotiationRepairs.get(peerId) ?? 0) >= MAX_RECOVERY_ATTEMPTS) return false
            return at - Math.max(slot.offeredAt, slot.lastAttempt) >= RECOVERY_INTERVAL_MS
        }

        // The impolite peer repairs first; the polite one waits twice as long,
        // which covers an impolite side whose roster never listed this peer.
        const patience = slot.polite ? 2 : 1

        if (state === "disconnected" && slot.disconnectedAt) {
            return at - slot.disconnectedAt >= DISCONNECT_GRACE_MS * patience
        }
        if (state === "failed") {
            return at - Math.max(slot.lastAttempt, slot.since) >= RECOVERY_INTERVAL_MS * patience
        }
        // 'new' | 'connecting' | 'closed' — a handshake that has not finished.
        const from = slot.lastAttempt || slot.since
        const deadline = slot.lastAttempt ? RECOVERY_INTERVAL_MS : HANDSHAKE_GRACE_MS
        return at - from >= deadline * patience
    }

    /**
     * Look at every connection and repair what is stuck. Driven by an internal
     * timer; public because tests drive it by hand.
     */
    tick(): void {
        if (this.closed) return
        // Nothing is repaired while a send is unaccounted for: an offer not
        // yet delivered and an offer lost look the same from here.
        if (this.outstanding > 0) return
        const at = this.now()
        if (this.lastRepairAt && at - this.lastRepairAt < REPAIR_SPACING_MS) return
        for (const [peerId, slot] of [...this.slots]) {
            if (!this.dueForRepair(peerId, slot, at)) continue
            this.lastRepairAt = at
            this.repair(peerId, slot)
            // One pair per sweep: a network that just came back has every pair
            // due at once, and a burst of offers is what made them fail.
            break
        }
    }
}
