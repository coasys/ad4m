import {ApiClient, CallOptions } from '../apiClient'
import { Address } from "../Address"
import { DID } from "../DID"
import { OnlineAgent, TelepresenceSignalCallback } from "../language/Language"
import { Perspective, PerspectiveExpression, PerspectiveUnsignedInput } from "../perspectives/Perspective"
import { PerspectiveHandle } from "../perspectives/PerspectiveHandle"
import { keepNewPerspective, perspectiveList } from "../perspectives/perspectiveList"
import { NeighbourhoodProxy } from "./NeighbourhoodProxy"
import type { AdmissionOutcome, AdmissionRule } from "./AdmissionRule"
import type { Vrc } from "../generated/api/Vrc"
import type {
    CallSessionInfo,
    SfuAnswerResult,
    SfuCallRenegotiationOffer,
    SfuCascadeStatus,
    SfuConfig,
    SfuDataMessage,
    SfuMigrateEvent,
    SfuParticipantQualityPreference,
    SfuQualityPreference,
    SfuResumeResult,
    SfuRoomInfo,
    SfuRoomRoster,
    SfuSessionReplaced,
} from "./SfuTypes"

export class NeighbourhoodClient {
    #apiClient: ApiClient
    #signalHandlers: Map<string, TelepresenceSignalCallback[]> = new Map()
    #signalUnsubscribers: Map<string, () => void> = new Map()

    constructor(baseUrl: string, token?: string, sharedApiClient?: ApiClient) {
        this.#apiClient = sharedApiClient || new ApiClient(baseUrl, token)
    }

    async publishFromPerspective(
        perspectiveUUID: string,
        linkLanguage: Address,
        meta: Perspective,
        options?: CallOptions,
    ): Promise<string> {
        // The publish changes the perspective's handle (shared URL, state), but its reply is only
        // the URL: the held list is stale, and the next read asks the executor.
        try {
            return await this.#apiClient.call('neighbourhood.publish', {
                perspectiveUuid: perspectiveUUID, linkLanguage, meta: Perspective.toWire(meta)
            }, options)
        } finally {
            perspectiveList(this.#apiClient).invalidate()
        }
    }

    async joinFromUrl(url: string, options?: CallOptions): Promise<PerspectiveHandle> {
        const handle = PerspectiveHandle.fromWire(await this.#apiClient.call('neighbourhood.join', { url }, options))
        keepNewPerspective(this.#apiClient, handle)
        return handle
    }

    async otherAgents(perspectiveUUID: string): Promise<DID[]> {
        return this.#apiClient.call('neighbourhood.otherAgents', { uuid: perspectiveUUID })
    }

    /** The creator's rule for who may join (`neighbourhood.setAdmissionRule`). */
    async setAdmissionRule(perspectiveUUID: string, rule: AdmissionRule): Promise<boolean> {
        return this.#apiClient.call('neighbourhood.setAdmissionRule', { uuid: perspectiveUUID, rule })
    }

    /** The rule this executor derives from the links it holds, or `null` while none has arrived. */
    async admissionRule(perspectiveUUID: string): Promise<AdmissionRule | null> {
        return this.#apiClient.call('neighbourhood.admissionRule', { uuid: perspectiveUUID })
    }

    /**
     * Asks the members to count the caller in. `vrcs` are the caller's credentials, as the
     * identity's private record holds them (`vouch::credentials` of the identity client). Under a
     * `vouches` rule the executor shows those of the rule's context to one member, sealed, never
     * as links; every member checks each one itself. An open rule needs none.
     */
    async requestAdmission(perspectiveUUID: string, vrcs: Vrc[] = []): Promise<AdmissionOutcome> {
        return this.#apiClient.call('neighbourhood.requestAdmission', { uuid: perspectiveUUID, vrcs })
    }

    async hasTelepresenceAdapter(perspectiveUUID: string): Promise<boolean> {
        return this.#apiClient.call('neighbourhood.hasTelepresence', { uuid: perspectiveUUID })
    }

    async onlineAgents(perspectiveUUID: string): Promise<OnlineAgent[]> {
        const agents = await this.#apiClient.call('neighbourhood.onlineAgents', { uuid: perspectiveUUID })
        return agents.map(({ did, status }) => ({ did, status: PerspectiveExpression.fromWire(status) }))
    }

    /** The caller's own online status, as it last set it on this executor, or `null`. */
    async ownOnlineStatus(perspectiveUUID: string): Promise<PerspectiveExpression | null> {
        const status = await this.#apiClient.call('neighbourhood.ownOnlineStatus', { uuid: perspectiveUUID })
        return status ? PerspectiveExpression.fromWire(status) : null
    }

    async setOnlineStatus(perspectiveUUID: string, status: Perspective): Promise<boolean> {
        return this.#apiClient.call('neighbourhood.setOnlineStatus', { uuid: perspectiveUUID, status: Perspective.toWire(status) })
    }

    async setOnlineStatusU(perspectiveUUID: string, status: PerspectiveUnsignedInput): Promise<boolean> {
        return this.#apiClient.call('neighbourhood.setOnlineStatus', { uuid: perspectiveUUID, status, signed: false })
    }

    async sendSignal(perspectiveUUID: string, remoteAgentDid: string, payload: Perspective): Promise<boolean> {
        return this.#apiClient.call('neighbourhood.sendSignal', {
            uuid: perspectiveUUID, remoteAgentDid, payload: Perspective.toWire(payload)
        })
    }

    async sendSignalU(perspectiveUUID: string, remoteAgentDid: string, payload: PerspectiveUnsignedInput): Promise<boolean> {
        return this.#apiClient.call('neighbourhood.sendSignal', {
            uuid: perspectiveUUID, remoteAgentDid, payload, signed: false
        })
    }

    async sendBroadcast(perspectiveUUID: string, payload: Perspective, loopback: boolean = false): Promise<boolean> {
        return this.#apiClient.call('neighbourhood.sendBroadcast', {
            uuid: perspectiveUUID, payload: Perspective.toWire(payload), loopback
        })
    }

    async sendBroadcastU(perspectiveUUID: string, payload: PerspectiveUnsignedInput, loopback: boolean = false, options?: { signal?: AbortSignal }): Promise<boolean> {
        return this.#apiClient.call('neighbourhood.sendBroadcast', {
            uuid: perspectiveUUID, payload, loopback, signed: false
        }, options)
    }

    dispatchSignal(perspectiveUUID: string, signal: PerspectiveExpression) {
        const handlers = this.#signalHandlers.get(perspectiveUUID)
        if (handlers) {
            for (const handler of handlers) {
                try {
                    handler(signal)
                } catch(e) {
                    console.error("Error in signal handler:", e)
                }
            }
        }
    }

    subscribeToSignals(perspectiveUUID: string): void {
        const unsub = this.#apiClient.on(
            'signal',
            (event) => this.dispatchSignal(perspectiveUUID, PerspectiveExpression.fromWire(event.signal)),
            { perspective: perspectiveUUID },
        )
        this.#signalUnsubscribers.set(perspectiveUUID, unsub)
    }

    /**
     * Call `handler` with every signal of the neighbourhood. The executor
     * applies the subscription before any call this client sends next; a
     * signal another agent sent earlier may be missed.
     */
    addSignalHandler(perspectiveUUID: string, handler: TelepresenceSignalCallback): void {
        let handlersForPerspective = this.#signalHandlers.get(perspectiveUUID)
        if (!handlersForPerspective) {
            handlersForPerspective = []
            this.#signalHandlers.set(perspectiveUUID, handlersForPerspective)
            handlersForPerspective.push(handler)
            this.subscribeToSignals(perspectiveUUID)
        } else {
            handlersForPerspective.push(handler)
        }
    }

    removeSignalHandler(perspectiveUUID: string, handler: TelepresenceSignalCallback): void {
        const handlersForPerspective = this.#signalHandlers.get(perspectiveUUID)
        if (handlersForPerspective) {
            const index = handlersForPerspective.indexOf(handler)
            if (index > -1) {
                handlersForPerspective.splice(index, 1)
            }
            if (handlersForPerspective.length === 0) {
                this.#signalHandlers.delete(perspectiveUUID)
                const unsub = this.#signalUnsubscribers.get(perspectiveUUID)
                if (unsub) {
                    unsub()
                    this.#signalUnsubscribers.delete(perspectiveUUID)
                }
            }
        }
    }

    // ── SFU (Selective Forwarding Unit) ─────────────────────────────────
    //
    // These wrap the `sfu.*` WS RPC handlers in
    // `rust-executor/src/api/sfu_ws.rs`.  The transport is the same
    // shared `ApiClient`; the only twist is that `callJoin` returns a
    // structured `CallSessionInfo` (SDP answer + optional cascade
    // redirect + stream mapping).

    async sfuStartRoom(neighbourhoodUrl: string, roomName: string): Promise<SfuRoomInfo> {
        return this.#apiClient.call("sfu.startRoom", { neighbourhoodUrl, roomName })
    }

    async sfuStopRoom(neighbourhoodUrl: string, roomName: string): Promise<boolean> {
        return this.#apiClient.call("sfu.stopRoom", { neighbourhoodUrl, roomName })
    }

    async sfuListRooms(): Promise<SfuRoomInfo[]> {
        return this.#apiClient.call("sfu.listRooms", {})
    }

    /**
     * Join a call from `deviceId`. The executor replaces this agent's session
     * from the same device (another tab) and keeps those from other devices.
     * The result's `participantId` names the session in every later call.
     * `sessionKey` is the caller's random key for the session: a rebuild
     * sends it again; a key a later join from this device replaced is
     * refused with `RpcError` status 409, and that session must stop.
     */
    async sfuCallJoin(
        neighbourhoodUrl: string,
        roomName: string,
        sdpOffer: string,
        deviceId: string,
        sessionKey: string,
    ): Promise<CallSessionInfo> {
        return this.#apiClient.call("sfu.callJoin", {
            neighbourhoodUrl,
            roomName,
            sdpOffer,
            deviceId,
            sessionKey,
        })
    }

    /** Leave the session `participantId`; `false` when it is not this agent's or is gone already. */
    async sfuCallLeave(neighbourhoodUrl: string, roomName: string, participantId: string): Promise<boolean> {
        return this.#apiClient.call("sfu.callLeave", { neighbourhoodUrl, roomName, participantId })
    }

    async sfuCallSetQualityPreference(
        neighbourhoodUrl: string,
        roomName: string,
        participantId: string,
        preference: SfuQualityPreference,
    ): Promise<boolean> {
        return this.#apiClient.call("sfu.callSetQualityPreference", {
            neighbourhoodUrl,
            roomName,
            participantId,
            preference,
        })
    }

    /** Answer a server offer. `offerId` is the id the
     *  `sfu-call-renegotiation-offer` carried; the executor applies the
     *  answer to that offer and replies whether it took it: `{ accepted:
     *  true }` (also for a repeat of an answer already accepted), or
     *  `{ accepted: false, reason }` (`stale`, `no-pending`,
     *  `unknown-session`). A refusal is this value, not an RPC error.
     *  Sent urgent: a socket that took it and went silent must be found
     *  inside the offer's window, not after it. */
    async sfuCallAnswerServerOffer(
        neighbourhoodUrl: string,
        roomName: string,
        participantId: string,
        offerId: string,
        sdpAnswer: string,
    ): Promise<SfuAnswerResult> {
        return this.#apiClient.call("sfu.callAnswerServerOffer", {
            neighbourhoodUrl,
            roomName,
            participantId,
            offerId,
            sdpAnswer,
        }, { urgent: true })
    }

    /** Ask the SFU to restart ICE on the session `participantId` (this
     *  agent's, as its join returned it; any other is refused). The offer
     *  arrives as an `sfu-call-renegotiation-offer` event for that session;
     *  answer it with {@link sfuCallAnswerServerOffer}. Sent urgent: a
     *  dead socket holding it must be found inside the restart window. */
    async sfuCallRestartIce(neighbourhoodUrl: string, roomName: string, participantId: string): Promise<boolean> {
        return this.#apiClient.call("sfu.callRestartIce", { neighbourhoodUrl, roomName, participantId }, { urgent: true })
    }

    /** Fires after a network change, once the client's socket is back on
     *  the new network. See {@link ApiClient.onNetworkChange}. */
    onNetworkChange(callback: () => void): () => void {
        return this.#apiClient.onNetworkChange(callback)
    }

    /** Ask the SFU for the session `participantId`'s state, after this
     *  client's socket came back: `{ listed: false }` when the room or the
     *  session is gone, `{ listed: true, offer?, roster? }` with the pending
     *  offer and the room's sessions when it is listed. A session of another
     *  agent is 403; an event loop that does not answer is 408. Sent
     *  urgent: the reply must land inside the restart window it shares
     *  with the resends it follows. */
    async sfuCallResume(neighbourhoodUrl: string, roomName: string, participantId: string): Promise<SfuResumeResult> {
        return this.#apiClient.call("sfu.callResume", { neighbourhoodUrl, roomName, participantId }, { urgent: true })
    }

    /** Fires after the client's socket opened again after a drop. See {@link ApiClient.onReconnect}. */
    onReconnect(callback: () => void): () => void {
        return this.#apiClient.onReconnect(callback)
    }

    async sfuGetConfig(neighbourhoodUrl: string): Promise<SfuConfig> {
        return this.#apiClient.call("sfu.getConfig", { neighbourhoodUrl })
    }

    async sfuSetConfig(neighbourhoodUrl: string, config: SfuConfig): Promise<boolean> {
        return this.#apiClient.call("sfu.setConfig", { neighbourhoodUrl, config })
    }

    async sfuPeerForNeighbourhood(neighbourhoodUrl: string): Promise<string | null> {
        return this.#apiClient.call("sfu.sfuPeerForNeighbourhood", { neighbourhoodUrl })
    }

    async sfuPeersForNeighbourhood(neighbourhoodUrl: string): Promise<string[]> {
        return this.#apiClient.call("sfu.sfuPeersForNeighbourhood", { neighbourhoodUrl })
    }

    // ── Trickle ICE ───────────────────────────────────────────────────

    /**
     * Add a remote ICE candidate to an existing SFU call.  Enables
     * trickle ICE: the client sends its SDP offer immediately after
     * `setLocalDescription` and then calls this method for each
     * candidate as it arrives, rather than waiting for gathering to
     * complete (which can take up to 8 seconds on restrictive
     * networks).
     */
    async sfuAddIceCandidate(
        neighbourhoodUrl: string,
        roomName: string,
        participantId: string,
        candidate: string,
    ): Promise<boolean> {
        return this.#apiClient.call("sfu.addIceCandidate", {
            neighbourhoodUrl,
            roomName,
            participantId,
            candidate,
        })
    }

    // ── Data channel relay ────────────────────────────────────────────

    /**
     * Send data through the SFU to all other participants in the room.
     * The server relays it to their matching data channel and
     * publishes it as an `sfu-data` event.
     */
    async sfuSendData(
        neighbourhoodUrl: string,
        roomName: string,
        participantId: string,
        channelLabel: string,
        data: string,
        binary: boolean = false,
    ): Promise<boolean> {
        return this.#apiClient.call("sfu.sendData", {
            neighbourhoodUrl,
            roomName,
            participantId,
            channelLabel,
            data,
            binary,
        })
    }

    /**
     * Subscribe to SFU data channel messages.  Returns an unsubscribe
     * function.  Messages arrive for every participant in the room;
     * filter by `senderDid` or `senderParticipantId` if needed. One sent by
     * a session of this agent arrives here when the agent is in the call on
     * another device too: it carries the sending session's participant id.
     */
    subscribeSfuDataChannel(
        callback: (message: SfuDataMessage) => void,
    ): () => void {
        // A fresh handler per call: `on` merges a repeated handler, and
        // each subscription must own its unsubscribe.
        return this.#apiClient.on("sfu-data", (message) => callback(message))
    }

    /** Subscribe to the rosters of the call rooms this agent is in: who is in each, by session, whenever that changes. */
    subscribeSfuRoomRoster(
        callback: (roster: SfuRoomRoster) => void,
    ): () => void {
        return this.#apiClient.on("sfu-room-roster", (roster) => callback(roster))
    }

    /**
     * Subscribe to the executor's notice that a session of this agent was
     * replaced: a later join from the same device took its call over. The
     * notice names the replaced session's participant id; the session that
     * holds it stops and does not rejoin.
     */
    subscribeSfuSessionReplaced(
        callback: (event: SfuSessionReplaced) => void,
    ): () => void {
        return this.#apiClient.on("sfu-session-replaced", (event) => callback(event))
    }

    /**
     * Subscribe to server-pushed SFU SDP renegotiation offers.  The
     * server publishes an `sfu-call-renegotiation-offer` event every
     * time the relay's outbound track set changes for `targetDid`.
     * Callers apply the offer to their `RTCPeerConnection`, generate an
     * answer, and post it via `sfuCallAnswerServerOffer`.
     *
     * The executor already sends each socket only its own DID's offers;
     * this subscription additionally filters on `targetDid` for safety.
     * An agent in the call on two devices gets the offers of both: each
     * names the session it is for (`participantId`).
     * Returns an unsubscribe function.
     */
    subscribeSfuCallRenegotiationOffer(
        targetDid: string,
        callback: (payload: SfuCallRenegotiationOffer) => void,
    ): () => void {
        return this.#apiClient.on("sfu-call-renegotiation-offer", (event) => {
            if (event.targetDid !== targetDid) return
            callback({
                targetDid: event.targetDid,
                participantId: event.participantId,
                offerId: event.offerId,
                neighbourhoodUrl: event.neighbourhoodUrl,
                roomName: event.roomName,
                sdpOffer: event.sdpOffer,
                trackMapping: event.trackMapping,
            })
        })
    }

    /**
     * Subscribe to cascade rebalance migration events for `targetDid`.
     * The server publishes an `sfu-migrate` event when the cascade
     * rebalancer decides a participant should move to a less-loaded
     * node.  Returns an unsubscribe function.
     */
    subscribeSfuMigrateEvent(
        targetDid: string,
        callback: (payload: SfuMigrateEvent) => void,
    ): () => void {
        return this.#apiClient.on("sfu-migrate", (event) => {
            if (event.targetDid !== targetDid) return
            callback({
                targetDid: event.targetDid,
                neighbourhoodUrl: event.neighbourhoodUrl,
                roomName: event.roomName,
                migrateToDid: event.migrateToDid,
            })
        })
    }

    // ── SFU topology ───────────────────────────────────────────────────

    /**
     * Whether every member of the neighbourhood is hosted on this
     * executor — the members its SFU can serve. A call's "auto" topology
     * uses the SFU only then: anyone else could not join the same room.
     *
     * @param perspectiveId  The neighbourhood's perspective handle UUID.
     */
    async sfuServesAllMembers(perspectiveId: string): Promise<boolean> {
        return this.#apiClient.call("sfu.servesAllMembers", { uuid: perspectiveId })
    }

    // ── SFU diagnostic / test-harness endpoints ────────────────────────

    /**
     * Read-only: how many SFU↔SFU pipe transports are fully established,
     * plus the list of pipes.  Useful for diagnostics and wind-tunnel
     * assertions.
     */
    async sfuCascadeStatus(): Promise<SfuCascadeStatus> {
        return this.#apiClient.call("sfu.cascadeStatus", {})
    }

    /**
     * Read-only: per-participant quality preferences the SFU event loop
     * currently holds.  Returns `[{participantId, preference}, ...]`.
     */
    async sfuQualityPreferences(): Promise<SfuParticipantQualityPreference[]> {
        return this.#apiClient.call("sfu.qualityPreferences", {})
    }

    /**
     * Register a DID as a neighbourhood member on this executor.
     * In production the neighbourhood join flow handles this
     * automatically; this RPC exists for test harnesses and bridge
     * deployments.
     */
    async sfuEnsureMembership(
        neighbourhoodUrl: string,
        did: string,
    ): Promise<boolean> {
        return this.#apiClient.call("sfu.ensureMembership", {
            neighbourhoodUrl,
            did,
        })
    }
}
