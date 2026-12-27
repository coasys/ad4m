import { DID } from "../DID";
import { OnlineAgent } from "../language/Language";
import { Perspective, PerspectiveExpression, PerspectiveUnsignedInput } from "../perspectives/Perspective";
import { NeighbourhoodClient } from "./NeighbourhoodClient";
import type { AdmissionOutcome, AdmissionRule } from "./AdmissionRule";
import type { Vrc } from "../generated/api/Vrc";
import type {
    SfuCascadeStatus,
    SfuConfig,
    SfuParticipantQualityPreference,
    SfuRoomInfo,
} from "./SfuTypes";
import { createSession, type Session, type SessionCreateOptions } from "./Session";
import { createTelepresenceChannel } from "./MeshManager";
import { defaultDeviceId } from "./SfuManager";
import type { ApiClient } from "../apiClient";
import { agentDid as readAgentDid } from "../agent/statusEntry";
import { sfuStatusEntry } from "../runtime/sfuStatus";

export class NeighbourhoodProxy {
    #client: NeighbourhoodClient
    #pID: string
    #apiClient: ApiClient
    #sessions: Session[] = []

    constructor(client: NeighbourhoodClient, pID: string, apiClient: ApiClient) {
        this.#client = client
        this.#pID = pID
        this.#apiClient = apiClient
    }

    // ── Telepresence ────────────────────────────────────────────────────
    //
    // Link-language ephemeral messaging: presence, signalling, broadcast.
    // Routes through the neighbourhood's link language.

    /** Sets who may join (the creator only). */
    async setAdmissionRule(rule: AdmissionRule): Promise<boolean> {
        return await this.#client.setAdmissionRule(this.#pID, rule)
    }

    /** The rule this executor holds, or `null` while none has arrived. */
    async admissionRule(): Promise<AdmissionRule | null> {
        return await this.#client.admissionRule(this.#pID)
    }

    /** Asks the members to count the caller in, with the caller's credentials. */
    async requestAdmission(vrcs: Vrc[] = []): Promise<AdmissionOutcome> {
        return await this.#client.requestAdmission(this.#pID, vrcs)
    }

    /** List DIDs of agents who have joined this neighbourhood. */
    async otherAgents(): Promise<DID[]> {
        return await this.#client.otherAgents(this.#pID)
    }

    /** Check whether the neighbourhood's link language supports telepresence. */
    async hasTelepresenceAdapter(): Promise<boolean> {
        return await this.#client.hasTelepresenceAdapter(this.#pID)
    }

    /** List agents currently online in this neighbourhood. */
    async onlineAgents(): Promise<OnlineAgent[]> {
        return await this.#client.onlineAgents(this.#pID)
    }

    /** This agent's own online status, as it last set it on this executor, or `null`. */
    async ownOnlineStatus(): Promise<PerspectiveExpression | null> {
        return await this.#client.ownOnlineStatus(this.#pID)
    }

    /** Set this agent's online status with a signed perspective payload. */
    async setOnlineStatus(status: Perspective): Promise<boolean> {
        return await this.#client.setOnlineStatus(this.#pID, status)
    }

    /** Set this agent's online status with an unsigned perspective payload. */
    async setOnlineStatusU(status: PerspectiveUnsignedInput): Promise<boolean> {
        return await this.#client.setOnlineStatusU(this.#pID, status)
    }

    /** Send a signed signal to a specific remote agent via the link language. */
    async sendSignal(remoteAgentDid: string, payload: Perspective): Promise<boolean> {
        return await this.#client.sendSignal(this.#pID, remoteAgentDid, payload)
    }

    /** Send an unsigned signal to a specific remote agent via the link language. */
    async sendSignalU(remoteAgentDid: string, payload: PerspectiveUnsignedInput): Promise<boolean> {
        return await this.#client.sendSignalU(this.#pID, remoteAgentDid, payload)
    }

    /**
     * Broadcast a signed signal to all agents in the neighbourhood. The
     * sender's own agent gets it too (its other clients hear it), so a handler
     * that must not act on its own messages drops them by author or device;
     * `loopback` adds a second copy for the sender's executor.
     */
    async sendBroadcast(payload: Perspective, loopback: boolean = false): Promise<boolean> {
        return await this.#client.sendBroadcast(this.#pID, payload, loopback)
    }

    /**
     * Broadcast an unsigned signal to all agents in the neighbourhood; delivered as {@link sendBroadcast}.
     * Aborting `options.signal` rejects the call; a send still waiting for the
     * socket to the executor is then not sent.
     */
    async sendBroadcastU(payload: PerspectiveUnsignedInput, loopback: boolean = false, options?: { signal?: AbortSignal }): Promise<boolean> {
        return await this.#client.sendBroadcastU(this.#pID, payload, loopback, options)
    }

    /** Register a handler for incoming telepresence signals. */
    addSignalHandler(handler: (payload: PerspectiveExpression) => void): void {
        this.#client.addSignalHandler(this.#pID, handler)
    }

    /** Remove a previously registered signal handler. */
    removeSignalHandler(handler: (payload: PerspectiveExpression) => void) {
        this.#client.removeSignalHandler(this.#pID, handler)
    }

    // ── Sessions ────────────────────────────────────────────────────────
    //
    // WebRTC media sessions wrapping mesh and SFU topologies.
    // The session surface handles topology resolution, SDP negotiation,
    // cascade redirects, and failover internally.

    /** Active sessions in this neighbourhood. Destroyed sessions remove themselves. */
    get sessions(): ReadonlyArray<Session> {
        return this.#sessions
    }

    /**
     * Create a WebRTC media session.  Call `session.join(localStream)` to connect.
     *
     * Reads the caller's DID (`client.agent.status()`) and the local executor's SFU status
     * (`client.runtime.sfuStatus()`) together; the client keeps both, so a later session
     * reads them locally. With `topology: "auto"`, a session uses the SFU only when it
     * is public and hosts every member of the neighbourhood.
     */
    async createSession(roomName: string, options?: SessionCreateOptions): Promise<Session> {
        const [agentDid, sfuStatus] = await Promise.all([
            readAgentDid(this.#apiClient),
            // Non-fatal: a session works without the SFU status.
            sfuStatusEntry(this.#apiClient).then(undefined, (): undefined => undefined),
        ])
        if (!agentDid) {
            throw new Error("Cannot create a call session: the executor reports no agent DID")
        }
        const proxy = this
        const deviceId = options?.deviceId || defaultDeviceId()
        const session = createSession({
            api: this.#client,
            roomId: roomName,
            agentDid,
            neighbourhoodUrl: options?.neighbourhoodUrl ?? "",
            topology: options?.topology ?? "auto",
            sfuConfig: options?.sfuConfig,
            deviceId,
            localSfuStatus: sfuStatus,
            sfuServesAllMembers: () => proxy.#client.sfuServesAllMembers(proxy.#pID),
            // Mesh needs a signalling channel and presence callbacks.
            // SFU ignores these — they remain unused when the resolved
            // topology selects the SFU path.
            channel: createTelepresenceChannel(proxy, agentDid, deviceId),
            ownOnlineStatus: () => proxy.ownOnlineStatus(),
            setOnlineStatus: (status) => proxy.setOnlineStatusU(status),
            onlineAgents: () => proxy.onlineAgents(),
        })
        this.#sessions.push(session)
        session.on("state-changed", (state: string) => {
            if (state === "closed") {
                const idx = this.#sessions.indexOf(session)
                if (idx !== -1) this.#sessions.splice(idx, 1)
            }
        })
        return session
    }

    // ── SFU (Selective Forwarding Unit) ─────────────────────────────────
    //
    // Thin pass-through to `NeighbourhoodClient.sfu*`.  Each method takes
    // the neighbourhood URL explicitly — the proxy is per-perspective,
    // not per-neighbourhood, and the URL is owned by the consumer (Flux's
    // call context, the WE UI, etc).

    async sfuConfig(neighbourhoodUrl: string): Promise<SfuConfig> {
        return await this.#client.sfuGetConfig(neighbourhoodUrl)
    }

    async setSfuConfig(neighbourhoodUrl: string, config: SfuConfig): Promise<boolean> {
        return await this.#client.sfuSetConfig(neighbourhoodUrl, config)
    }

    async sfuPeer(neighbourhoodUrl: string): Promise<string | null> {
        return await this.#client.sfuPeerForNeighbourhood(neighbourhoodUrl)
    }

    async sfuPeers(neighbourhoodUrl: string): Promise<string[]> {
        return await this.#client.sfuPeersForNeighbourhood(neighbourhoodUrl)
    }

    async sfuStartRoom(neighbourhoodUrl: string, roomName: string): Promise<SfuRoomInfo> {
        return await this.#client.sfuStartRoom(neighbourhoodUrl, roomName)
    }

    async sfuStopRoom(neighbourhoodUrl: string, roomName: string): Promise<boolean> {
        return await this.#client.sfuStopRoom(neighbourhoodUrl, roomName)
    }

    async sfuListRooms(): Promise<SfuRoomInfo[]> {
        return await this.#client.sfuListRooms()
    }

    // ── SFU diagnostic / test-harness ──────────────────────────────────

    async sfuCascadeStatus(): Promise<SfuCascadeStatus> {
        return await this.#client.sfuCascadeStatus()
    }

    async sfuQualityPreferences(): Promise<SfuParticipantQualityPreference[]> {
        return await this.#client.sfuQualityPreferences()
    }

    async sfuEnsureMembership(
        neighbourhoodUrl: string,
        did: string,
    ): Promise<boolean> {
        return await this.#client.sfuEnsureMembership(neighbourhoodUrl, did)
    }
}
