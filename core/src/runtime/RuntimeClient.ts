import {ApiClient, CallOptions } from '../apiClient'
import { Perspective, PerspectiveExpression } from "../perspectives/Perspective"
import { RuntimeInfo, SentMessage, NotificationInput, NotificationUpdate, Notification, ImportResult, UserStatistics } from "./RuntimeTypes"
import type { HostRate, LogFilter, PayoutConfig, PayoutLogEntry, PayoutLogParams, PayoutStatus, SetPayoutConfigParams, LogTail, RuntimeConfig, RuntimeImportPerspectiveResult, SetConfigResult, UnytJoinResult, UnytPowChallenge, UnytPowStatus, UnytStatus, UnytVersionInfo } from "../generated/api"
import { LanguageMeta } from "../language/LanguageMeta"
import type { JsonValue } from "../generated/api/serde_json/JsonValue"
import type { SfuStatus } from "../generated/api/SfuStatus"
import type { Live } from "../mirror/Mirror"
import { sfuStatusEntry } from "./sfuStatus"

export class RuntimeClient {
    #apiClient: ApiClient

    constructor(baseUrl: string, token?: string, sharedApiClient?: ApiClient) {
        this.#apiClient = sharedApiClient || new ApiClient(baseUrl, token)
    }

    async info(): Promise<RuntimeInfo> {
        return this.#apiClient.call('runtime.info', {})
    }

    /**
     * Whether this executor can relay media to remote participants: `public`, behind NAT
     * (`nat`) or `unknown`. Fixed for an executor process, so one value is kept per client
     * and read again after a reconnect; an answer sent before a reconnect is not kept, and
     * the reader gets the value read after it. A failure (the SFU is not running yet) is not kept: the next read asks again.
     */
    sfuStatus(): Live<SfuStatus> {
        return sfuStatusEntry(this.#apiClient)
    }

    async tlsDomain(): Promise<string | null> {
        return this.#apiClient.call('runtime.tlsDomain', {})
    }

    /** Stops the executor (exit 0). Only the operator on the executor's machine. */
    async quit(): Promise<Boolean> {
        return this.#apiClient.call('runtime.quit', {})
    }

    /** Answers, then the executor exits 75 and its supervisor starts it again. */
    async restart(): Promise<boolean> {
        return this.#apiClient.call('runtime.restart', {})
    }

    /** The newest lines (at most 2000) of the executor's log files (`--log-dir`). */
    async logTail(lines: number): Promise<LogTail> {
        return this.#apiClient.call('runtime.logTail', { lines })
    }

    /**
     * Logs `filter` (directives like `ws_rpc=debug,sfu=debug`) over the executor's startup
     * filter for `ttlSeconds` (default 1800, at most 14400), then the startup filter is back by
     * itself. A directive name matches whole module path segments of a log target; targets it
     * does not name keep their level. An empty filter reverts at once. Only the operator.
     */
    async setLogFilter(filter: string, ttlSeconds?: number): Promise<LogFilter> {
        return this.#apiClient.call('runtime.setLogFilter', ttlSeconds === undefined ? { filter } : { filter, ttlSeconds })
    }

    /** The executor's startup log filter, the override in force and when it reverts. Only the operator. */
    async logFilter(): Promise<LogFilter> {
        return this.#apiClient.call('runtime.logFilter', {})
    }

    /** The executor's config file: its values, every key with its class, and whether a write waits for a restart. */
    async config(): Promise<RuntimeConfig> {
        return this.#apiClient.call('runtime.config', {})
    }

    /**
     * Writes keys to the executor's config file (`--config`); they take effect at the next
     * start. A `machine` key from a caller off the executor's machine is refused `local-only`.
     */
    async setConfig(set?: Record<string, unknown>, unset?: string[]): Promise<SetConfigResult> {
        return this.#apiClient.call('runtime.setConfig', { set, unset })
    }

    async openLink(url: string): Promise<Boolean> {
        return this.#apiClient.call('runtime.openLink', { url })
    }

    async addTrustedAgents(agents: string[]): Promise<string[]> {
        return this.#apiClient.call('agent.addTrustedAgents', { agents })
    }

    async deleteTrustedAgents(agents: string[]): Promise<string[]> {
        return this.#apiClient.call('agent.deleteTrustedAgents', { agents })
    }

    async getTrustedAgents(): Promise<string[]> {
        return this.#apiClient.call('agent.getTrustedAgents', {})
    }

    async addKnownLinkLanguageTemplates(addresses: string[]): Promise<string[]> {
        return this.#apiClient.call('runtime.addLinkLanguageTemplates', { addresses })
    }

    async removeKnownLinkLanguageTemplates(addresses: string[]): Promise<string[]> {
        return this.#apiClient.call('runtime.removeLinkLanguageTemplates', { addresses })
    }

    /** Every link-language template the executor knows, with its meta (name, description,
     *  `possibleTemplateParams`). A template whose meta cannot be read is left out. */
    async knownLinkLanguageTemplates(): Promise<LanguageMeta[]> {
        return this.#apiClient.call('runtime.linkLanguageTemplates', {})
    }

    async addFriends(dids: string[]): Promise<string[]> {
        return this.#apiClient.call('runtime.addFriends', { dids })
    }

    async removeFriends(dids: string[]): Promise<string[]> {
        return this.#apiClient.call('runtime.removeFriends', { dids })
    }

    async friends(): Promise<string[]> {
        return this.#apiClient.call('runtime.friends', {})
    }

    async hcAgentInfos(): Promise<string[]> {
        return this.#apiClient.call('runtime.hcAgentInfos', {})
    }

    async getNetworkMetrics(): Promise<string> {
        return this.#apiClient.call('runtime.networkMetrics', {})
    }

    async restartHolochain(options?: CallOptions): Promise<boolean> {
        return this.#apiClient.call('runtime.restartHolochain', {}, options)
    }

    async hcAddAgentInfos(agentInfos: string[]): Promise<boolean> {
        return this.#apiClient.call('runtime.addHcAgentInfos', { agentInfos })
    }

    async verifyStringSignedByDid(did: string, didSigningKeyId: string, data: string, signedData: string): Promise<boolean> {
        // The executor resolves the key from the DID document; `didSigningKeyId` goes unused.
        return this.#apiClient.call('runtime.verifySignature', { did, data, signedData })
    }

    async setStatus(perspective: Perspective): Promise<boolean> {
        return this.#apiClient.call('runtime.setStatus', { status: Perspective.toWire(perspective) })
    }

    async friendStatus(did: string): Promise<PerspectiveExpression> {
        const status = await this.#apiClient.call('runtime.friendStatus', { did })
        return status ? PerspectiveExpression.fromWire(status) : null
    }

    async friendSendMessage(did: string, message: Perspective): Promise<boolean> {
        return this.#apiClient.call('runtime.sendFriendMessage', { did, message: Perspective.toWire(message) })
    }

    async messageInbox(): Promise<PerspectiveExpression[]> {
        return (await this.#apiClient.call('runtime.inbox', {})).map(PerspectiveExpression.fromWire)
    }

    async messageOutbox(): Promise<SentMessage[]> {
        const sent = await this.#apiClient.call('runtime.outbox', {})
        return sent.map(({ recipient, message }) => ({ recipient, message: PerspectiveExpression.fromWire(message) }))
    }

    async requestInstallNotification(notification: NotificationInput) {
        return this.#apiClient.call('runtime.createNotification', { ...notification })
    }

    async grantNotification(id: string): Promise<boolean> {
        return this.#apiClient.call('runtime.grantNotification', { id, granted: true })
    }

    async exportDb(filePath: string): Promise<boolean> {
        return this.#apiClient.call('runtime.exportData', { type: "db", filePath })
    }

    async importDb(filePath: string): Promise<ImportResult> {
        const result = await this.#apiClient.call('runtime.importData', { type: "db", filePath })
        if ('imported' in result) throw new Error('runtime.importData answered a perspective import for type "db"')
        return result
    }

    async notifications(): Promise<Notification[]> {
        return this.#apiClient.call('runtime.notifications', {})
    }

    async updateNotification(id: string, notification: NotificationUpdate): Promise<boolean> {
        return this.#apiClient.call('runtime.updateNotification', { ...notification, id })
    }

    async removeNotification(id: string): Promise<boolean> {
        return this.#apiClient.call('runtime.deleteNotification', { id })
    }

    async exportPerspective(uuid: string, filePath: string): Promise<boolean> {
        return this.#apiClient.call('runtime.exportData', { type: "perspective", perspectiveUuid: uuid, filePath })
    }

    /** Bulk-loads a `runtime.exportData {type:"perspective"}` file into the
     * perspective's store. The import adds links that are new to the
     * perspective in one commit and publishes nothing to the link
     * language — in a neighbourhood perspective the imported Shared links
     * may sync to peers later, as links written while offline would. The
     * whole file is refused (nothing committed) when a link's reifier
     * already stands in the store, a reifier appears twice in the file,
     * or a valid tombstone in the file ends a stored or in-file link.
     *
     * `owner` is the agent whose `local` links the file holds: the agent
     * that exported it. The file does not name it, so a file with a
     * `local` link and no `owner` is refused, as is an `owner` that is not
     * an agent of this executor.
     */
    async importPerspective(uuid: string, filePath: string, owner?: string): Promise<RuntimeImportPerspectiveResult> {
        const result = await this.#apiClient.call('runtime.importData', { type: "perspective", perspectiveUuid: uuid, filePath, owner })
        if ('imported' in result) return result
        throw new Error('runtime.importData answered a db import for type "perspective"')
    }

    async multiUserEnabled(): Promise<boolean> {
        return this.#apiClient.call('user.multiUserEnabled', {})
    }

    async setMultiUserEnabled(enabled: boolean): Promise<boolean> {
        return this.#apiClient.call('user.setMultiUserEnabled', { enabled })
    }

    async freeHostingEnabled(): Promise<boolean> {
        return this.#apiClient.call('runtime.freeHostingEnabled', {})
    }

    async setFreeHostingEnabled(enabled: boolean): Promise<boolean> {
        return this.#apiClient.call('runtime.setFreeHostingEnabled', { enabled })
    }

    async listUsers(): Promise<UserStatistics[]> {
        return this.#apiClient.call('user.list', {})
    }

    async userWalletAddress(did: string): Promise<string | null> {
        return this.#apiClient.call('user.wallet', { did })
    }

    // ---- Unyt / HoloFuel (HF) methods ----

    async unytAgentKey(): Promise<string> {
        return this.#apiClient.call('runtime.unytAgentKey', {})
    }

    async unytHotAgentPubkey(): Promise<string> {
        return this.#apiClient.call('runtime.unytHotAgentPubkey', {})
    }

    async unytWalletBalance(): Promise<JsonValue> {
        return this.#apiClient.call('runtime.unytWalletBalance', {})
    }

    async unytWalletHistory(page?: number, perPage?: number): Promise<JsonValue> {
        return this.#apiClient.call('runtime.unytWalletHistory', { page, perPage })
    }

    /** Installed and bundled DNA versions, and why the last install failed (`installError`). */
    async unytVersionInfo(): Promise<UnytVersionInfo> {
        return this.#apiClient.call('runtime.unytVersionInfo', {})
    }

    /** Stores the membrane proof (base64); the executor then installs the Unyt DNA in the
     *  background. Poll {@link unytVersionInfo} for the outcome. */
    async setUnytMembraneProof(proof: string): Promise<boolean> {
        return this.#apiClient.call('runtime.setUnytMembraneProof', { proof })
    }

    /** Hands the hosting index's `request-membrane-proof` answer to the executor. It checks the
     *  proof (trusted signer, signature, our agent key, the DNA hash), stores config and proof as
     *  one value and installs the Unyt DNA in the background. Poll {@link unytStatus}.
     *  `replace: true` removes an installed cell of another or an unknown DNA (its local source
     *  chain is lost); without it such a join is refused with 409. */
    async unytJoin(provision: Record<string, unknown>, replace?: boolean): Promise<UnytJoinResult> {
        return this.#apiClient.call('runtime.unytJoin', replace === undefined ? { provision } : { provision, replace })
    }

    /** Network seed, DNA hash, peers and own ledger of the Unyt alliance cell. */
    async unytStatus(): Promise<UnytStatus> {
        return this.#apiClient.call('runtime.unytStatus', {})
    }

    async unytReinstallDna(): Promise<boolean> {
        return this.#apiClient.call('runtime.unytReinstallDna', {})
    }

    /** Automatic HoloFuel payout to the host owner's Unyt address (`hostingAutoPayout`
     *  in `info().features`). */
    async hostingPayoutConfig(): Promise<PayoutConfig> {
        return this.#apiClient.call('hosting.payoutConfig', {})
    }

    /** Omitted fields keep their value. A new address pauses automatic payouts until one
     *  `hostingPayoutNow()` succeeds. Needs the admin credential. */
    async hostingSetPayoutConfig(params: SetPayoutConfigParams): Promise<PayoutConfig> {
        return this.#apiClient.call('hosting.setPayoutConfig', params)
    }

    async hostingPayoutStatus(): Promise<PayoutStatus> {
        return this.#apiClient.call('hosting.payoutStatus', {})
    }

    /** Payout attempts, newest first. */
    async hostingPayoutLog(params: PayoutLogParams = {}): Promise<PayoutLogEntry[]> {
        return this.#apiClient.call('hosting.payoutLog', params)
    }

    /** Pays out now, ignoring the threshold and the cap. Needs the admin credential. */
    async hostingPayoutNow(): Promise<PayoutLogEntry> {
        return this.#apiClient.call('hosting.payoutNow', {})
    }

    /** Returns the proposal hash of the transfer. */
    async unytSendHot(recipient: string, amount: string): Promise<string> {
        return this.#apiClient.call('runtime.unytSendHot', { recipient, amount })
    }

    /** Sets up a private test network as its progenitor: the credit-limit rules, the global
     *  definition and the HF unit. Only the executor whose Unyt key is the DNA's
     *  `progenitor_pubkey` can do it. Answers `{ globalDefinition, units }`. */
    async unytInitializeNetwork(): Promise<JsonValue> {
        return this.#apiClient.call('runtime.unytInitializeNetwork', {})
    }

    /** The proposals other agents made to this wallet that still wait for a commitment. */
    async unytIncomingProposals(): Promise<JsonValue[]> {
        return this.#apiClient.call('runtime.unytIncomingProposals', {})
    }

    /** Commits this wallet to an incoming proposal (it pays once the proposer accepts).
     *  Moves funds: needs the admin credential. Returns the commitment hash. */
    async unytCommit(proposal: string): Promise<string> {
        return this.#apiClient.call('runtime.unytCommit', { proposal })
    }

    /** Starts solving the hosting index's proof of work `challenge` (as
     *  `POST /hosts/:id/pow-challenge` answered it) for this executor's Unyt agent
     *  key, on the executor's worker threads. Answers the run status; poll
     *  {@link unytPowStatus} until `state` leaves `running` and read
     *  `proof` from the solved status. Only the operator on the executor's
     *  machine, with the admin credential. */
    async unytPowStart(challenge: UnytPowChallenge): Promise<UnytPowStatus> {
        return this.#apiClient.call('runtime.unytPowStart', { challenge })
    }

    /** The status of the executor's pow run (`null` when none was started).
     *  `agentKey` names another key's run; without it the executor's stored
     *  Unyt key is used. Only the operator. */
    async unytPowStatus(agentKey?: string): Promise<UnytPowStatus | null> {
        return this.#apiClient.call('runtime.unytPowStatus', agentKey === undefined ? {} : { agentKey })
    }

    /** Stops the pow run for the executor's Unyt key (or `agentKey`'s) at every
     *  worker's next nonce and answers its status. Only the operator on the
     *  executor's machine, with the admin credential. */
    async unytPowCancel(agentKey?: string): Promise<UnytPowStatus> {
        return this.#apiClient.call('runtime.unytPowCancel', agentKey === undefined ? {} : { agentKey })
    }

    async setUserCredits(did: string, amount: number): Promise<boolean> {
        return this.#apiClient.call('user.credits', { did, amount })
    }

    async setUserFreeAccess(did: string, enabled: boolean): Promise<boolean> {
        return this.#apiClient.call('user.freeAccess', { did, enabled })
    }

    async setHostRates(rates: HostRate[]): Promise<boolean> {
        return this.#apiClient.call('runtime.setHostRates', { rates })
    }

    async hostRates(): Promise<HostRate[]> {
        return this.#apiClient.call('runtime.hostRates', {})
    }

}
