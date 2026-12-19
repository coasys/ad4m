import { AgentClient } from './agent/AgentClient'
import { LanguageClient } from './language/LanguageClient'
import { NeighbourhoodClient } from './neighbourhood/NeighbourhoodClient'
import { PerspectiveClient } from './perspectives/PerspectiveClient'
import { RuntimeClient } from './runtime/RuntimeClient'
import { ExpressionClient } from './expression/ExpressionClient'
import { AIClient } from './ai/AIClient'
import { IdentityClient } from './identity/IdentityClient'
import { HostingIndexClient } from './hosting/HostingIndexClient'
import { HostClient } from './host/HostClient'
import { DataClient } from './data/DataClient'
import { ApiClient, EventFilter, RpcError } from './apiClient'
import type { EventMap, EventName } from './generated/api/Events'
import { Ad4mModel } from './model/Ad4mModel'

/**
 * Client for the Ad4m interface wrapping WebSocket RPC calls
 * for convenient use in user facing code.
 * 
 * Aggregates the six sub-clients:
 * AgentClient, ExpressionClient, LanguageClient,
 * NeighbourhoodClient, PerspectiveClient and RuntimeClient
 * for the respective functionality.
 *
 * {@link Ad4mClient.on} receives executor events from the moment of registration.
 */
export class Ad4mClient {
    #baseUrl: string
    #token?: string
    #apiClient: ApiClient
    #agentClient: AgentClient
    #expressionClient: ExpressionClient
    #languageClient: LanguageClient
    #neighbourhoodClient: NeighbourhoodClient
    #perspectiveClient: PerspectiveClient
    #runtimeClient: RuntimeClient
    #aiClient: AIClient
    #identityClient: IdentityClient
    #hostingIndexClient: HostingIndexClient
    #hostClient: HostClient
    #dataClient: DataClient

    constructor(
        baseUrl: string,
        token?: string,
        options?: { webSocketImpl?: new (url: string) => WebSocket; fetchImpl?: typeof fetch }
    ) {
        this.#baseUrl = baseUrl
        this.#token = token
        this.#apiClient = new ApiClient(baseUrl, token, options?.webSocketImpl, options?.fetchImpl)
        this.#agentClient = new AgentClient(baseUrl, token, this.#apiClient)
        this.#expressionClient = new ExpressionClient(baseUrl, token, this.#apiClient)
        this.#languageClient = new LanguageClient(baseUrl, token, this.#apiClient)
        this.#neighbourhoodClient = new NeighbourhoodClient(baseUrl, token, this.#apiClient)
        this.#aiClient = new AIClient(baseUrl, token, this.#apiClient)
        this.#perspectiveClient = new PerspectiveClient(baseUrl, token, this.#apiClient)
        this.#perspectiveClient.setExpressionClient(this.#expressionClient)
        this.#perspectiveClient.setNeighbourhoodClient(this.#neighbourhoodClient)
        this.#perspectiveClient.setAIClient(this.#aiClient)
        this.#runtimeClient = new RuntimeClient(baseUrl, token, this.#apiClient)
        this.#identityClient = new IdentityClient(baseUrl, token, this.#apiClient)
        this.#hostingIndexClient = new HostingIndexClient(baseUrl, token, this.#apiClient)
        this.#hostClient = new HostClient(baseUrl, token, this.#apiClient)
        this.#dataClient = new DataClient(baseUrl, token, this.#apiClient)

        // Register with AD4M DevTools if the bridge is installed (e.g. browser extension)
        try {
            const dt = (globalThis as any).__AD4M_DEVTOOLS__;
            if (dt) {
                dt._client = this;
                dt._Ad4mModel = Ad4mModel;
            }
        } catch {}
    }

    get agent(): AgentClient {
        return this.#agentClient
    }

    get expression(): ExpressionClient {
        return this.#expressionClient
    }

    get languages(): LanguageClient {
        return this.#languageClient
    }

    get neighbourhood(): NeighbourhoodClient {
        return this.#neighbourhoodClient
    }

    get perspective(): PerspectiveClient {
        return this.#perspectiveClient
    }

    get runtime(): RuntimeClient {
        return this.#runtimeClient
    }

    get ai(): AIClient {
        return this.#aiClient
    }

    /** The executor's identity calls (`did:scid:coasys:1`). */
    get identity(): IdentityClient {
        return this.#identityClient
    }

    /** This executor as a host: tenants, sign-up policy, invites. */
    get host(): HostClient {
        return this.#hostClient
    }

    /** This executor's listing in the hosting index (operator only). */
    get hostingIndex(): HostingIndexClient {
        return this.#hostingIndexClient
    }

    /** A person's export and import of their own perspectives and links. */
    get data(): DataClient {
        return this.#dataClient
    }

    /**
     * Call `handler` with every `type` event, or only those about
     * `filter.perspective`. The payload is typed by the executor's event
     * table (`generated/api/Events.ts`). The watch goes out ahead of any call
     * this client sends after `on()`, so an event such a call causes reaches
     * the handler; an event another client causes may come before the
     * executor applied the watch. Returns a function that removes the
     * handler.
     */
    on<K extends EventName>(type: K, handler: (event: EventMap[K]) => void, filter?: EventFilter): () => void {
        return this.#apiClient.on(type, handler, filter)
    }

    /**
     * Call `callback` once when the executor refuses this client's token
     * (expired, revoked, or no session). Every call then fails with a 401
     * `RpcError` and the client stops reconnecting: log in again and build a
     * new client. Returns a function that removes the callback.
     */
    onAuthFailed(callback: (reason: string) => void): () => void {
        return this.#apiClient.onAuthFailed(callback)
    }

    /**
     * Call `callback` with the `RpcError` of every reply that refuses a call
     * for lack of compute credits — how a hosted executor answers metered
     * calls once the user's balance is gone. Returns a function that removes
     * the callback.
     */
    onInsufficientCredits(callback: (error: RpcError) => void): () => void {
        return this.#apiClient.onInsufficientCredits(callback)
    }

    /**
     * Reconnect now if the connection to the executor dropped and the client is
     * waiting out its backoff: for a host that knows the executor is back (it
     * restarted it, or the device woke). A no-op while connected or connecting.
     */
    reconnectNow(): void {
        this.#apiClient.reconnectNow()
    }

    /**
     * Use `token` from now on, for every call and the next connection: the
     * token `agent.renewSession` answers, so a socket that reconnects after the
     * old token expired still opens. A socket opened with a different token is
     * replaced — its session is that token's principal's — while calls in
     * flight on it finish there. The token must act as the same principal: the
     * client's mirror keeps values that outlive a socket (expressions, other
     * agents' profiles), so another principal needs a new client.
     */
    setToken(token: string): void {
        this.#token = token
        this.#apiClient.setToken(token)
    }

    /** Close all event connections. The client's mirror goes with the client. */
    close(): void {
        this.#apiClient.closeAll()
    }
}
