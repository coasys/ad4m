import {ApiClient, CallOptions, RpcError } from '../apiClient';
import { PerspectiveInput } from "../perspectives/Perspective";
import {
  Agent,
  Apps,
  AuthInfoInput,
  EntanglementProof,
  EntanglementProofInput,
  UserCreationResult,
} from "./Agent";
import { HostingUserInfo, PaymentRequestResult, ComputeLogEntry } from "../runtime/RuntimeTypes";
import { AgentStatus } from "./AgentStatus";
import { agentStatusEntry } from "./statusEntry";
import type { Live } from "../mirror/Mirror";
import type { Entry } from "../mirror/Entry";
import { AGENT_KIND } from "./AgentKind";
import { LinkMutations, LinkExpression, LinkInput, linkEqual } from "../links/Links";
import { VerificationRequestResult } from "../runtime/RuntimeTypes";
import type { KeyedCache, StoredEntry } from "../cache/KeyedCache";
import type { PersistentCache } from "../cache/PersistentCache";
import type { Agent as AgentData } from "../generated/api/Agent";
import type { HostingUserInfo as HostingUserInfoData } from "../generated/api/HostingUserInfo";
import type { AgentSignature } from "../generated/api/AgentSignature";
import type { AgentWithIdentity } from "../generated/api/AgentWithIdentity";
import type { AuthInfoInput as AuthInfoWire } from "../generated/api/AuthInfoInput";
import type { EndedSessions } from "../generated/api/EndedSessions";
import type { KeySessionResult } from "../generated/api/KeySessionResult";
import type { RenewedSession } from "../generated/api/RenewedSession";
import type { WebLoginCode } from "../generated/api/WebLoginCode";
import type { SessionChallenge } from "../generated/api/SessionChallenge";
import type { SessionInfo } from "../generated/api/SessionInfo";
import type { SignedKeyStatement } from "../generated/api/SignedKeyStatement";
import type { UnsignedKeyStatement } from "../generated/api/UnsignedKeyStatement";

function toAgent(data: AgentData | AgentWithIdentity | null): Agent | null {
  return data ? Agent.fromWire(data) : null;
}

/**
 * A store of agents whose reads return `Agent` instances: IndexedDB keeps what structured clone
 * leaves, plain objects, so the perspective's and links' methods are rebuilt on every read.
 */
function asAgentStore(store: PersistentCache<StoredEntry<Agent>>): PersistentCache<StoredEntry<Agent>> {
  return {
    get: async (key) => {
      const entry = await store.get(key);
      return entry?.value ? { ...entry, value: Agent.fromWire(entry.value as unknown as AgentData) } : entry;
    },
    put: (key, value) => store.put(key, value),
    delete: (key) => store.delete(key),
    clear: (prefix) => store.clear(prefix),
  };
}

/**
 * Replaces the own agent an entry holds. `agent.get` gives the identity the device key speaks
 * for; a profile update or an `agent-updated` event carries none, so only a fresh held agent can
 * say it. When the entry is not fresh (a revocation or a loss made it stale, nothing was read yet)
 * the identity is not known: the entry is invalidated and the next read asks.
 */
function pushAgent(entry: Entry<Agent>, agent: Agent): void {
  if (agent.identity === undefined) {
    const { state, value } = entry.getSnapshot();
    if (state !== 'fresh' || !value) return entry.invalidate();
    // Only a known identity: the agent is the caller's result too, which gains no empty key.
    if (value.identity !== undefined) agent.identity = value.identity;
  }
  entry.push(agent);
}

/** Most DIDs the executor takes in one `agent.byDIDs` call. */
const MAX_DIDS_PER_CALL = 200;

export class AgentClient {
  #apiClient: ApiClient;
  #me?: Entry<Agent>;
  #status?: Entry<AgentStatus>;
  #hosting?: Entry<HostingUserInfo>;

  /**
   * How long another agent's profile stays fresh (ms). `agent-updated` refreshes it
   * early, but only comes from this executor, so a profile changed through another
   * executor shows up when the entry expires.
   */
  static REMOTE_AGENT_TTL_MS = 5 * 60_000; // 5 minutes
  /** Most other agents' profiles kept in memory. */
  static MAX_MEM_ENTRIES = 200;
  /** Most bytes (of JSON) of the profiles kept in memory. */
  static MAX_MEM_BYTES = 5 * 1024 * 1024; // 5 MB

  constructor(baseUrl: string, token?: string, sharedApiClient?: ApiClient) {
    this.#apiClient = sharedApiClient || new ApiClient(baseUrl, token);
  }

  /**
   * The agent itself. One value is kept per client and followed: `agent-updated` for the
   * own DID and the results of {@link updatePublicPerspective} and
   * {@link updateDirectMessageLanguage} replace it. The value is shared: do not change it.
   */
  me(): Live<Agent> {
    return this.#meEntry();
  }

  /** The one `agent.get` entry of this client's mirror, made on first use. */
  #meEntry(): Entry<Agent> {
    this.#me ??= this.#apiClient.mirror.entry<Agent>({
      method: 'agent.get',
      load: async () => toAgent(await this.#apiClient.call('agent.get', {})) as Agent,
      on: {
        // The identity the device key speaks for is in the status too: when it moved (a revocation), the held one is old.
        // With none held, a first read may be on its way: invalidating drops that answer, and its reader gets the next read.
        'agent-status-changed': (event, entry) => {
          const held = entry.getSnapshot().value;
          if (!held || (held.identity ?? null) !== (event.agent.identity ?? null)) entry.invalidate();
        },
        'agent-updated': (event, entry) => {
          const own = this.#ownDid();
          // Cold: the event cannot be matched to the own agent yet. Whatever the entry
          // read meanwhile may be older than it, so that answer is not kept: its reader gets the next read.
          if (!own) entry.invalidate();
          else {
            const agent = Agent.fromWire(event.agent);
            if (agent.did === own) pushAgent(entry, agent);
          }
        },
      },
    });
    return this.#me;
  }

  /**
   * The profiles of other agents: the mirror's cache of `agent.byDIDs`, fresh for
   * {@link AgentClient.REMOTE_AGENT_TTL_MS}, replaced at once by `agent-updated`, at most
   * {@link AgentClient.MAX_MEM_ENTRIES} / {@link AgentClient.MAX_MEM_BYTES} in memory.
   * Concurrent misses go out in one call; stored profiles are shown stale and read once per session.
   */
  #agents(): KeyedCache<Agent> {
    return this.#apiClient.mirror.cache<Agent>({
      method: 'agent.byDIDs',
      on: { 'agent-updated': (event, cache) => { const agent = Agent.fromWire(event.agent); if (agent.did) cache.set(agent.did, agent); } },
      options: () => ({
        loadMany: (dids) => this.#loadAgents(dids),
        maxBatch: MAX_DIDS_PER_CALL,
        persistent: asAgentStore(this.#apiClient.mirror.persistent<StoredEntry<Agent>>('ad4m-agent-cache', 'agents')),
        persistentStale: true,
        maxAgeMs: () => AgentClient.REMOTE_AGENT_TTL_MS,
        limits: () => ({ entries: AgentClient.MAX_MEM_ENTRIES, bytes: AgentClient.MAX_MEM_BYTES }),
      }),
    });
  }

  /**
   * The agent's status. One value is kept per client and followed: `agent-status-changed`
   * and the results of {@link generate}, {@link import}, {@link lock} and {@link unlock}
   * replace it, and a reconnect makes the next read ask the executor again. Concurrent
   * reads share one request. The value is shared: do not change it.
   */
  status(): Live<AgentStatus> {
    return this.#statusEntry();
  }

  #statusEntry(): Entry<AgentStatus> {
    return (this.#status ??= agentStatusEntry(this.#apiClient));
  }

  /** Keeps the status the executor returned from a call that changes it. */
  #keepStatus(wire: object): AgentStatus {
    const status = new AgentStatus(wire);
    this.#statusEntry().push(status);
    return status;
  }

  /** Creates the agent's keys and DID on first run. The executor refuses (409)
   *  an agent that is already initialised — {@link unlock} it instead; a second
   *  `generate` never replaces the existing keys and DID. */
  async generate(passphrase: string, options?: CallOptions): Promise<AgentStatus> {
    const result = await this.#apiClient.call('agent.generate', { passphrase }, options);
    return this.#keepStatus(result);
  }

  async lock(passphrase: string): Promise<AgentStatus> {
    const result = await this.#apiClient.call('agent.lock', { passphrase });
    return this.#keepStatus(result);
  }

  async unlock(passphrase: string, holochain = true, options?: CallOptions): Promise<AgentStatus> {
    const result = await this.#apiClient.call('agent.unlock', { passphrase, holochain }, options);
    return this.#keepStatus(result);
  }

  /**
   * The agent with this DID, or `null` when it is unknown. Concurrent reads of any DIDs
   * share one `agent.byDIDs` request. The snapshot's value is `undefined` until a read
   * answers; an unknown DID is `fresh` with the value `null` while the view has a
   * subscriber (the answer is not kept, so a later read asks again).
   */
  byDID(did: string): Live<Agent | null> {
    return this.#agents().live(did);
  }

  /**
   * One `agent.byDIDs` call for the misses of one tick. The executor fails
   * that call when one DID's lookup fails (500), so the DIDs of a failed
   * batch are then read alone: each caller gets what a lone `byDID` gives.
   */
  async #loadAgents(dids: string[]): Promise<Array<Agent | null | Error>> {
    try {
      return (await this.#apiClient.call('agent.byDIDs', { dids })).map(toAgent);
    } catch (error) {
      if (dids.length === 1 || !(error instanceof RpcError) || error.status !== 500) throw error;
      return Promise.all(dids.map(did =>
        this.#apiClient.call('agent.byDid', { did }).then(toAgent, (failure) =>
          failure instanceof Error ? failure : new Error(String(failure)))));
    }
  }

  /**
   * Keeps the agent an own profile write returned: its profile entry and the own entry. When an
   * event or an invalidation changed the own entry since the write went out (`since` is its
   * version then), nothing orders the two: the event may be newer than the reply, or a late one
   * of an earlier write. The own entry is then invalidated, so the next read asks the executor.
   */
  #cacheAgent(agent: Agent | null, since: number): void {
    if (!agent?.did) return;
    if (this.#meEntry().version !== since) return this.#meEntry().invalidate();
    this.#agents().set(agent.did, agent);
    pushAgent(this.#meEntry(), agent);
  }

  /** The own DID as far as the mirror knows it, without a request. */
  #ownDid(): string | undefined {
    return this.#statusEntry().getSnapshot().value?.did || this.#meEntry().getSnapshot().value?.did || undefined;
  }

  async updatePublicPerspective(perspective: PerspectiveInput): Promise<Agent> {
    // Send only the signed fields: the public perspective carries no link status.
    const publicPerspective = {
      links: perspective.links.map(({ author, timestamp, data, proof }) => ({
        author,
        timestamp,
        data: { source: data.source, target: data.target, predicate: data.predicate },
        proof: { key: proof.key, signature: proof.signature, valid: proof.valid, invalid: proof.invalid },
      })),
    };
    const since = this.#meEntry().version;
    const agent = toAgent(await this.#apiClient.call('agent.updateProfile', { publicPerspective }));

    // Read-your-writes: me() and byDID() answer with the result without waiting for the agent-updated event.
    this.#cacheAgent(agent, since);

    return agent;
  }

  async mutatePublicPerspective({ additions, removals }: LinkMutations): Promise<Agent> {
    const added = additions.length > 0 ? await this.#signLinks(additions) : [];
    const { perspective } = await this.me();
    const kept = (perspective?.links ?? []).filter(link => !removals.some(r => linkEqual(link, r as LinkExpression)));
    return this.updatePublicPerspective({ links: [...kept, ...added] } as PerspectiveInput);
  }

  /**
   * Say what kind of agent this is in its public perspective (`AGENT_KIND`; a bot is
   * `AGENT_KIND_BOT`), replacing any kind it said before, or say none with `null`. Changes
   * nothing when the perspective already says exactly that, so it can be called on every start.
   */
  async setKind(kind: string | null): Promise<Agent> {
    const me = await this.me();
    const said = (me.perspective?.links ?? []).filter(
      (l) => l.data.source === me.did && l.data.predicate === AGENT_KIND,
    );
    if ((kind === null && said.length === 0) || (said.length === 1 && said[0].data.target === kind)) {
      return me;
    }
    return this.mutatePublicPerspective({
      additions: kind === null ? [] : [{ source: me.did, predicate: AGENT_KIND, target: kind } as LinkInput],
      removals: said as LinkMutations['removals'],
    });
  }

  /** Has the executor sign `links` as this agent, in a throwaway perspective. */
  async #signLinks(links: LinkInput[]): Promise<LinkExpression[]> {
    const { uuid } = await this.#apiClient.call('perspective.create', { name: 'Agent Perspective Proxy' });
    try {
      return (await this.#apiClient.call('perspective.addLinks', { uuid, links, status: 'SHARED' })).map(LinkExpression.fromWire);
    } finally {
      await this.#apiClient.call('perspective.remove', { uuid });
    }
  }

  async updateDirectMessageLanguage(directMessageLanguage: string): Promise<Agent> {
    const since = this.#meEntry().version;
    const agent = toAgent(await this.#apiClient.call('agent.updateProfile', { dmLanguage: directMessageLanguage }));

    this.#cacheAgent(agent, since);

    return agent;
  }

  async addEntanglementProofs(proofs: EntanglementProofInput[]): Promise<EntanglementProof[]> {
    return this.#apiClient.call('agent.addEntanglementProofs', { proofs });
  }

  async deleteEntanglementProofs(proofs: EntanglementProofInput[]): Promise<EntanglementProof[]> {
    return this.#apiClient.call('agent.deleteEntanglementProofs', { proofs });
  }

  async getEntanglementProofs(): Promise<EntanglementProof[]> {
    return this.#apiClient.call('agent.getEntanglementProofs', {});
  }

  async entanglementProofPreFlight(deviceKey: string, deviceKeyType: string): Promise<EntanglementProof> {
    return this.#apiClient.call('agent.entanglementProofPreflight', { deviceKey, deviceKeyType });
  }

  /**
   * Asks the executor for a capability token. `agent` names the agent the token will act
   * as: a managed user's email or an agent's DID; absent, the executor's main agent. That
   * agent's owner approves the request (the operator for the main agent, the user for
   * theirs). Returns the request id that {@link generateJwt} redeems with the approver's
   * six-digit code.
   */
  async requestCapability(authInfo: AuthInfoInput, agent?: string): Promise<string> {
    return this.#apiClient.call(
      'agent.requestCapability',
      agent === undefined ? { authInfo } : { authInfo, agent },
    );
  }

  async permitCapability(auth: string): Promise<string> {
    return this.#apiClient.call('agent.permitCapability', { auth });
  }

  async generateJwt(requestId: string, rand: string): Promise<string> {
    return this.#apiClient.call('agent.generateJwt', { requestId, rand });
  }

  /**
   * Always one request: not mirrored. `apps-changed` is sent only when a grant is
   * minted, and `removeApp` / `revokeToken` send nothing, so no event says the list is stale.
   */
  async getApps(): Promise<Apps[]> {
    return this.#apiClient.call('agent.getApps', {});
  }

  async removeApp(requestId: string): Promise<Apps[]> {
    return this.#apiClient.call('agent.removeApp', { id: requestId });
  }

  async revokeToken(requestId: string): Promise<Apps[]> {
    return this.#apiClient.call('agent.revokeToken', { token: requestId });
  }

  async isLocked(): Promise<boolean> {
    return this.#apiClient.call('agent.isLocked', {});
  }

  async signMessage(message: string): Promise<AgentSignature> {
    return this.#apiClient.call('agent.sign', { message });
  }

  // Multi-user methods
  async createUser(email: string, password: string): Promise<UserCreationResult> {
    return this.#apiClient.call('user.create', { email, password });
  }

  async loginUser(email: string, password: string): Promise<string> {
    return this.#apiClient.call('user.login', { email, password });
  }

  async requestLoginVerification(email: string, appInfo?: AuthInfoInput): Promise<VerificationRequestResult> {
    return this.#apiClient.call('user.requestVerification', { email, appInfo });
  }

  async verifyEmailCode(email: string, code: string, verificationType: string): Promise<string> {
    return this.#apiClient.call('user.verifyEmail', { email, code, verificationType });
  }

  /**
   * Revokes this client's token: a user's login, an app's, or a key session's. The executor
   * then closes the client's sockets. A key session's device key stays valid.
   */
  async logout(): Promise<boolean> {
    return this.#apiClient.call('user.logout', {});
  }

  /**
   * Revokes every token of a user issued up to now, this client's own included, and closes
   * their sockets. A user leaves out `email` (or names themselves); the operator names the
   * user. Needs AGENT_UPDATE, which a login holds. Tokens from a later login work.
   */
  async revokeAllSessions(email?: string): Promise<boolean> {
    return this.#apiClient.call('user.revokeAllSessions', email === undefined ? {} : { email });
  }

  // Key sessions: login with one of the person's device keys

  /**
   * A one-use challenge (60 s) for a key statement, the executor's DID (the statement's
   * `executor`) and the challenge's expiry by the executor's clock. Each address holds at
   * most 100 open challenges (`too-many-challenges` past that). On a key session the
   * challenge is the session's renewal challenge: one per session, so asking again closes the
   * one before.
   */
  async sessionChallenge(): Promise<SessionChallenge> {
    return this.#apiClient.call('user.sessionChallenge', {});
  }

  /**
   * Logs in with a `login` statement that a device key signed under `coasys:session`. The
   * executor gives the operator role to its operator record's identity, or a session on the
   * local agent that speaks for the identity; it refuses with one reason: `challenge`,
   * `audience`, `no-public-origin`, `signature`, `key`, `not-known` or `store-unavailable`.
   * The statement's `audience` is the origin this client dialed (`https://host[:port]`): the
   * executor accepts only its configured `public_origins`. Without them, a loopback-only
   * executor accepts its own loopback origins, and a listener the network reaches accepts no
   * origin. So a statement a relaying server obtained for its own origin is refused. The
   * token lives one hour.
   */
  async loginWithKey(proof: SignedKeyStatement, app: AuthInfoWire): Promise<KeySessionResult> {
    const answer = await this.#apiClient.call('user.loginWithKey', { proof, app });
    if (!('token' in answer)) {
      throw new Error('loginWithKey: the executor answered a code; a web statement goes through loginWithKeyForWeb');
    }
    return answer;
  }

  /**
   * The web form of `loginWithKey`: the statement names `client: {kind: 'web', origin}`, the
   * PKCE `codeChallenge` of a verifier the app's page holds, and `app: {appId, capabilities}`.
   * The executor reads no registry: it grants exactly the signed capabilities (so `app` here
   * has none, and a call that adds some is refused), keeps the signed origin with the grant
   * (`app_url`) and the signed `appId`, the app's own name for itself, checked for shape only.
   * It answers a one-time code (60 s), never a token: the app's page turns it into the session
   * with `redeemCode` and the verifier. Used by the auth domain's frame; an app goes through
   * `@coasys/connect`.
   */
  async loginWithKeyForWeb(proof: SignedKeyStatement, app: Omit<AuthInfoWire, 'capabilities'>): Promise<WebLoginCode> {
    const answer = await this.#apiClient.call('user.loginWithKey', { proof, app });
    if ('token' in answer) {
      throw new Error('loginWithKeyForWeb: the executor answered a session; the statement was not a web one');
    }
    return answer;
  }

  /**
   * Turns the code of a web login into its session, once, within 60 s, when `codeVerifier` is the
   * PKCE verifier whose S256 the login's statement named. A refusal (`code`) spends the code and
   * ends the grant. The token lives one hour; renew it with `renewSession`.
   */
  async redeemCode(code: string, codeVerifier: string): Promise<KeySessionResult> {
    return this.#apiClient.call('user.redeemCode', { code, codeVerifier });
  }

  /**
   * Renews this client's key session with a `renew` statement of the same key naming its
   * grant: one more hour, the same grant id. Open sockets stay open. Use the returned token for
   * new connections.
   */
  async renewSession(proof: SignedKeyStatement): Promise<RenewedSession> {
    return this.#apiClient.call('user.renewSession', { proof });
  }

  /** This client's own session: its role, agent, identity, grant and expiry. */
  async currentSession(): Promise<SessionInfo> {
    return this.#apiClient.call('user.currentSession', {});
  }

  /**
   * Log out everywhere on this executor: ends every session of this client's identity (and,
   * on a managed agent, every session of that agent). `keepCurrent` keeps this client's own;
   * `before` (Unix seconds) ends only sessions opened before it.
   */
  async endAllSessions(keepCurrent: boolean, before?: number): Promise<EndedSessions> {
    return this.#apiClient.call(
      'user.endAllSessions',
      before === undefined ? { keepCurrent } : { keepCurrent, before },
    );
  }

  /**
   * Signs a native key statement with this executor's own device key, as the identity it
   * speaks for. Local only: it answers only the operator on this machine, that is the admin
   * credential, or no token on an executor without one, on a loopback listener. Every other caller
   * gets 403 `local-only`, the admin credential on a network listener and an operator from a key
   * login included. Its caller is the shell on the machine that signs a login to another executor.
   */
  async signSessionStatement(statement: UnsignedKeyStatement): Promise<SignedKeyStatement> {
    return this.#apiClient.call('agent.signSessionStatement', { statement });
  }

  // Hosting methods
  /**
   * The hosting account of this client's user. One value is kept per client and followed:
   * `hosting-user-info-changed` replaces it, {@link setHotWalletAddress} makes it stale, and a
   * reconnect makes the next read ask the executor again. Concurrent reads share one request.
   * The value is shared: do not change it.
   */
  hostingUserInfo(): Live<HostingUserInfo> {
    return this.#hostingEntry();
  }

  /** The one `hosting.info` entry of this client's mirror, made on first use; it hears `hosting-user-info-changed`. */
  #hostingEntry(): Entry<HostingUserInfo> {
    this.#hosting ??= this.#apiClient.mirror.entry<HostingUserInfo>({
      method: 'hosting.info',
      load: async () => {
        const info = (await this.#apiClient.call('hosting.info', {})).userInfo ?? {
          did: '', email: null, credits: null, hotWalletAddress: null, freeAccess: false,
        };
        return new HostingUserInfo(
          info.did,
          info.email ?? undefined,
          info.freeAccess ? 'unlimited' : String(info.credits ?? 0),
          info.hotWalletAddress || undefined,
          !!info.freeAccess,
        );
      },
      // An operator's client hears the events of every user, so only an event for the user
      // this entry holds replaces it; any other event says the entry may be old.
      on: {
        'hosting-user-info-changed': (event: HostingUserInfoData, entry) => {
          if (entry.getSnapshot().value?.did === event.did) {
            entry.push(new HostingUserInfo(event.did, event.email ?? undefined, event.remainingCredits, event.hotWalletAddress || undefined, event.freeAccess));
          } else {
            entry.invalidate();
          }
        },
      },
    });
    return this.#hosting;
  }

  async computeLog(since?: string, limit?: number, userDid?: string): Promise<ComputeLogEntry[]> {
    return this.#apiClient.call('runtime.computeLog', { since, limit, userDid });
  }

  async setHotWalletAddress(address: string): Promise<boolean> {
    const set = await this.#apiClient.call('hosting.setHotWallet', { address });
    // The executor publishes no event for this write: the held info is old.
    this.#hostingEntry().invalidate();
    return set;
  }

  async requestPayment(amountHOT: string): Promise<PaymentRequestResult> {
    return this.#apiClient.call('hosting.requestPayment', { amountHOT });
  }
}
