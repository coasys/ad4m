import { isEmbedded, setLocal, getLocal, removeLocal, checkConnection, wsUrlToHttpBase, adoptStoredSession, capabilitiesFromToken, holdsOperatorCredential, ALL_CAPABILITIES, type GrantedCapability } from './utils';
import { PostMessageWebSocket } from './PostMessageWebSocket';
import { makePostMessageFetch } from './PostMessageFetch';
import { Ad4mClient, VerificationRequestResult } from "@coasys/ad4m";
import { makeBrowserFetch } from "./browserFetch";
import autoBind from "auto-bind";

import { Ad4mConnectOptions, ConnectionStates, AuthStates, ConfigStates, RemoteHost, UserInfo } from './types';
import { toUserInfo, requestPayment } from './services/hostIndex';
import { BROWSER_MODE, clearMode, leaderBuildMismatch, peekToStatus, readBrowserStorage, readExecutorStatus, readLogTail, readMode, requestPersistentStorage, writeMode, startBrowserTab, type AgentPeek, type BrowserExecutorStatus, type BrowserPerspectiveStatus, type BrowserProgress, type BrowserStatus, type BrowserStorage, type BrowserTab } from './browserExecutor';

const DEFAULT_PORT = 12000;
/** What the executor says, in words, when a call needs keys a locked wallet cannot open. */
const LOCKED_WALLET = "Cannot extractByTags from a ciphered wallet. You must unlock first.";
/** How the executor's close reason (code 1013) and 503 begin when its wallet is locked. */
const EXECUTOR_LOCKED = "Executor is locked";

/** Whether `error` says the executor's wallet is locked: a state of the executor, so the token stays. */
const saysLocked = (error: any): boolean => {
  const text = errorText(error);
  return text === LOCKED_WALLET || (typeof text === 'string' && text.startsWith(EXECUTOR_LOCKED));
};

/** The executor's own words for an \`RpcError\` (its \`message\` adds "RPC error <code>: "), else the message. */
const errorText = (error: any): string | undefined => error?.body ?? error?.message;

/** The executor's words when a token itself does not hold: a bad signature, past its expiry, revoked. */
const DEAD_TOKEN = /InvalidSignature|ExpiredSignature|Unauthorized access/;

/**
 * Whether the executor refused the token itself: 401 when it opens no session, expired or was
 * revoked; 403 only when the reason names a dead token. A 403 for a missing capability keeps
 * the token: it still works for the calls it covers.
 */
const refusesToken = (error: any): boolean =>
  error?.name === 'RpcError' &&
  (error.status === 401 || (error.status === 403 && DEAD_TOKEN.test(errorText(error) ?? '')));

/** \`error\` is set for 'unauthenticated': the refusal, which decides whether the token is dropped. */
type AuthReading = { state: 'authenticated' | 'locked' | 'unauthenticated'; error?: any };

type ClientOptions = ConstructorParameters<typeof Ad4mClient>[2];

const DEFAULT_INDEX_URL = "https://hosting.ad4m.dev";
const DEFAULT_LOW_CREDIT_THRESHOLD = 10;
/** How long after a failed `hosting.info` read the credit subscription reads again. */
const CREDIT_RETRY_MS = 30_000;

/**
 * Check whether `origin` is permitted by an entry in `allowedOrigins`.
 * Supports the wildcard pattern `http://localhost:*` / `https://localhost:*`
 * to allow any localhost port (useful in development environments where tools
 * run on arbitrary ports). All other patterns require an exact match.
 */
function originAllowed(allowedOrigins: string[], origin: string): boolean {
  return allowedOrigins.some((pattern) => {
    if (pattern === 'http://localhost:*' || pattern === 'https://localhost:*') {
      try {
        const u = new URL(origin);
        const scheme = pattern.startsWith('https') ? 'https:' : 'http:';
        return u.hostname === 'localhost' && u.protocol === scheme;
      } catch {
        return false;
      }
    }
    return pattern === origin;
  });
}

export default class Ad4mConnect extends EventTarget {
  options: Ad4mConnectOptions;
  embedded: boolean;
  port: number;
  url: string;
  token: string;
  connectionState: ConnectionStates = "not-connected";
  authState: AuthStates = "unauthenticated";
  ad4mClient?: Ad4mClient;
  /** HTTP base URL (normalizes legacy ws:// URLs from localStorage) */
  get baseUrl(): string {
    return wsUrlToHttpBase(this.url);
  }

  requestId?: string;
  requestedRestart: boolean = false;

  // Hosting state
  connectedHost: RemoteHost | null = null;
  /** The executor's account for this user, read from the client's mirror; null before it is first read. */
  get userInfo(): UserInfo | null {
    const info = this.ad4mClient?.agent.hostingUserInfo().getSnapshot().value;
    return info ? toUserInfo(info) : null;
  }
  hostIndexUrl: string;
  lowCreditThreshold: number;
  private releaseCreditListener?: () => void;
  /** Reads `hosting.info` again after a failed read; cleared with the listener. */
  private creditRetry?: ReturnType<typeof setTimeout>;
  /** How \`buildClient\` reaches the executor in embedded proxy mode; unset for a direct connection. */
  private proxy?: { baseUrl: string; options: ClientOptions };

  /** The in-tab executor, once "Run ADAM in this browser" started it. */
  browserTab?: BrowserTab;
  /** Its latest boot-progress update, for the "Starting ADAM" view and apps that ask. */
  browserProgress: import('./browserExecutor').BrowserProgress | null = null;
  /** Its agent: `initialized` false means the user must create one first. */
  browserAgent: { initialized: boolean; did?: string } | null = null;
  /** Set when the new in-tab agent could not be written to the browser's storage. */
  browserSaveError: string | null = null;
  private browserBootFailed?: Promise<never>;
  private releaseBrowserStatus?: () => void;

  /** The user's stored choice: `browser` reconnects to the in-tab executor on load. */
  get mode(): 'browser' | 'node' {
    return readMode() === BROWSER_MODE ? 'browser' : 'node';
  }

  /**
   * What the executor granted this session, for what to offer — the executor decides what is
   * allowed on every call, from the same grant. The in-tab executor's Worker socket is the
   * operator — it holds everything and no token says so — so `ALL_CAPABILITIES` answers there.
   * For a node it is the grant inside the stored token, and `null` when that is not readable:
   * unknown, to be read as "could be anything", never as "nothing".
   */
  get capabilities(): GrantedCapability[] | null {
    return this.browserTab || this.mode === 'browser' ? ALL_CAPABILITIES : capabilitiesFromToken(this.token);
  }

  /**
   * Whether this session is the executor's operator — it holds the calls a grant never gets
   * (minting capability tokens, installing AI), whatever its capabilities say. Always true for
   * the in-tab executor; for a node, when no grant JWT names the session.
   */
  get operator(): boolean {
    return this.browserTab || this.mode === 'browser' ? true : holdsOperatorCredential(this.token);
  }

  private embeddedResolve?: (client: Ad4mClient) => void;
  private embeddedReject?: (error: Error) => void;

  constructor(options: Ad4mConnectOptions) {
    super();
    autoBind(this);
  
    this.options = options;
    // A session an earlier version of this package stored is still the user's: read it, rather
    // than asking them to log in again because the app was redeployed with a newer version.
    // Not when the app names another executor than the session's: the token is not for it.
    adoptStoredSession(options.url || undefined);
    this.port = options.port || parseInt(getLocal("ad4m-port")) || DEFAULT_PORT
    this.url = options.url || getLocal("ad4m-url") || `http://localhost:${this.port}`;
    this.token = getLocal("ad4m-token") || '';
    this.embedded = isEmbedded();
    this.hostIndexUrl = options.hostIndexUrl || DEFAULT_INDEX_URL;
    this.lowCreditThreshold = options.lowCreditThreshold ?? DEFAULT_LOW_CREDIT_THRESHOLD;

    // Restore last connected host for UI pinning
    const lastHost = getLocal("ad4m-last-host");
    if (lastHost) {
      try {
        const parsed = JSON.parse(lastHost);
        if (parsed && parsed.id && parsed.url && parsed.name) {
          this.connectedHost = {
            id: parsed.id,
            name: parsed.name,
            profilePicUrl: parsed.profilePicUrl || "",
            location: parsed.location || "",
            url: parsed.url,
            rates: parsed.rates || [],
            aiModels: parsed.aiModels || [],
          };
        }
      } catch { /* ignore corrupt data */ }
    }

    if (this.embedded) this.initializeEmbeddedMode();
  }

  // Core connection flow
  async connect(): Promise<Ad4mClient> {
    // In embedded mode, wait for postMessage from parent instead of connecting
    if (this.embedded) {
      console.log('[Ad4m Connect] Embedded mode - waiting for AD4M config via postMessage');
      
      return new Promise((resolve, reject) => {
        // The 30-second timeout only guards waiting for AD4M_CONFIG_ACK — the parent
        // acknowledging that it received our request and is alive. Once the ACK arrives
        // we know auth is in progress and we wait indefinitely for the actual AD4M_CONFIG
        // (the user may take several minutes to complete the auth flow).
        const ackTimeout = setTimeout(() => {
          window.removeEventListener('message', handleAck);
          reject(new Error('Timeout waiting for AD4M_CONFIG_ACK from parent window (is the app running inside we-web?)'));
        }, 30000);

        const handleAck = (event: MessageEvent) => {
          if (event.data?.type === 'AD4M_CONFIG_ACK' && event.source === window.parent) {
            clearTimeout(ackTimeout);
            window.removeEventListener('message', handleAck);
            console.log('[Ad4m Connect] Received AD4M_CONFIG_ACK — parent is alive, waiting for config after auth');
          }
        };
        window.addEventListener('message', handleAck);

        // Store resolvers to call when AD4M_CONFIG arrives (via initializeEmbeddedMode listener)
        this.embeddedResolve = (client: Ad4mClient) => {
          clearTimeout(ackTimeout);
          window.removeEventListener('message', handleAck);
          console.log('[Ad4m Connect] Successfully connected in embedded mode');
          resolve(client);
        };
        
        this.embeddedReject = (error: Error) => {
          clearTimeout(ackTimeout);
          window.removeEventListener('message', handleAck);
          reject(error);
        };
        
        // If we already have a client (message arrived before connect() was called)
        if (this.ad4mClient) {
          if (this.authState === 'authenticated') {
            clearTimeout(ackTimeout);
            window.removeEventListener('message', handleAck);
            console.log('[Ad4m Connect] Client already initialized in embedded mode');
            resolve(this.ad4mClient);
          } else {
            // Auth already failed before connect() was called
            clearTimeout(ackTimeout);
            window.removeEventListener('message', handleAck);
            reject(new Error(`Embedded auth state: ${this.authState}`));
          }
        }
      });
    }

    if (this.mode === 'browser') return this.connectInBrowser();

    // Resolves a client: not a background try, so it never gives up.
    return this.connectStandalone() as Promise<Ad4mClient>;
  }

  /**
   * Connect directly to `this.url`. For a background try (`retry`), `retry.wanted` is asked after
   * each wait (the health check, the auth read): once it answers false the attempt gives up without
   * touching the connection, closes the client it opened and resolves `undefined`. A stale retry
   * must not replace the client, or apply the auth, of a connection the user started meanwhile.
   */
  private async connectStandalone(retry?: { wanted: () => boolean }): Promise<Ad4mClient | undefined> {
    const wanted = () => retry?.wanted() ?? true;
    // Standalone mode - connect directly.
    //
    // The health check and the first authenticated call run together. The health check exists to
    // turn a wrong URL into a readable error, and awaiting it before opening the socket cost every
    // successful connect an extra round trip. Its answer still decides: when it fails, its error is
    // thrown at once, without waiting for the auth read (which can hang on an unreachable socket).
    //
    // The token rides in the socket URL, so it goes out early only to the URL it was last accepted
    // at. A different URL gets no socket, and no token, until its health check passes.
    const open = () => {
      const client = new Ad4mClient(this.baseUrl, this.token);
      const auth: Promise<AuthReading> = this.readAuth(client)
        .catch((error) => ({ state: 'unauthenticated' as const, error }));
      return { client, auth };
    };
    let session = getLocal("ad4m-url") === this.url ? open() : undefined;
    try {
      await checkConnection(this.baseUrl);
    } catch (error) {
      session?.client.close();
      if (!wanted()) return undefined;
      console.error('[Ad4m Connect] Connection failed:', error);
      this.notifyConnectionChange("error");
      throw error;
    }
    if (!wanted()) {
      session?.client.close();
      return undefined;
    }
    if (!session) session = open();
    const auth = await session.auth;
    if (!wanted()) {
      session.client.close();
      return undefined;
    }
    // A background try has nothing to report until the executor answers about the token: a
    // reading without a refusal (not ready yet: a timeout, or a 5xx such as "conductor not ready")
    // is tried again, rather than leaving the user on the connection screen with a token that
    // still works. A refusal (4xx: a dead token, or one that lacks the capabilities) is an answer,
    // and retrying won't change it. 408 is the client's own RPC timeout, not a refusal.
    const status = auth.error?.name === 'RpcError' ? auth.error.status : undefined;
    const refused = status >= 400 && status < 500 && status !== 408;
    if (retry && auth.state === 'unauthenticated' && !refused) {
      session.client.close();
      throw auth.error ?? new Error('the executor has not answered about the session yet');
    }
    setLocal("ad4m-url", this.url);
    this.adoptClient(session.client);
    this.applyAuth(auth);
    return this.ad4mClient;
  }

  /**
   * `connect()` again until the node answers, for a stored session whose node was unreachable
   * when the app loaded: restarting, or redeploying. Without it the first failure left the user
   * on the connection screen, looking logged out, until they reloaded the page. Waits
   * `initialDelayMs` before the first try, doubling up to `maxDelayMs`. Resolves with the client
   * once connected, or `undefined` when `signal` aborts, the token is gone or changed (a new login:
   * the old token's refusal must not discard the new one), or `url` changed: the user picked
   * another node, and the stored token is not for it. A try already under way when
   * that happens gives up too, before it touches the connection. Embedded mode resolves
   * `undefined` at once: its `connect` waits for the parent's postMessage, so a retry adds only
   * ack timeouts.
   */
  async connectWhenReachable(
    { signal, initialDelayMs = 2_000, maxDelayMs = 30_000 }: { signal?: AbortSignal; initialDelayMs?: number; maxDelayMs?: number } = {},
  ): Promise<Ad4mClient | undefined> {
    if (this.embedded) return undefined;
    const url = this.url;
    const token = this.token;
    const wanted = () => !signal?.aborted && !!token && this.token === token && this.url === url;
    for (let delay = initialDelayMs; ; delay = Math.min(delay * 2, maxDelayMs)) {
      await new Promise<void>((resolve) => {
        const done = () => {
          clearTimeout(timer);
          signal?.removeEventListener('abort', done);
          resolve();
        };
        const timer = setTimeout(done, delay);
        signal?.addEventListener('abort', done, { once: true });
      });
      if (!wanted()) return undefined;
      try {
        return await this.connectStandalone({ wanted });
      } catch {
        // Still unreachable, or not yet able to say whether the token is good: try again.
      }
    }
  }

  /** Make this client the connection, closing the one it replaces. */
  private adoptClient(client: Ad4mClient): void {
    this.notifyConnectionChange("connecting");
    // Close old client's WebSocket connections to avoid connection pool exhaustion
    if (this.ad4mClient && this.ad4mClient !== client && typeof this.ad4mClient.close === 'function') {
      this.ad4mClient.close();
    }
    this.ad4mClient = client;
    this.followCredits();
    this.watchAuth(client);
    this.notifyConnectionChange("connected");
  }

  private buildClient(): Ad4mClient {
    this.notifyConnectionChange("connecting");

    // Close old client's WebSocket connections to avoid connection pool exhaustion
    if (this.ad4mClient && typeof this.ad4mClient.close === 'function') {
      this.ad4mClient.close();
    }

    this.ad4mClient = this.proxy
      ? new Ad4mClient(this.proxy.baseUrl, this.token, this.proxy.options)
      : new Ad4mClient(this.baseUrl, this.token);
    this.followCredits();
    this.watchAuth(this.ad4mClient);
    this.notifyConnectionChange("connected");

    return this.ad4mClient;
  }

  /**
   * A client whose token the executor refuses mid-session fails every call and stops reconnecting.
   * Drop the token and move to 'unauthenticated', so the app asks the user to log in again.
   */
  private watchAuth(client: Ad4mClient): void {
    // Optional: an older @coasys/ad4m peer has no onAuthFailed.
    client.onAuthFailed?.((reason) => {
      if (this.ad4mClient !== client) return;
      console.warn('[Ad4m Connect] The executor refused the token:', reason);
      this.discardToken();
      this.notifyAuthChange("unauthenticated");
    });
  }

  /** Forget the token (memory and localStorage) and rebuild the client without it. */
  private discardToken(): void {
    this.token = '';
    removeLocal('ad4m-token');
    this.notifyConfigChange("token", this.token);
    this.buildClient();
  }

  private async withTempClient<T>(wsUrl: string, callback: (client: Ad4mClient) => Promise<T>): Promise<T> {
    const baseUrl = wsUrlToHttpBase(wsUrl);
    const client = new Ad4mClient(baseUrl);
    try {
      return await callback(client);
    } finally {
      client.close();
    }
  }

  async checkAuth(): Promise<boolean> {
    console.log('[Ad4m Connect] Checking authentication status...');
    return this.applyAuth(await this.readAuth(this.ad4mClient));
  }

  /**
   * What the executor says about this session, with nothing applied yet.
   *
   * `agent.status` first: on an authorised session — every connect after the first — it answers
   * in one call. \`agent.isLocked\` needs no capability, so when \`status\` fails
   * it is the one that can tell a locked wallet from a refused token.
   */
  private async readAuth(client: Ad4mClient): Promise<AuthReading> {
    let statusError: any;
    try {
      const status = await client.agent.status();
      // A node with no agent yet has nothing to authenticate against: the user must create and
      // unlock an agent first, which is what `locked` asks for.
      if (!status.isInitialized) return { state: 'locked' };
      return { state: status.isUnlocked ? 'authenticated' : 'locked' };
    } catch (error) {
      if (saysLocked(error)) return { state: 'locked' };
      statusError = error;
    }

    try {
      if (await client.agent.isLocked()) return { state: 'locked' };
    } catch (lockErr) {
      if (saysLocked(lockErr)) return { state: 'locked' };
      console.warn('[Ad4m Connect] isLocked check failed:', lockErr?.message);
    }
    return { state: 'unauthenticated', error: statusError };
  }

  /** Act on what \`readAuth\` found. Answers whether it found anything usable — see \`checkAuth\`. */
  private applyAuth(reading: AuthReading): boolean {
    if (reading.state === 'locked') {
      console.log('[Ad4m Connect] Agent wallet is locked');
      this.notifyAuthChange("locked");
      return true;
    }
    if (reading.state === 'authenticated') {
      this.notifyAuthChange("authenticated");
      return true;
    }

    console.error('[Ad4m Connect] Authentication check failed:', reading.error);
    // A refused token (expired, revoked, signed by another agent) cannot recover: drop it, so
    // the next call goes out without it and the user can log in again.
    if (this.token && refusesToken(reading.error)) {
      console.log('[Ad4m Connect] Clearing the refused token:', errorText(reading.error));
      this.discardToken();
    }
    this.notifyAuthChange("unauthenticated");
    return false;
  }

  // "Run ADAM in this browser"

  /**
   * Start (or join) the web executor of this origin and make its client the connection. The
   * Worker socket is an operator connection: no token. Resolves with the client; the auth state
   * is `authenticated` when the agent is unlocked, else `locked` (`browserAgent.initialized`
   * says whether to create or to unlock). The choice is stored: the next load reconnects here.
   */
  async connectInBrowser(): Promise<Ad4mClient> {
    if (this.options.webExecutor === false) throw new Error('webExecutor is disabled in the Connect options');
    if (!this.browserTab || this.browserTab.role === 'closed') {
      this.notifyConnectionChange('connecting');
      let tab: BrowserTab;
      try {
        tab = await startBrowserTab(this.options.webExecutor || {}, (update) => {
          // The page's own boot phases (download → verify → worker), before the tab exists.
          this.browserProgress = update;
          this.dispatchEvent(new CustomEvent('browserprogress', { detail: update }));
        });
      } catch (error) {
        this.notifyConnectionChange('error');
        throw error;
      }
      this.browserTab = tab;
      this.browserSaveError = null;
      this.token = '';
      removeLocal('ad4m-token');
      this.adoptClient(new Ad4mClient(window.location.origin, '', {
        webSocketImpl: tab.WorkerSocket,
        // The one HTTP call the client makes — the binary transcription feed — routes
        // to a worker op through `tab.call`; there is no HTTP listener to fetch.
        fetchImpl: makeBrowserFetch((name, args) => tab.call(name, args)),
      }));
      this.browserBootFailed = this.watchBrowserBoot(tab);
      // Boot progress: the Worker's own messages on this tab, or the leader's relayed ones.
      // A Worker that has not posted yet keeps the page's last phase ('worker').
      this.browserProgress = tab.progress ?? this.browserProgress ?? null;
      tab.onProgress = (update) => {
        if (this.browserTab !== tab) return;
        this.browserProgress = this.withPassphraseWait(update);
        this.dispatchEvent(new CustomEvent('browserprogress', { detail: this.browserProgress }));
      };
      tab.onRoleChange = (role) => {
        if (this.browserTab !== tab) return;
        this.dispatchEvent(new CustomEvent('browserrolechange', { detail: role }));
      };
      // The leader the follower sees: a new one, its build, or it stopped answering — the
      // status panel shows it (and the take-over button).
      tab.onLeaderChange = (leader) => {
        if (this.browserTab !== tab) return;
        this.dispatchEvent(new CustomEvent('browserleaderchange', { detail: leader }));
      };
    }
    writeMode(BROWSER_MODE);
    // `agent.peek` reads the stored agent file before the booted core can answer: it replies
    // while the storage lock and the boot itself still queue every RPC frame, so a locked
    // agent's prompt shows at once instead of after the wait. The live `agent.status` stays
    // in the race — `followBrowserStatus` keeps applying it — so an unlocked agent's real
    // state still lands. A Worker that fails to boot never answers: fail on its error.
    const peeked = (this.browserTab!.call('agent.peek') as Promise<AgentPeek>).then(
      peekToStatus,
      // A failed peek (a leader change, an executor without the op) still settles: it retries
      // once on the tab as it is now, then waits on `agent.status` (or the boot failure).
      () => (this.browserTab!.call('agent.peek') as Promise<AgentPeek>).then(
        peekToStatus,
        () => this.ad4mClient!.agent.status(),
      ),
    );
    const status = await Promise.race([this.ad4mClient!.agent.status(), peeked, this.browserBootFailed!]);
    this.applyBrowserStatus(status);
    this.followBrowserStatus();
    return this.ad4mClient!;
  }

  /**
   * Rejects when this tab's Worker fails to boot (now, or later when this tab takes over from a
   * closed leader); then the tab is closed and the state is `error`. A healthy follower never
   * leads, so this never settles for it.
   */
  private watchBrowserBoot(tab: BrowserTab): Promise<never> {
    const failed = new Promise<never>((_, reject) => {
      tab.leading?.catch((error: unknown) => {
        if (this.browserTab !== tab || tab.role === 'closed') return;
        const message = error instanceof Error ? error.message : String(error);
        console.error('[Ad4m Connect] The in-browser executor did not boot:', message);
        this.leaveBrowserTab();
        this.notifyConnectionChange('error');
        this.dispatchEvent(new CustomEvent('browserfailed', { detail: message }));
        reject(new Error(`The in-browser executor did not start: ${message}`));
      });
    });
    failed.catch(() => {});
    return failed;
  }

  /**
   * Follow the live `agent.status` entry: another tab that creates or unlocks the agent, or a
   * fresh (locked) Worker after a leader change, updates this tab's state too.
   */
  private followBrowserStatus(): void {
    this.releaseBrowserStatus?.();
    const live = this.ad4mClient?.agent.status() as unknown as {
      subscribe?: (fn: (snapshot: { state: string; value?: any }) => void) => () => void;
    };
    if (!live?.subscribe) return;
    this.releaseBrowserStatus = live.subscribe((snapshot) => {
      if (snapshot.state === 'fresh' && snapshot.value) this.applyBrowserStatus(snapshot.value);
    });
  }

  /** Create the in-tab agent. Resolves false when the core refused. */
  async createBrowserAgent(passphrase: string): Promise<boolean> {
    const status = await this.ad4mClient!.agent.generate(passphrase);
    // The agent file must reach IndexedDB before a reload can find it. A failed write keeps
    // the agent in memory, usable now, but it is not saved: `browserSaveError` says why.
    this.browserSaveError = null;
    try {
      await this.browserTab?.call('files.flush');
    } catch (error) {
      const message = error instanceof Error ? error.message : String(error);
      console.error('[Ad4m Connect] Saving the new agent failed:', message);
      this.browserSaveError = `The agent was created but not saved in this browser (${message}). `
        + 'It works until this page closes; free some storage and reload to try again.';
      this.dispatchEvent(new CustomEvent('browsersaveerror', { detail: this.browserSaveError }));
    }
    this.applyBrowserStatus(status);
    return !!status.isUnlocked;
  }

  /** Unlock the in-tab agent. Resolves false on a wrong passphrase. */
  async unlockBrowserAgent(passphrase: string): Promise<boolean> {
    let status;
    try {
      status = await this.ad4mClient!.agent.unlock(passphrase, false);
    } catch (error) {
      console.warn('[Ad4m Connect] Unlock failed:', error);
      return false;
    }
    this.applyBrowserStatus(status);
    return !!status.isUnlocked;
  }

  /** Storage backend and persistence of the in-tab executor; null when not running. */
  async browserStorage(): Promise<BrowserStorage | null> {
    return this.browserTab ? readBrowserStorage(this.browserTab, this.options.webExecutor || {}) : null;
  }

  /**
   * Ask this browser to keep the origin's data under storage pressure ("Keep this data" in the
   * dialog's Advanced tab). The browser may refuse; `browserStorage()` then still reports
   * `persistent: false`.
   */
  async persistBrowserStorage(): Promise<boolean> {
    return requestPersistentStorage();
  }

  /**
   * Take the leader lock over and run the executor in this tab ("Run ADAM in this tab"): the
   * current leader — a frozen or bfcached page answers nothing — is asked to step down and its
   * lock is stolen; this tab's boot then lands the sockets that waited on it.
   */
  takeoverBrowserTab(): void {
    this.browserTab?.takeover?.();
  }

  /**
   * Everything the "ADAM status" panel shows, or `null` when no in-tab executor runs. Every
   * read is best effort: a part that did not answer — the boot still runs, this tab follows
   * a leader, the wallet is locked — is a `null` field, not a failed read.
   */
  async browserStatus(): Promise<BrowserStatus | null> {
    const tab = this.browserTab;
    if (!tab) return null;
    const executorPromise = readExecutorStatus(tab);
    // `agent.status` is the live entry: once boot frames flow it answers (locked too), and a
    // settled entry resolves at once. `agent.peek` reads the stored agent file ahead of the
    // booted core — while the storage lock still queues every frame it is the only read that
    // answers; post-boot the settled status wins the race, so `unlocked` is never the peek's
    // blind `false`.
    const statusPromise = this.ad4mClient
      ? Promise.resolve(this.ad4mClient.agent.status())
          .then((s) => ({ initialized: !!s.isInitialized, unlocked: !!s.isUnlocked, did: s.did ?? null, booted: true }))
          .catch(() => null)
      : undefined;
    const peekPromise = (tab.call('agent.peek') as Promise<AgentPeek>)
      .then((peek) => ({ initialized: !!peek?.initialized, unlocked: false, did: peek?.did ?? null, booted: false }))
      .catch(() => null);
    const agent = await Promise.race([statusPromise ?? Promise.resolve(null), peekPromise]);

    // The perspectives list once the RPC surface answers: before boot ends every frame waits
    // in the same queue `agent.status` did.
    let perspectives: BrowserPerspectiveStatus[] | null = null;
    if (agent?.booted && this.ad4mClient) {
      try {
        const handles = await this.ad4mClient.perspective.all();
        perspectives = (handles ?? []).map((p: any) => ({
          uuid: p.uuid,
          name: p.name ?? null,
          state: p.state ?? '',
          sharedUrl: p.neighbourhood ? (p.sharedUrl ?? null) : null,
          // No count here: the only way to get one was a full perspective.snapshot, which
          // is hundreds of MB for a large neighbourhood and ran on every status refresh.
          linkCount: null,
        }));
      } catch {
        perspectives = null;
      }
    }

    // The browser's own estimate is the cheap "size" — it covers OPFS and IndexedDB together.
    const storageUsage = await navigator.storage?.estimate?.().then((e) => e.usage ?? null).catch(() => null) ?? null;

    const leaderInfo = tab.role === 'follower' ? (tab.leader ?? null) : null;
    return {
      mode: 'browser',
      leader: tab.role === 'leader',
      leaderInfo,
      buildMismatch: leaderBuildMismatch(leaderInfo),
      phase: this.browserProgress?.phase ?? null,
      agent: agent
        ? { initialized: agent.initialized, unlocked: agent.unlocked, did: agent.did }
        : null,
      executor: await executorPromise,
      perspectives,
      // `storage.status` needs the booted core: before that it would wait out the boot.
      storage: agent?.booted ? await this.browserStorage().catch(() => null) : null,
      storageUsage,
    };
  }

  /** What "Copy diagnostics" puts on the clipboard: the status as JSON, then the log tail. */
  async browserDiagnostics(): Promise<string> {
    const [status, lines] = await Promise.all([
      this.browserStatus(),
      this.browserTab ? readLogTail(this.browserTab) : Promise.resolve<string[]>([]),
    ]);
    return `${JSON.stringify(status, null, 2)}\n\n${lines.join('\n')}`;
  }

  /**
   * Forget the "this browser" choice and stop this tab's part of the in-tab executor (a leader
   * flushes and stops its Worker). The agent and its data stay in the browser's storage for a
   * later "Run ADAM in this browser". Called when the user picks another way to connect.
   */
  leaveBrowser(): void {
    clearMode();
    this.leaveBrowserTab();
  }

  /** Stop this tab's part of the in-tab executor; the stored choice stays. */
  private leaveBrowserTab(): void {
    this.browserAgent = null;
    this.browserProgress = null;
    this.releaseBrowserStatus?.();
    this.releaseBrowserStatus = undefined;
    if (!this.browserTab) return;
    this.browserTab.onRoleChange = null;
    this.browserTab.onProgress = null;
    if (this.ad4mClient) {
      this.ad4mClient.close?.();
      this.ad4mClient = undefined;
    }
    this.browserTab.close();
    this.browserTab = undefined;
  }

  private applyBrowserStatus(status: { isInitialized: unknown; isUnlocked: unknown; did?: string }): void {
    const before = this.browserAgent;
    const auth = status.isUnlocked ? 'authenticated' : 'locked';
    this.browserAgent = { initialized: !!status.isInitialized, did: status.did };
    // `done` can land before the agent's first status read: the boot view's last step is
    // then "waiting for the passphrase" once the locked state is in.
    if (auth === 'locked' && this.browserProgress?.phase === 'done') {
      this.browserProgress = { ...this.browserProgress, phase: 'passphrase' };
      this.dispatchEvent(new CustomEvent('browserprogress', { detail: this.browserProgress }));
    }
    // The live entry repeats a status: dispatch only what changed.
    if (before?.initialized === this.browserAgent.initialized && before?.did === this.browserAgent.did
      && this.authState === auth) return;
    this.notifyAuthChange(auth);
  }

  /**
   * `done` with the agent still locked reads "waiting for the passphrase" on the boot
   * view — `passphrase` is Connect's own phase, past the Worker's last.
   */
  private withPassphraseWait(update: BrowserProgress): BrowserProgress {
    return update.phase === 'done' && this.authState === 'locked' ? { ...update, phase: 'passphrase' } : update;
  }

  // Disconnect and clean up
  async disconnect(): Promise<void> {
    console.log('[Ad4m Connect] Disconnecting...');

    this.leaveBrowser();
    
    // Clear client reference
    this.ad4mClient = undefined;
    
    // Clear token
    this.token = '';
    removeLocal('ad4m-token');
    
    // Update auth state (will trigger authstatechange event)
    this.notifyAuthChange('unauthenticated');
    
    // Clear hosting state
    this.connectedHost = null;
    this.stopCreditSubscription();
    removeLocal('ad4m-last-host');

    // Update connection state
    this.notifyConnectionChange('not-connected');
    
    console.log('[Ad4m Connect] Disconnected successfully');
  }

  // Hosting: credits

  /**
   * Follow the user's credits. The client's mirror keeps them (`agent.hostingUserInfo()`):
   * one `hosting.info` read, then the executor's `hosting-user-info-changed` events, and a read
   * again after a reconnect. Each value that arrives dispatches `userinfochange`, and
   * `creditdepleted` or `creditlow` when it is at or under the limit. Runs once however often it is called.
   */
  startCreditSubscription(): void {
    if (!this.ad4mClient) return;

    this.stopCreditSubscription();
    const live = this.ad4mClient.agent.hostingUserInfo();
    const announce = (snapshot: ReturnType<typeof live.getSnapshot>) => {
      if (snapshot.state === 'error') {
        // The entry keeps no failure for a later read, so nothing else would ask again until a reconnect.
        if (!this.creditRetry) {
          this.creditRetry = setTimeout(() => {
            this.creditRetry = undefined;
            live.then(undefined, () => {});
          }, CREDIT_RETRY_MS);
        }
        return;
      }
      if (snapshot.state !== 'fresh' || !snapshot.value) return;
      const userInfo = toUserInfo(snapshot.value);
      this.dispatchEvent(new CustomEvent('userinfochange', { detail: userInfo }));

      if (!userInfo.freeAccess && userInfo.remainingCredits <= 0) {
        this.dispatchEvent(new CustomEvent('creditdepleted'));
      }
      if (!userInfo.freeAccess && userInfo.remainingCredits <= this.lowCreditThreshold) {
        this.dispatchEvent(new CustomEvent('creditlow'));
      }
    };
    // Subscribing makes the entry load when it is not fresh; a fresh one is announced now.
    this.releaseCreditListener = live.subscribe(announce);
    announce(live.getSnapshot());
  }

  private stopCreditSubscription(): void {
    this.releaseCreditListener?.();
    this.releaseCreditListener = undefined;
    clearTimeout(this.creditRetry);
    this.creditRetry = undefined;
  }

  /** A replaced client has its own entry: the credit listener moves to the new one. */
  private followCredits(): void {
    if (this.releaseCreditListener) this.startCreditSubscription();
  }

  async requestTopUp(amountHOT: number): Promise<{ success: boolean; amountHOT: string }> {
    if (!this.ad4mClient) throw new Error('Not connected');
    return requestPayment(this.ad4mClient, amountHOT);
  }

  /** Fetch recent compute log entries. */
  async fetchComputeLog(since?: string, limit?: number): Promise<import('./types').ComputeLogEntryData[]> {
    if (!this.ad4mClient) throw new Error('Not connected');
    return this.ad4mClient.agent.computeLog(since, limit) as any;
  }

  /** Persist selected host after successful auth */
  setConnectedHost(host: RemoteHost): void {
    this.connectedHost = host;
    setLocal('ad4m-last-host', JSON.stringify({ id: host.id, url: host.url, name: host.name, location: host.location }));
  }

  // Embedded mode
  private initializeEmbeddedMode(): void {
    console.log('[Ad4m Connect] Running in embedded mode - waiting for AD4M config from parent');
    
    // Set up listener for AD4M_CONFIG from parent window
    window.addEventListener('message', async (event: MessageEvent) => {
      if (event.data?.type === 'AD4M_CONFIG') {
        // Security checks: verify sender
        if (event.source !== window.parent) {
          console.warn('[Ad4m Connect] Rejected AD4M_CONFIG from invalid source (not parent window)');
          return;
        }

        // Verify origin is in allowlist (if configured).
        // In proxy mode the parent sees ALL API traffic, so the allowlist is the
        // only gate against a malicious site embedding this app — enforce it strictly.
        if (event.data.proxy) {
          if (!this.options.allowedOrigins || this.options.allowedOrigins.length === 0) {
            console.error('[Ad4m Connect] proxy mode requires allowedOrigins to be configured. Rejecting AD4M_CONFIG to prevent arbitrary sites from embedding this app.');
            this.rejectEmbedded(new Error('proxy mode requires allowedOrigins'));
            return;
          }
          if (!event.origin || !originAllowed(this.options.allowedOrigins, event.origin)) {
            console.warn('[Ad4m Connect] Rejected AD4M_CONFIG from unauthorized origin:', event.origin);
            this.rejectEmbedded(new Error(`Unauthorized origin: ${event.origin}`));
            return;
          }
        } else if (this.options.allowedOrigins && this.options.allowedOrigins.length > 0) {
          if (!event.origin || !originAllowed(this.options.allowedOrigins, event.origin)) {
            console.warn('[Ad4m Connect] Rejected AD4M_CONFIG from unauthorized origin:', event.origin);
            this.rejectEmbedded(new Error(`Unauthorized origin: ${event.origin}`));
            return;
          }
        }

        console.log('[Ad4m Connect] Received AD4M_CONFIG from parent:', { port: event.data.port, hasToken: !!event.data.token, proxy: !!event.data.proxy });
        
        // Validate and normalize token (optional but must be string if present)
        const { token: rawToken } = event.data;
        const normalizedToken = rawToken !== undefined && rawToken !== null && typeof rawToken === 'string' 
          ? rawToken 
          : '';

        // ── Proxy mode ───────────────────────────────────────────────────────
        // Parent sends proxy: true when the host application will open the real
        // WebSocket to the AD4M daemon and proxy frames via postMessage.
        // The URL/port fields are not needed in this path.
        if (event.data.proxy) {
          try {
            this.token = normalizedToken;
            if (normalizedToken) {
              setLocal('ad4m-token', normalizedToken);
            } else {
              removeLocal('ad4m-token');
            }

            // Use the verified origin of the AD4M_CONFIG sender so postMessage
            // frames are never delivered to an unexpected parent origin.
            // Refuse to proceed if the origin is opaque (sandboxed iframe without
            // allow-same-origin) — falling back to '*' would re-introduce the
            // wildcard vulnerability for sensitive JSON-RPC frames.
            if (!event.origin || event.origin === 'null') {
              throw new Error('AD4M proxy mode requires a non-opaque parent origin. Ensure the host iframe is not sandboxed without allow-same-origin.');
            }
            const parentOrigin = event.origin;
            // Must be a real constructor class — the WS client calls `new webSocketImpl(url)`.
            // Arrow functions cannot be called with `new`, so we use a class expression here.
            class WsImpl extends PostMessageWebSocket {
              constructor(url: string) { super(url, parentOrigin); }
            }

            const fetchImpl = makePostMessageFetch(parentOrigin);

            this.proxy = {
              baseUrl: 'http://proxy', // URL ignored by PostMessageWebSocket; HTTP requests are proxied via fetchImpl
              options: { webSocketImpl: WsImpl as unknown as new (url: string) => WebSocket, fetchImpl },
            };
            this.buildClient();
            await this.checkAuth();
          } catch (error) {
            console.error('[Ad4m Connect] Failed to initialize proxy client from AD4M_CONFIG:', error);
            this.rejectEmbedded(error as Error);
          }
          return;
        }

        // ── Direct mode (desktop / local where PNA is not an issue) ──────────
        // Validate and normalize port
        const { port: rawPort } = event.data;

        if (rawPort === undefined || rawPort === null) {
          const error = new Error('AD4M_CONFIG missing required field: port');
          console.error('[Ad4m Connect]', error.message);
          this.rejectEmbedded(error);
          return;
        }
        
        const parsedPort = parseInt(rawPort, 10);
        if (!Number.isFinite(parsedPort) || parsedPort <= 0) {
          const error = new Error(`AD4M_CONFIG invalid port: ${rawPort} (must be a positive integer)`);
          console.error('[Ad4m Connect]', error.message);
          this.rejectEmbedded(error);
          return;
        }
        
        try {
          // Set connection details from parent (after successful validation)
          this.port = parsedPort;
          this.token = normalizedToken;
          // Use the URL provided by the parent if valid (e.g. remote host), otherwise fall back to localhost
          const rawUrl = event.data.url;
          this.url = (rawUrl && typeof rawUrl === 'string' && rawUrl.startsWith('http'))
            ? rawUrl
            : `http://localhost:${parsedPort}`;
          
          // Store in localStorage for persistence (avoid storing undefined or stale credentials)
          setLocal('ad4m-port', parsedPort.toString());
          if (normalizedToken) {
            setLocal('ad4m-token', normalizedToken);
          } else {
            // Explicitly clear stale token when absent/invalid to prevent reuse on reload
            removeLocal('ad4m-token');
          }
          setLocal('ad4m-url', this.url);
          
          // Build the client with received credentials
          this.proxy = undefined;
          this.ad4mClient = this.buildClient();
          await this.checkAuth();
        } catch (error) {
          console.error('[Ad4m Connect] Failed to initialize from AD4M_CONFIG:', error);
          this.rejectEmbedded(error as Error);
        }
      }
    });
    
    // Request AD4M config from parent window
    console.log('[Ad4m Connect] Requesting AD4M config from parent window');
    // REQUEST_AD4M_CONFIG carries no sensitive data — it is a pure handshake
    // signal asking the parent to respond with credentials. We use '*' because
    // at this point we don't yet know which of the allowedOrigins the parent is
    // actually at (e.g. WE dev:web and dev:electron run on different ports, both
    // listed in allowedOrigins). Security is enforced on the *incoming* side:
    // the AD4M_CONFIG listener below validates event.origin against
    // allowedOrigins before accepting any credentials.
    window.parent.postMessage({ type: 'REQUEST_AD4M_CONFIG' }, '*');
  }

  // Local authentication
  private buildAppInfo() {
    return {
      appName: this.options.appInfo.name,
      appDesc: this.options.appInfo.description,
      appDomain: this.options.appInfo.url,
      appUrl: window.location.origin,
      appIconPath: this.options.appInfo.iconPath,
    };
  }

  async requestCapability(invalidateToken = false): Promise<string> {
    // The client carries its token in the socket URL, so a new request needs a client without it.
    if (invalidateToken) this.discardToken();

    this.requestId = await this.ad4mClient.agent.requestCapability({
      appName: this.options.appInfo.name,
      appDesc: this.options.appInfo.description,
      appUrl: this.options.appInfo.url,
      appDomain: this.options.appInfo.url,
      appIconPath: this.options.appInfo.iconPath,
      capabilities: this.options.capabilities,
    });

    return this.requestId;
  }

  async verifyLocalAd4mCode(code: string): Promise<boolean> {
    if (!this.requestId) {
      console.error('[Ad4m Connect] Cannot verify code: requestId is missing. Call requestCapability() first to obtain a requestId.');
      return false;
    }

    try {
      const jwt = await this.ad4mClient.agent.generateJwt(this.requestId, code);
      this.token = jwt;
      setLocal("ad4m-token", this.token);
      await this.connect();
      return true;
    } catch (error) {
      console.error('[Ad4m Connect] Code verification failed:', error);
      return false;
    }
  }

  // Remote authentication
  async isValidAd4mAPI(): Promise<boolean> {
    try {
      await this.withTempClient(this.url, async (client) => await client.runtime.info());
      return true;
    } catch (error) {
      console.error("[Ad4m Connect] Failed to verify AD4M API:", error);
      return false;
    }
  }

  async isMultiUser(): Promise<boolean> {
    // The in-tab executor has one agent, and the page is its operator.
    if (this.browserTab) return false;
    try {
      return await this.withTempClient(this.url, async (client) => await client.runtime.multiUserEnabled());
    } catch (error) {
      console.error("[Ad4m Connect] Failed to detect multi-user mode:", error);
      // If multi-user query fails, assume single-user mode
      return false;
    }
  }

  async submitEmail(email: string): Promise<VerificationRequestResult> {
    try {
      return await this.withTempClient(this.url, async (client) => await client.agent.requestLoginVerification(email, this.buildAppInfo()));
    } catch (e) {
      const errorMessage = (e as Error).message || "Failed to process email. Please try again.";
      return { success: false, message: errorMessage, requiresPassword: false, isExistingUser: false };
    }
  }

  async verifyEmailCode(email: string, code: string): Promise<boolean> {
    try {
      const token = await this.withTempClient(this.url, async (client) => await client.agent.verifyEmailCode(email, code, "login"));
      this.token = token;
      setLocal("ad4m-token", this.token);
      await this.connect();
      return true;
    } catch (e) {
      console.error("[Ad4m Connect] Email code verification failed:", e);
      return false;
    }
  }

  async loginWithPassword(email: string, password: string): Promise<boolean> {
    try {
      const token = await this.withTempClient(this.url, async (client) => await client.agent.loginUser(email, password));
      this.token = token;
      setLocal("ad4m-token", this.token);
      await this.connect();
      return true;
    } catch (e) {
      console.error("[Ad4m Connect] Password login failed:", e);
      return false;
    }
  }

  async createAccount(email: string, password: string): Promise<boolean> {
    try {
      const token = await this.withTempClient(this.url, async (client) => {
        const result = await client.agent.createUser(email, password);
        // If creation successful, log in the new user
        if (result.success) return await client.agent.loginUser(email, password);
        // Otherwise, throw an error with the failure message
        else throw new Error(result.error || "Failed to create account");
      });

      this.token = token;
      setLocal("ad4m-token", this.token);
      await this.connect();
      return true;
    } catch (e) {
      console.error("[Ad4m Connect] Account creation error:", e);
      return false;
    }
  }

  /**
   * Connect to a remote hosted node as a guest without any UI interaction.
   * Generates a persistent random identity stored in localStorage so that
   * refreshing the page reuses the same guest account.
   *
   * Tries loginUser first (returning visitor); falls back to createUser +
   * loginUser (first visit). No email verification required — password-based
   * accounts on multi-user executors skip the email code step entirely.
   */
  async connectAsGuest(hostUrl: string): Promise<Ad4mClient> {
    this.url = hostUrl;
    setLocal("ad4m-url", hostUrl);

    // Reuse stored guest credentials so the identity survives page reloads.
    // Keys are scoped to the normalised host so credentials from one host
    // are never tried against a different host.
    const normalizedHost  = hostUrl.replace(/\/+$/, '').toLowerCase();
    const GUEST_EMAIL_KEY = `ad4m-guest-email-${normalizedHost}`;
    const GUEST_PASS_KEY  = `ad4m-guest-pass-${normalizedHost}`;
    const storedEmail    = getLocal(GUEST_EMAIL_KEY);
    const storedPassword = getLocal(GUEST_PASS_KEY);
    let email: string;
    let password: string;

    if (storedEmail && storedPassword) {
      email    = storedEmail;
      password = storedPassword;
    } else {
      email    = `guest-${crypto.randomUUID()}@flux.demo`;
      password = crypto.randomUUID();
      // Credentials are written to localStorage only after successful
      // account creation below — not here — so a failed createUser call
      // leaves localStorage clean and the next attempt gets fresh credentials.
    }

    const isReturningGuest = !!(storedEmail && storedPassword);

    const token = await this.withTempClient(hostUrl, async (client) => {
      if (isReturningGuest) {
        // Returning guest: credentials already exist on the server, just log in
        return await client.agent.loginUser(email, password);
      } else {
        // First visit: create the account then log in
        const result = await client.agent.createUser(email, password);
        if (!result.success) throw new Error(result.error || "Failed to create guest account");
        const newToken = await client.agent.loginUser(email, password);
        // Persist only after both steps succeed so a partial failure leaves
        // localStorage clean for the next attempt
        setLocal(GUEST_EMAIL_KEY, email);
        setLocal(GUEST_PASS_KEY, password);
        return newToken;
      }
    });

    this.token = token;
    setLocal("ad4m-token", token);

    this.ad4mClient = this.buildClient();
    await this.checkAuth();
    if (this.authState !== "authenticated") {
      throw new Error(`Guest authentication failed: auth state is "${this.authState}"`);
    }
    return this.ad4mClient;
  }

  // Private helpers
  private resolveEmbedded(client: Ad4mClient): void {
    if (this.embeddedResolve) {
      this.embeddedResolve(client);
      this.embeddedResolve = undefined;
      this.embeddedReject = undefined;
    }
  }

  private rejectEmbedded(error: Error): void {
    if (this.embeddedReject) {
      this.embeddedReject(error);
      this.embeddedResolve = undefined;
      this.embeddedReject = undefined;
    }
  }

  private notifyConnectionChange(value: ConnectionStates) {
    if (this.connectionState === value) return;
    this.connectionState = value;
    this.dispatchEvent(new CustomEvent("connectionstatechange", { detail: value }));
  }

  private notifyAuthChange(value: AuthStates) {
    this.authState = value;
    this.dispatchEvent(new CustomEvent("authstatechange", { detail: value }));

    // In embedded mode, handle connect() promise resolution/rejection
    if (this.embedded) {
      // Resolve when authenticated
      if (value === "authenticated") {
        this.resolveEmbedded(this.ad4mClient);
      }
      
      // Reject on failing auth states
      if (value === "unauthenticated" || value === "locked") {
        const errorMessage = value === "locked" 
          ? "Authentication failed: Agent is locked"
          : "Authentication failed: Unauthenticated";
        this.rejectEmbedded(new Error(errorMessage));
      }
    }
  }

  private notifyConfigChange(type: ConfigStates, value: string) {
    this.dispatchEvent(new CustomEvent("configstatechange", { detail: { type, value } }));
  }
}
