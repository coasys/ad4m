import { Ad4mClient, CapabilityInput } from '@coasys/ad4m';
import type { ConnectApp, ConnectGrant, ConnectSigner } from './signer';
import { ANSWER_KEY } from './messages';
import type { ConnectAnswer, ConnectDenied } from './messages';
import { challengeOf, newState, newVerifier } from './pkce';
import { PopupBlocked, PopupSigner } from './popup';
import { removeLegacyTokens } from './utils';

export type AuthStates = 'authenticated' | 'unauthenticated';

export type Ad4mConnectOptions = {
  /** The app's id, kept with the grant: letters, digits, `-`, `_` and `.`, at most 64. */
  appId: string;
  capabilities: CapabilityInput[];
  /** What the person is shown of the app. Default: the page's title. */
  appInfo?: { name?: string; description?: string; iconPath?: string };
  /**
   * The coasys.id site that signs the person in: a host (`coasys.id`) or an origin. `connect()`
   * opens `{authDomain}/connect` in a popup (it must run inside the person's click) and talks to
   * that origin only. Without `authDomain` and `signer`, `connect()` refuses; `connectAsGuest`
   * needs neither.
   */
  authDomain?: string;
  /** Another way to have the master key sign the web login; it replaces the popup. */
  signer?: ConnectSigner;
};

/** The session is renewed this long before it ends. */
const RENEW_LEAD_S = 300;
/** A failed renewal is tried again this often until the session ends. */
const RENEW_RETRY_S = 30;

/** The executor's HTTP base for the URL the signer names; anything but http(s) and ws(s) is refused. */
function executorBase(url: string): string {
  const parsed = new URL(url);
  if (!['http:', 'https:', 'ws:', 'wss:'].includes(parsed.protocol)) {
    throw new Error(`${url} is not an executor URL`);
  }
  return `${parsed.protocol === 'ws:' ? 'http:' : parsed.protocol === 'wss:' ? 'https:' : parsed.protocol}//${parsed.host}`;
}

/** The session this page holds: what a renewal and a sign-out name to the signer. */
type Session = { grantId: string; expiresAt: number; state: string };

/** What a top-level sign-in leaves in `sessionStorage` for the page the site sends the person back to. */
const PENDING_KEY = 'coasys-connect/pending';
type Pending = { state: string; verifier: string };
/** The site's answer in the URL, and the pending sign-in it answers. */
type Returned = { answer: ConnectAnswer | ConnectDenied; pending: Pending };

/**
 * The app's side of Coasys Connect: it asks the app's signer to sign the person in
 * (a master-signed web login), redeems the one-time code the signer answers with the PKCE verifier that never left
 * this object, and keeps the session (one hour) fresh through the signer. The token lives in this
 * object's memory, never in storage.
 *
 * Events: `authstatechange` (detail: `AuthStates`).
 */
export default class Ad4mConnect extends EventTarget {
  readonly options: Ad4mConnectOptions;
  authState: AuthStates = 'unauthenticated';
  ad4mClient?: Ad4mClient;
  token = '';
  /** The executor's HTTP base URL, once connected. */
  baseUrl = '';

  private readonly signer?: ConnectSigner;
  private session?: Session;
  private renewal?: ReturnType<typeof setTimeout>;
  private connecting?: Promise<Ad4mClient>;
  /** The sign-in in flight; `disconnect` cancels it. */
  private attempt?: { cancelled: boolean; abort: AbortController };

  constructor(options: Ad4mConnectOptions) {
    super();
    this.options = options;
    this.signer = options.signer ?? (options.authDomain ? new PopupSigner(options.authDomain, options.appId) : undefined);
    // A token an older version left in storage outlives the tab, and any script reads it.
    removeLegacyTokens();
  }

  /** The executor's port (0 before a connection). */
  get port(): number {
    if (!this.baseUrl) return 0;
    const url = new URL(this.baseUrl);
    return Number(url.port) || (url.protocol === 'https:' ? 443 : 80);
  }

  /**
   * Signs the person in and answers the client. With the popup it must run inside the person's
   * click: the popup opens before anything is awaited. A page the site sent the person back to
   * (the popup was blocked) finds the answer in its URL and redeems it.
   */
  connect(): Promise<Ad4mClient> {
    if (!this.connecting) {
      const returned = this.takeReturnedAnswer();
      if (!returned) this.signer?.begin?.();
      const signingIn: Promise<Ad4mClient> = this.signIn(returned).finally(() => {
        if (this.connecting === signingIn) this.connecting = undefined;
      });
      this.connecting = signingIn;
    }
    return this.connecting;
  }

  /**
   * Renews the session now, inside the person's click: a renewal the timer made found the popup
   * blocked (`renewblocked`), or the session is about to end.
   */
  renewNow(): Promise<void> {
    const session = this.session;
    if (!session) return Promise.reject(new Error('There is no session to renew'));
    this.signer?.begin?.();
    return this.renew(session);
  }

  /** Ends the session: the executor revokes the token, the signer forgets this page. */
  async disconnect(): Promise<void> {
    // A sign-in still waiting for the signer or the code is not this page's yet: end it.
    if (this.attempt) {
      this.attempt.cancelled = true;
      this.attempt.abort.abort();
      this.attempt = undefined;
      // The next `connect()` starts its own sign-in, not this cancelled one.
      this.connecting = undefined;
    }
    const { session, ad4mClient: client } = this;
    // Forgotten first: a sign-in made while the executor and the signer are told must not be ended here.
    this.ad4mClient = undefined;
    this.endSession();
    // Every authenticated client revokes its grant, a guest's too; only the signer knows web sessions.
    if (client) {
      await client.agent.logout().catch(() => {});
      client.close();
    }
    const signer = this.signer;
    if (session && signer?.signOut) {
      try {
        await signer.signOut(session.grantId);
      } catch (e) {
        console.warn('[Connect] The signer was not told of the sign-out:', e);
      }
    }
  }

  private async signIn(returned?: Returned): Promise<Ad4mClient> {
    const attempt = { cancelled: false, abort: new AbortController() };
    this.attempt = attempt;
    const cancelled = () => new Error('Sign-in was cancelled by a disconnect');
    try {
      let state: string;
      let verifier: string;
      let grant: ConnectGrant;
      if (returned) {
        ({ state, verifier } = returned.pending);
        if (returned.answer.type === 'denied') throw new Error(returned.answer.reason);
        grant = returned.answer;
      } else {
        const signer = this.signer;
        if (!signer) throw new Error('Connect needs an authDomain or a signer in its options');
        state = newState();
        verifier = newVerifier();
        const codeChallenge = await challengeOf(verifier);
        if (attempt.cancelled) throw cancelled();
        const request = {
          app: this.app(),
          origin: window.location.origin,
          capabilities: this.options.capabilities,
          state,
          codeChallenge,
        };
        try {
          grant = await signer.connect({ ...request, signal: attempt.abort.signal });
        } catch (e) {
          if (!(e instanceof PopupBlocked) || !signer.redirectUrl || attempt.cancelled) throw e;
          // The browser blocked the popup: the site signs in top level and sends the person back.
          const back = new URL(window.location.href);
          back.hash = '';
          const pending: Pending = { state, verifier };
          sessionStorage.setItem(PENDING_KEY, JSON.stringify(pending));
          window.location.assign(signer.redirectUrl(request, back.href));
          // The page unloads: this sign-in ends in the page the site sends the person back to.
          return new Promise<Ad4mClient>(() => {});
        }
      }
      if (attempt.cancelled) throw cancelled();
      if (![grant?.executor, grant?.code].every((v) => typeof v === 'string' && v)) {
        throw new Error('The signer answered without an executor or a code');
      }
      const base = executorBase(grant.executor);
      const anonymous = new Ad4mClient(base);
      const session = await anonymous.agent.redeemCode(grant.code, verifier).finally(() => anonymous.close());
      if (attempt.cancelled) {
        // The grant was issued after the page signed out: revoke it, do not adopt it.
        const late = new Ad4mClient(base, session.token);
        await late.agent.logout().catch(() => {});
        late.close();
        throw cancelled();
      }

      this.endSession(false);
      this.session = { grantId: session.grantId, expiresAt: session.expiresAt, state };
      this.baseUrl = base;
      this.token = session.token;
      this.adopt(new Ad4mClient(base, session.token));
      this.scheduleRenewal();
      this.setAuth('authenticated');
      return this.ad4mClient!;
    } finally {
      if (this.attempt === attempt) this.attempt = undefined;
    }
  }

  /**
   * The answer the site left in this page's URL fragment (`#coasys-connect=<JSON>`) after a top
   * level sign-in, with the verifier this page stored before it left. The fragment is removed from
   * the URL and the stored verifier is spent whether or not the answer is the pending sign-in's:
   * an answer is redeemed once, and only for the state this page made.
   */
  private takeReturnedAnswer(): Returned | undefined {
    const fragment = new URLSearchParams(window.location.hash.replace(/^#/, ''));
    const raw = fragment.get(ANSWER_KEY);
    if (raw === null) return undefined;
    fragment.delete(ANSWER_KEY);
    const rest = fragment.toString();
    window.history.replaceState(
      window.history.state,
      '',
      window.location.pathname + window.location.search + (rest ? `#${rest}` : ''),
    );
    const stored = sessionStorage.getItem(PENDING_KEY);
    sessionStorage.removeItem(PENDING_KEY);
    try {
      const pending = JSON.parse(stored ?? 'null') as Pending | null;
      const answer = JSON.parse(raw) as ConnectAnswer | ConnectDenied;
      if (typeof pending?.state !== 'string' || typeof pending.verifier !== 'string') return undefined;
      if (answer?.state !== pending.state || (answer.type !== 'connected' && answer.type !== 'denied')) return undefined;
      return { answer, pending };
    } catch {
      return undefined;
    }
  }

  /**
   * Connects to a hosted multi-user node as a guest, with no signer: a new random account on every
   * call. Its credentials and its token stay in memory, so a reload makes a new guest; a caller
   * that wants the same guest back keeps the credentials itself.
   */
  async connectAsGuest(hostUrl: string): Promise<Ad4mClient> {
    const base = executorBase(hostUrl);
    const email = `guest-${crypto.randomUUID()}@flux.demo`;
    const password = crypto.randomUUID();

    // A disconnect() while the account is made cancels this sign-in, as it cancels `signIn`.
    const attempt = { cancelled: false, abort: new AbortController() };
    this.attempt = attempt;
    const anonymous = new Ad4mClient(base);
    let token: string;
    try {
      const created = await anonymous.agent.createUser(email, password);
      if (!created.success) throw new Error(created.error || 'Failed to create guest account');
      token = await anonymous.agent.loginUser(email, password);
    } finally {
      anonymous.close();
      if (this.attempt === attempt) this.attempt = undefined;
    }
    if (attempt.cancelled) {
      // The token was issued after the page signed out: revoke it, do not adopt it.
      const late = new Ad4mClient(base, token);
      await late.agent.logout().catch(() => {});
      late.close();
      throw new Error('Guest sign-in was cancelled by a disconnect');
    }
    this.endSession(false);
    this.baseUrl = base;
    this.token = token;
    this.adopt(new Ad4mClient(base, token));
    this.setAuth('authenticated');
    return this.ad4mClient!;
  }

  private app(): ConnectApp {
    const info = this.options.appInfo ?? {};
    return {
      appId: this.options.appId,
      name: info.name ?? document.title,
      description: info.description ?? '',
      ...(info.iconPath ? { iconPath: info.iconPath } : {}),
    };
  }

  private scheduleRenewal(): void {
    clearTimeout(this.renewal);
    const session = this.session;
    if (!session) return;
    const left = session.expiresAt - Date.now() / 1000;
    this.renewal = setTimeout(() => void this.renew(session), Math.max(left - RENEW_LEAD_S, 0) * 1000);
  }

  /** Renews `session`: the executor's challenge, the signer's signature, the executor's new expiry. */
  private async renew(session: Session): Promise<void> {
    if (this.session !== session || !this.ad4mClient) return;
    clearTimeout(this.renewal);
    const client = this.ad4mClient;
    try {
      if (!this.signer) throw new Error('Connect has no signer to renew with');
      const challenge = await client.agent.sessionChallenge();
      const { proof } = await this.signer.renew({
        state: session.state,
        executor: this.baseUrl,
        challenge,
        grantId: session.grantId,
      });
      const renewed = await client.agent.renewSession(proof);
      if (this.session !== session) return;
      session.expiresAt = renewed.expiresAt;
      this.token = renewed.token;
      client.setToken(renewed.token);
      this.scheduleRenewal();
    } catch (e) {
      if (this.session !== session) return;
      if (session.expiresAt - Date.now() / 1000 <= 0) {
        console.warn('[Connect] The session ended; it could not be renewed:', e);
        this.endSession();
        return;
      }
      console.warn('[Connect] Renewing the session failed, trying again:', e);
      // A timer is no click: the browser blocked the Connect window. The app shows a button that calls `renewNow()`.
      if (e instanceof PopupBlocked) this.dispatchEvent(new CustomEvent('renewblocked'));
      this.renewal = setTimeout(() => void this.renew(session), RENEW_RETRY_S * 1000);
    }
  }

  /** Makes `client` the connection. An executor that refuses the token ends the session. */
  private adopt(client: Ad4mClient): void {
    this.ad4mClient?.close();
    this.ad4mClient = client;
    client.onAuthFailed((reason) => {
      if (this.ad4mClient !== client) return;
      console.warn('[Connect] The executor refused the token:', reason);
      this.endSession();
    });
  }

  /** Forgets the session: the token, the client and the timer. */
  private endSession(announce = true): void {
    clearTimeout(this.renewal);
    this.session = undefined;
    this.ad4mClient?.close();
    this.ad4mClient = undefined;
    this.token = '';
    if (announce) this.setAuth('unauthenticated');
  }

  private setAuth(state: AuthStates): void {
    if (this.authState === state) return;
    this.authState = state;
    this.dispatchEvent(new CustomEvent('authstatechange', { detail: state }));
  }
}
