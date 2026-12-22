import { Ad4mClient, CapabilityInput } from '@coasys/ad4m';
import type { ConnectApp, ConnectSigner } from './signer';
import { challengeOf, newVerifier } from './pkce';
import { removeLegacyTokens } from './utils';

export type AuthStates = 'authenticated' | 'unauthenticated';

export type Ad4mConnectOptions = {
  /** The app's id, kept with the grant: letters, digits, `-`, `_` and `.`, at most 64. */
  appId: string;
  capabilities: CapabilityInput[];
  /** What the person is shown of the app. Default: the page's title. */
  appInfo?: { name?: string; description?: string; iconPath?: string };
  /**
   * Has the person's master key sign the web login. The app provides it. Without one, `connect()`
   * refuses; `connectAsGuest` needs none.
   */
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
type Session = { grantId: string; expiresAt: number };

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

  private session?: Session;
  private renewal?: ReturnType<typeof setTimeout>;
  private connecting?: Promise<Ad4mClient>;
  /** The sign-in in flight; `disconnect` cancels it. */
  private attempt?: { cancelled: boolean; abort: AbortController };

  constructor(options: Ad4mConnectOptions) {
    super();
    this.options = options;
    // A token an older version left in storage outlives the tab, and any script reads it.
    removeLegacyTokens();
  }

  /** The executor's port (0 before a connection). */
  get port(): number {
    if (!this.baseUrl) return 0;
    const url = new URL(this.baseUrl);
    return Number(url.port) || (url.protocol === 'https:' ? 443 : 80);
  }

  /** Asks the signer to sign in and answers the client once the person has. */
  connect(): Promise<Ad4mClient> {
    if (!this.connecting) {
      const signingIn: Promise<Ad4mClient> = this.signIn().finally(() => {
        if (this.connecting === signingIn) this.connecting = undefined;
      });
      this.connecting = signingIn;
    }
    return this.connecting;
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
    const signer = this.options.signer;
    if (session && signer?.signOut) {
      try {
        await signer.signOut(session.grantId);
      } catch (e) {
        console.warn('[Connect] The signer was not told of the sign-out:', e);
      }
    }
  }

  private async signIn(): Promise<Ad4mClient> {
    const attempt = { cancelled: false, abort: new AbortController() };
    this.attempt = attempt;
    const cancelled = () => new Error('Sign-in was cancelled by a disconnect');
    try {
      const signer = this.options.signer;
      if (!signer) throw new Error('Connect needs a signer in its options');
      const verifier = newVerifier();
      const codeChallenge = await challengeOf(verifier);
      if (attempt.cancelled) throw cancelled();
      const grant = await signer.connect({
        app: this.app(),
        origin: window.location.origin,
        capabilities: this.options.capabilities,
        codeChallenge,
        signal: attempt.abort.signal,
      });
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
      this.session = { grantId: session.grantId, expiresAt: session.expiresAt };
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
    const client = this.ad4mClient;
    try {
      if (!this.options.signer) throw new Error('Connect has no signer to renew with');
      const challenge = await client.agent.sessionChallenge();
      const { proof } = await this.options.signer.renew({ executor: this.baseUrl, challenge, grantId: session.grantId });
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
