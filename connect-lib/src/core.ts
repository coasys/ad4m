import { Ad4mClient, CapabilityInput } from '@coasys/ad4m';
import {
  ConnectAnswer,
  ConnectApp,
  ConnectRenewed,
  FromFrame,
  ToFrame,
  isFrameMessage,
  originOf,
} from './messages';
import { challengeOf, newState, newVerifier } from './pkce';
import { removeLegacyTokens } from './utils';

export type AuthStates = 'authenticated' | 'unauthenticated';

/** Where the app's services are. Only the auth domain is read here; the frame owns the rest. */
export type AppEndpoints = {
  /** `https://coasys.id` or `https://staging.coasys.id`, or a test's own. */
  authDomain: string;
  platform?: string;
  store?: string;
};

export type Ad4mConnectOptions = {
  /** The app's id, kept with the grant: letters, digits, `-`, `_` and `.`, at most 64. */
  appId: string;
  endpoints: AppEndpoints;
  capabilities: CapabilityInput[];
  /** What the frame shows of the app. Default: the page's title. */
  appInfo?: { name?: string; description?: string; iconPath?: string };
};

/** The frame answers `ready` this soon after it loads, or it is not the Connect frame. */
const FRAME_READY_MS = 30_000;
/** A renewal's frame signs without the person: it answers at once. */
const RENEW_REPLY_MS = 30_000;
/** The session is renewed this long before it ends. */
const RENEW_LEAD_S = 300;
/** A failed renewal is tried again this often until the session ends. */
const RENEW_RETRY_S = 30;

/** An open iframe of the Connect frame. */
type Frame = {
  window: Window;
  ready: Promise<void>;
  closed(): boolean;
  hide(): void;
  close(): void;
};

/** The host of a visible frame: the whole viewport, above everything, never transparent or moved. */
const COVER: [string, string][] = [
  ['all', 'initial'],
  ['display', 'block'],
  ['position', 'fixed'],
  ['inset', '0'],
  ['width', '100%'],
  ['height', '100%'],
  ['margin', '0'],
  ['padding', '0'],
  ['border', '0'],
  ['z-index', '2147483647'],
  ['opacity', '1'],
  ['visibility', 'visible'],
  ['transform', 'none'],
  ['filter', 'none'],
  ['clip-path', 'none'],
  ['mask', 'none'],
  ['pointer-events', 'auto'],
  ['color-scheme', 'normal'],
];
/** The host of a hidden frame, which only signs. */
const HIDDEN: [string, string][] = [['all', 'initial'], ['display', 'none']];

/**
 * Keeps `styles` on `host` as inline `!important` declarations (they beat the page's own rules,
 * `!important` ones included), and puts them back when the page changes the host's attributes.
 * The returned function sets the styles to enforce from then on.
 *
 * The declarations are compared as the browser serialises them, never one property at a time:
 * `all` reads back as `''` once any longhand differs from `initial`, so a per-property check would
 * rewrite on every pass, and each write wakes the observer again, a loop that freezes the page.
 */
function enforce(host: HTMLElement, initial: [string, string][]): (styles: [string, string][]) => void {
  let expected = '';
  const declare = (styles: [string, string][]) => {
    const probe = document.createElement('div');
    for (const [name, value] of styles) probe.style.setProperty(name, value, 'important');
    expected = probe.style.cssText;
  };
  const apply = () => {
    host.removeAttribute('class');
    host.removeAttribute('hidden');
    if (host.style.cssText !== expected) host.style.cssText = expected;
  };
  declare(initial);
  apply();
  new MutationObserver(apply).observe(host, { attributes: true, attributeFilter: ['style', 'class', 'hidden'] });
  return (next) => {
    declare(next);
    apply();
  };
}

function openFrame(url: string, origin: string, visible: boolean): Frame {
  // The iframe sits in a closed shadow root: the embedding page cannot query it, restyle it or
  // reach into it. It is not sandboxed: the frame needs its own origin's storage and WebCrypto.
  // The host element is the page's to touch, so its style is enforced and its removal ends the frame.
  const host = document.createElement('div');
  const root = host.attachShadow({ mode: 'closed' });
  const element = document.createElement('iframe');
  element.src = url;
  element.title = 'Coasys Connect';
  // The frame draws its own backdrop and dialog.
  Object.assign(element.style, { display: 'block', width: '100%', height: '100%', border: '0', colorScheme: 'normal' });
  const style = enforce(host, visible ? COVER : HIDDEN);
  document.body.appendChild(host);
  root.appendChild(element);
  const frameWindow = element.contentWindow;
  if (!frameWindow) {
    host.remove();
    throw new Error('The Connect frame did not open');
  }
  const ready = new Promise<void>((resolve, reject) => {
    const onMessage = (event: MessageEvent) => {
      if (isFrameMessage(event, origin, frameWindow) && event.data.type === 'ready') {
        clearTimeout(timer);
        window.removeEventListener('message', onMessage);
        resolve();
      }
    };
    const timer = setTimeout(() => {
      window.removeEventListener('message', onMessage);
      reject(new Error('The Connect frame did not answer'));
    }, FRAME_READY_MS);
    window.addEventListener('message', onMessage);
  });
  // `exchange` awaits it and reports; a frame nobody waits on needs no second report.
  ready.catch(() => {});
  return {
    window: frameWindow,
    ready,
    closed: () => !element.isConnected,
    hide: () => style(HIDDEN),
    close: () => host.remove(),
  };
}

/** The executor's HTTP base for the URL the frame names; anything but http(s) and ws(s) is refused. */
function executorBase(url: string): string {
  const parsed = new URL(url);
  if (!['http:', 'https:', 'ws:', 'wss:'].includes(parsed.protocol)) {
    throw new Error(`${url} is not an executor URL`);
  }
  return `${parsed.protocol === 'ws:' ? 'http:' : parsed.protocol === 'wss:' ? 'https:' : parsed.protocol}//${parsed.host}`;
}

/** The session this page holds: what a renewal and a sign-out name to the frame. */
type Session = { state: string; grantId: string; expiresAt: number };

/**
 * The app's side of Coasys Connect: it opens the frame on the auth domain, where the person
 * picks one of their devices and the browser key signs the login; it redeems the one-time code
 * the frame answers with the PKCE verifier that never left this page, and keeps the session (one
 * hour) fresh through the frame. The token lives in this object's memory, never in storage.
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

  private readonly authUrl: string;
  private readonly authOrigin: string;
  private session?: Session;
  private frame?: Frame;
  private renewal?: ReturnType<typeof setTimeout>;
  private connecting?: Promise<Ad4mClient>;
  /** The sign-in in flight; `disconnect` cancels it. */
  private attempt?: { cancelled: boolean; frame?: Frame };

  constructor(options: Ad4mConnectOptions) {
    super();
    this.options = options;
    this.authOrigin = originOf(options.endpoints.authDomain);
    this.authUrl = `${this.authOrigin}/connect`;
    // A token an older version left in storage outlives the tab, and any script reads it.
    removeLegacyTokens();
  }

  /** The executor's port (0 before a connection). */
  get port(): number {
    if (!this.baseUrl) return 0;
    const url = new URL(this.baseUrl);
    return Number(url.port) || (url.protocol === 'https:' ? 443 : 80);
  }

  /** Opens the Connect frame and answers the client once the person has signed in. */
  connect(): Promise<Ad4mClient> {
    this.connecting ??= this.signIn().finally(() => {
      this.connecting = undefined;
    });
    return this.connecting;
  }

  /** Ends the session: the executor revokes the token, the frame forgets this page. */
  async disconnect(): Promise<void> {
    // A sign-in still waiting for the frame or the code is not this page's yet: end it.
    if (this.attempt) {
      this.attempt.cancelled = true;
      this.attempt.frame?.close();
      this.attempt = undefined;
    }
    const { session, ad4mClient: client } = this;
    // Every authenticated client revokes its grant, a guest's too; only the frame knows web sessions.
    if (client) await client.agent.logout().catch(() => {});
    if (session) {
      try {
        const frame = await this.sessionFrame();
        frame.window.postMessage({ type: 'sign-out', state: session.state } satisfies ToFrame, this.authOrigin);
      } catch (e) {
        console.warn('[Connect] The frame was not told of the sign-out:', e);
      }
    }
    this.endSession();
  }

  private async signIn(): Promise<Ad4mClient> {
    const attempt: { cancelled: boolean; frame?: Frame } = { cancelled: false };
    this.attempt = attempt;
    const cancelled = () => new Error('Sign-in was cancelled by a disconnect');
    try {
      const state = newState();
      const verifier = newVerifier();
      const codeChallenge = await challengeOf(verifier);
      if (attempt.cancelled) throw cancelled();
      const frame = openFrame(this.authUrl, this.authOrigin, true);
      attempt.frame = frame;
      try {
        const answer = await this.exchange<ConnectAnswer>(
          frame,
          {
            type: 'connect',
            app: this.app(),
            origin: window.location.origin,
            capabilities: this.options.capabilities,
            state,
            codeChallenge,
          },
          'connected',
        );
        if (attempt.cancelled) throw cancelled();
        if (![answer.executor, answer.code].every((v) => typeof v === 'string' && v)) {
          throw new Error('The Connect frame answered without an executor or a code');
        }
        const base = executorBase(answer.executor);
        const anonymous = new Ad4mClient(base);
        const session = await anonymous.agent.redeemCode(answer.code, verifier).finally(() => anonymous.close());
        if (attempt.cancelled) {
          // The grant was issued after the page signed out: revoke it, do not adopt it.
          const late = new Ad4mClient(base, session.token);
          await late.agent.logout().catch(() => {});
          late.close();
          throw cancelled();
        }

        this.endSession(false);
        this.session = { state, grantId: session.grantId, expiresAt: session.expiresAt };
        this.baseUrl = base;
        this.token = session.token;
        this.adopt(new Ad4mClient(base, session.token));
        frame.hide();
        this.frame = frame;
        this.scheduleRenewal();
        this.setAuth('authenticated');
        return this.ad4mClient!;
      } catch (e) {
        frame.close();
        throw e;
      }
    } finally {
      if (this.attempt === attempt) this.attempt = undefined;
    }
  }

  /**
   * Connects to a hosted multi-user node as a guest, with no frame: a new random account on every
   * call. Its credentials and its token stay in memory, so a reload makes a new guest; a caller
   * that wants the same guest back keeps the credentials itself.
   */
  async connectAsGuest(hostUrl: string): Promise<Ad4mClient> {
    const base = executorBase(hostUrl);
    const email = `guest-${crypto.randomUUID()}@flux.demo`;
    const password = crypto.randomUUID();

    const anonymous = new Ad4mClient(base);
    let token: string;
    try {
      const created = await anonymous.agent.createUser(email, password);
      if (!created.success) throw new Error(created.error || 'Failed to create guest account');
      token = await anonymous.agent.loginUser(email, password);
    } finally {
      anonymous.close();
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

  /** Posts `request` to `frame` once it is ready and answers the frame's `reply` for its state. */
  private async exchange<T extends FromFrame>(
    frame: Frame,
    request: ToFrame,
    reply: T['type'],
    timeoutMs?: number,
  ): Promise<T> {
    await frame.ready;
    return new Promise<T>((resolve, reject) => {
      let timer: ReturnType<typeof setTimeout> | undefined;
      const watch = setInterval(() => {
        if (frame.closed()) settle(() => reject(new Error('The Connect window was closed')));
      }, 500);
      const settle = (done: () => void) => {
        clearTimeout(timer);
        clearInterval(watch);
        window.removeEventListener('message', onMessage);
        done();
      };
      // A message from another window or origin, or for another state, is not for this exchange.
      const onMessage = (event: MessageEvent) => {
        if (!isFrameMessage(event, this.authOrigin, frame.window)) return;
        const message = event.data as FromFrame;
        if (!('state' in message) || message.state !== request.state) return;
        if (message.type === 'denied') {
          settle(() => reject(new Error(`Connect refused: ${message.reason}`)));
        } else if (message.type === reply) {
          settle(() => resolve(message as T));
        }
      };
      window.addEventListener('message', onMessage);
      if (timeoutMs) {
        timer = setTimeout(() => settle(() => reject(new Error('The Connect frame did not answer'))), timeoutMs);
      }
      frame.window.postMessage(request, this.authOrigin);
    });
  }

  /** The hidden frame this session renews through; a new one when it is gone or never became ready. */
  private async sessionFrame(): Promise<Frame> {
    if (!this.frame || this.frame.closed()) {
      this.frame = openFrame(this.authUrl, this.authOrigin, false);
    }
    const frame = this.frame;
    try {
      await frame.ready;
    } catch (e) {
      // A frame that missed its `ready` is not tried again: the next renewal opens a new one.
      frame.close();
      if (this.frame === frame) this.frame = undefined;
      throw e;
    }
    return frame;
  }

  private scheduleRenewal(): void {
    clearTimeout(this.renewal);
    const session = this.session;
    if (!session) return;
    const left = session.expiresAt - Date.now() / 1000;
    this.renewal = setTimeout(() => void this.renew(session), Math.max(left - RENEW_LEAD_S, 0) * 1000);
  }

  /** Renews `session`: the executor's challenge, the frame's signature, the executor's new expiry. */
  private async renew(session: Session): Promise<void> {
    if (this.session !== session || !this.ad4mClient) return;
    const client = this.ad4mClient;
    try {
      const frame = await this.sessionFrame();
      const challenge = await client.agent.sessionChallenge();
      const answer = await this.exchange<ConnectRenewed>(
        frame,
        { type: 'renew', state: session.state, executor: this.baseUrl, challenge, grantId: session.grantId },
        'renewed',
        RENEW_REPLY_MS,
      );
      const renewed = await client.agent.renewSession(answer.proof);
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

  /** Forgets the session: the token, the client, the timer and the frame. */
  private endSession(announce = true): void {
    clearTimeout(this.renewal);
    this.frame?.close();
    this.frame = undefined;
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
