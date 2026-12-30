/**
 * The signer that talks to the coasys.id Connect page in a popup. The app's click opens
 * `{authDomain}/connect` (`begin`, synchronously, or the browser blocks it); the page answers
 * `ready`; the library posts the request to the auth origin only and takes the answer from that
 * origin and that popup only (`isSiteMessage`). A blocked popup is `PopupBlocked`; the core then
 * goes to the page top level (`redirectUrl`).
 */
import type { SignedKeyStatement } from '@coasys/ad4m';
import { isSiteMessage, originOf } from './messages';
import type { FromSite, ToSite } from './messages';
import type { ConnectGrant, ConnectSigner, RenewProof, RenewRequest, SignInRequest } from './signer';

/** The browser refused to open the Connect window (no click, or a popup blocker). */
export class PopupBlocked extends Error {
  constructor() {
    super('The browser blocked the Connect window');
    this.name = 'PopupBlocked';
  }
}

/** How long the popup may take to load and say `ready`. */
const READY_TIMEOUT_MS = 30_000;
/** How often an open popup is checked for being closed by the person. */
const CLOSED_POLL_MS = 500;
const WINDOW_NAME = 'coasys-connect';
const WINDOW_FEATURES = 'popup,width=480,height=720';

/** The auth domain as an origin: `coasys.id` is `https://coasys.id`; a full URL keeps its scheme. */
export function authOrigin(authDomain: string): string {
  return originOf(/^[a-z][a-z0-9+.-]*:\/\//i.test(authDomain) ? authDomain : `https://${authDomain}`);
}

/** The open popup and what it said, from the moment it opened (a fast `ready` is not missed). */
class Channel {
  private readonly ready: Promise<void>;
  private waiting?: { message: ToSite; resolve: (message: FromSite) => void };
  private readonly listener: (event: MessageEvent) => void;

  constructor(
    readonly popup: Window,
    private readonly origin: string,
  ) {
    let ready!: () => void;
    this.ready = new Promise((resolve) => (ready = resolve));
    this.listener = (event) => {
      if (!isSiteMessage(event, this.origin, this.popup)) return;
      const message = event.data as FromSite;
      if (message.type === 'ready') {
        // A reload or a navigation of the popup says `ready` again: the open request goes again.
        if (this.waiting) this.popup.postMessage(this.waiting.message, this.origin);
        return ready();
      }
      if (this.waiting && 'state' in message && message.state === this.waiting.message.state) {
        this.waiting.resolve(message);
      }
    };
    window.addEventListener('message', this.listener);
  }

  /**
   * Posts `message` once the page is ready, and again on each later `ready` of the popup, and
   * answers its reply for `message.state`.
   */
  async ask(message: ToSite, signal?: AbortSignal): Promise<FromSite> {
    await this.until(this.ready, signal, READY_TIMEOUT_MS, 'The Connect page did not load');
    const answer = new Promise<FromSite>((resolve) => (this.waiting = { message, resolve }));
    this.popup.postMessage(message, this.origin);
    return this.until(answer, signal);
  }

  close(): void {
    window.removeEventListener('message', this.listener);
    if (!this.popup.closed) this.popup.close();
  }

  /** `promise`, unless the person closes the popup, the app aborts or `timeoutMs` pass first. */
  private until<T>(promise: Promise<T>, signal?: AbortSignal, timeoutMs?: number, timeoutMessage = ''): Promise<T> {
    return new Promise<T>((resolve, reject) => {
      let poll: ReturnType<typeof setInterval> | undefined;
      let timer: ReturnType<typeof setTimeout> | undefined;
      const finish = () => {
        clearInterval(poll);
        clearTimeout(timer);
        signal?.removeEventListener('abort', onAbort);
      };
      const fail = (error: Error) => {
        finish();
        reject(error);
      };
      const onAbort = () => fail(new Error('Sign-in was cancelled'));
      if (signal?.aborted) return onAbort();
      signal?.addEventListener('abort', onAbort);
      poll = setInterval(() => {
        if (this.popup.closed) fail(new Error('The Connect window was closed'));
      }, CLOSED_POLL_MS);
      if (timeoutMs) timer = setTimeout(() => fail(new Error(timeoutMessage)), timeoutMs);
      promise.then(
        (value) => {
          finish();
          resolve(value);
        },
        fail,
      );
    });
  }
}

export class PopupSigner implements ConnectSigner {
  private readonly origin: string;
  private channel?: Channel;

  /**
   * @param authDomain the coasys.id site: a host (`coasys.id`) or an origin (`http://localhost:5173`)
   * @param appId the app's id, in the popup's URL so the page can show which app asks
   */
  constructor(
    authDomain: string,
    private readonly appId: string,
    private readonly opener: Pick<Window, 'open'> = window,
  ) {
    this.origin = authOrigin(authDomain);
  }

  /** Opens the popup, or keeps the one still open. A blocked popup leaves none. */
  begin(): void {
    if (this.channel && !this.channel.popup.closed) return;
    this.channel?.close();
    this.channel = undefined;
    const popup = this.opener.open(
      `${this.origin}/connect?appId=${encodeURIComponent(this.appId)}`,
      WINDOW_NAME,
      WINDOW_FEATURES,
    );
    if (popup) this.channel = new Channel(popup, this.origin);
  }

  async connect(request: SignInRequest): Promise<ConnectGrant> {
    const { signal, ...rest } = request;
    const answer = await this.exchange({ type: 'connect', ...rest }, signal);
    if (answer.type !== 'connected') throw new Error('The Connect page answered a sign-in with ' + answer.type);
    return { executor: answer.executor, code: answer.code, did: answer.did };
  }

  async renew(request: RenewRequest): Promise<RenewProof> {
    const { state, executor, challenge, grantId } = request;
    const answer = await this.exchange({ type: 'renew', state, executor, challenge, grantId });
    if (answer.type !== 'renewed') throw new Error('The Connect page answered a renewal with ' + answer.type);
    return { proof: answer.proof as SignedKeyStatement };
  }

  redirectUrl(request: Omit<SignInRequest, 'signal'>, returnUrl: string): string {
    const query = new URLSearchParams({
      appId: request.app.appId,
      name: request.app.name,
      description: request.app.description,
      origin: request.origin,
      capabilities: JSON.stringify(request.capabilities),
      state: request.state,
      codeChallenge: request.codeChallenge,
      return: returnUrl,
    });
    if (request.app.iconPath) query.set('iconPath', request.app.iconPath);
    if (request.host) query.set('host', request.host);
    return `${this.origin}/connect?${query}`;
  }

  /** One request and its answer in the popup; the popup closes after it, answered or not. */
  private async exchange(message: ToSite, signal?: AbortSignal): Promise<FromSite> {
    if (!this.channel || this.channel.popup.closed) this.begin();
    const channel = this.channel;
    if (!channel) throw new PopupBlocked();
    try {
      const answer = await channel.ask(message, signal);
      if (answer.type === 'denied') throw new Error(answer.reason);
      return answer;
    } finally {
      channel.close();
      if (this.channel === channel) this.channel = undefined;
    }
  }
}
