/**
 * The messages between an app's page (this library) and the coasys.id Connect page
 * (`https://<auth domain>/connect`), which the app opens in a popup from the person's click. The
 * page runs top level, never in a frame: browsers partition a frame's storage by the top-level
 * site, and the sealed master key is in the site's own storage. Both sides check the sender's
 * origin and `source`; every message but `ready` carries the sign-in's `state`.
 *
 * Nothing in them is secret: the one-time `code` is useless without the PKCE `codeVerifier`, which
 * never leaves the app's page.
 */
import type { CapabilityInput, SessionChallenge, SignedKeyStatement } from '@coasys/ad4m';
import type { ConnectApp } from './signer';

/** Site to app: the page has loaded and listens. The app sends its first message after this. */
export type ConnectReady = { type: 'ready' };

/** App to site: sign this page in. `origin` is the page's own (the site trusts the event's). */
export type ConnectRequest = {
  type: 'connect';
  app: ConnectApp;
  origin: string;
  capabilities: CapabilityInput[];
  state: string;
  /** `base64url(SHA-256(codeVerifier))`, the PKCE S256 challenge the login statement is bound to. */
  codeChallenge: string;
  /** The executor the app signed in to last: the site signs there without a picker when it can. */
  host?: string;
};

/** Site to app: the person chose a device and the executor answered a one-time code. */
export type ConnectAnswer = {
  type: 'connected';
  state: string;
  /** The URL of the executor the code is for (`https://host[:port]`, or `ws(s)://`). */
  executor: string;
  code: string;
  /** The person's `did:scid` identity. */
  did: string;
};

/** App to site: sign a renewal of grant `grantId`, for the challenge the executor gave the app. */
export type ConnectRenew = {
  type: 'renew';
  state: string;
  /** The URL of the executor, as `ConnectAnswer.executor`. */
  executor: string;
  /** The executor's `user.sessionChallenge` answer (its `executor` is the executor's DID). */
  challenge: SessionChallenge;
  grantId: string;
};

/** Site to app: the `renew` statement, signed by the master key. The app sends it on. */
export type ConnectRenewed = {
  type: 'renewed';
  state: string;
  proof: SignedKeyStatement;
};

/** Site to app: the site will not sign this page in (or renew), with its reason. */
export type ConnectDenied = {
  type: 'denied';
  state: string;
  reason: string;
};

export type ToSite = ConnectRequest | ConnectRenew;
export type FromSite = ConnectReady | ConnectAnswer | ConnectRenewed | ConnectDenied;

/** The normalised origin (`scheme://host[:port]`) of `url`, for comparing with `event.origin`. */
export function originOf(url: string): string {
  const origin = new URL(url).origin;
  if (origin === 'null') throw new Error(`${url} has no origin`);
  return origin;
}

/**
 * Whether `event` is a message of the site's window `source` on `origin`. A page that is not the
 * popup, or the site's origin served by another window, is refused.
 */
export function isSiteMessage(event: MessageEvent, origin: string, source: unknown): boolean {
  return event.origin === origin && event.source === source && typeof event.data?.type === 'string';
}

/** The fragment key the site's top-level redirect carries its answer under. */
export const ANSWER_KEY = 'coasys-connect';
