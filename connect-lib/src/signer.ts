/**
 * The signer: whoever has the person's master key sign the web login, because that key (on the
 * coasys.id site) is not in this library and no device key is ever in a browser. By default the
 * library builds a `PopupSigner` for its `authDomain`; an app may pass its own. The library makes
 * the PKCE verifier and challenge, redeems the one-time code and renews the session; the signer
 * asks the person and has the master key sign the web login statements the executor checks.
 *
 * Nothing the signer returns is secret: the one-time `code` is useless without the PKCE
 * `codeVerifier`, which never leaves the library.
 */
import type { CapabilityInput, SessionChallenge, SignedKeyStatement } from '@coasys/ad4m';

/** What the person is shown of the app. The executor keeps the page's origin with the grant. */
export type ConnectApp = {
  appId: string;
  name: string;
  description: string;
  iconPath?: string;
};

/** What the library asks the signer to sign in: this page, with these capabilities. */
export type SignInRequest = {
  app: ConnectApp;
  /** The page's own origin. */
  origin: string;
  capabilities: CapabilityInput[];
  /** Ties the answer to this sign-in; the signer sends it back with the answer. */
  state: string;
  /** `base64url(SHA-256(codeVerifier))`, the PKCE S256 challenge the login statement is bound to. */
  codeChallenge: string;
  /** The executor the library signed in to last (`ConnectGrant.executor`): sign there without asking. */
  host?: string;
  /** Aborted when the app calls `disconnect()` during the sign-in: stop asking the person. */
  signal: AbortSignal;
};

/** What the signer answers once the person chose a device and the executor gave a one-time code. */
export type ConnectGrant = {
  /** The URL of the executor the code is for (`https://host[:port]`, or `ws(s)://`). */
  executor: string;
  code: string;
  /** The person's `did:scid` identity. */
  did: string;
};

/** What the library asks the signer to sign for a renewal of grant `grantId`. */
export type RenewRequest = {
  /** The `state` of the sign-in that made the grant. */
  state: string;
  /** The URL of the executor, as `ConnectGrant.executor`. */
  executor: string;
  /** The executor's `user.sessionChallenge` answer (its `executor` is the executor's DID). */
  challenge: SessionChallenge;
  grantId: string;
};

/** The `renew` statement, signed by the master key. The library sends it to the executor. */
export type RenewProof = {
  proof: SignedKeyStatement;
};

/**
 * The operations the app provides. A refusal (the person cancelled, the key is gone) is a
 * rejected promise with the reason as its message.
 */
export interface ConnectSigner {
  /**
   * Called by `connect()` and `renewNow()` synchronously, inside the person's click, before any
   * await: a signer that opens a window must open it here, or the browser blocks it.
   */
  begin?(): void;
  /** Signs this page in; resolves with the executor, its one-time code and the person's DID. */
  connect(request: SignInRequest): Promise<ConnectGrant>;
  /** Signs a renewal of the session. It answers without the person when it can. */
  renew(request: RenewRequest): Promise<RenewProof>;
  /** The person signed out of this app: forget the session. Optional; its failure is only logged. */
  signOut?(grantId: string): Promise<void>;
  /**
   * The URL of a top-level page that signs this page in and sends the person back to `returnUrl`
   * with the answer in the fragment. The library goes there when `connect` fails with
   * `PopupBlocked`. Optional: without it the failure reaches the app.
   */
  redirectUrl?(request: Omit<SignInRequest, 'signal'>, returnUrl: string): string;
}
