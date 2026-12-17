import { BrowserCustody } from './browser_custody';

export { BrowserCustody };

/** The browser's two public keys. */
export interface DevicePublic {
  /** The Ed25519 device key, `z6Mk…`: what signs. */
  sign: string;
  /** The X25519 enc key, `z6LS…`: what a holder seals to. */
  enc: string;
  /** `did:key:` of the device key. */
  didKey: string;
}

/** `software`: the sealing key is a non-extractable WebCrypto key, not secure hardware. `none` until the keys are made. */
export type KeyProtection = 'software' | 'none';

export interface DeviceIdentity {
  scid: string;
  /** `did:scid:coasys:1:<scid>`. */
  did: string;
  /** The log entry that added this browser, when the store said. */
  seq: number | null;
}

export interface PendingClaim {
  did: string;
  offerId: string;
  store: string;
  /** The code the holder shows too: the person checks the two match. */
  matchCode: string;
}

export interface DeviceKeyStatus {
  keys: DevicePublic | null;
  identity: DeviceIdentity | null;
  pending: PendingClaim | null;
  protection: KeyProtection;
}

export type ClaimProgress =
  | { state: 'waiting'; detail: string }
  | { state: 'joined'; did: string; scid: string; seq: number | null }
  | { state: 'ended'; reason: string };

export interface SessionSignRequest {
  purpose: 'login' | 'renew';
  /** The executor's DID, from `user.sessionChallenge`. */
  executor: string;
  /** The URL this app dials: the statement's audience is its origin. */
  url: string;
  /** From `user.sessionChallenge`: 43 characters of unpadded base64url. */
  challenge: string;
  /** The grant a `renew` renews; a `login` names none. */
  grant?: string;
}

export interface SignedSessionStatement {
  statement: {
    v: 1;
    purpose: 'login' | 'renew';
    scid: string;
    key: string;
    executor: string;
    audience: string;
    challenge: string;
    client: { kind: 'native' };
    grant?: string;
    issuedAt: number;
  };
  /** Multibase (`z…`) Ed25519 signature over the statement. */
  sig: string;
}

/**
 * A refusal: the Rust error's variant as `code`. `NoKeys`, `KeysExist`, `NoIdentity`,
 * `AlreadyJoined`, `NoClaim`, `Sealer` (the sealing key refused), `Mismatch` (the stored seeds are
 * not this key file's), `Damaged`, `Invalid`, `Io` (IndexedDB refused), `Unavailable` (the store
 * did not answer), `Refused` (the store said no), `Ended` (the offer is over).
 */
export interface DeviceKeyError extends Error {
  code?: string;
}

export interface BrowserIdentityView {
  did: string;
  /** This browser's id in the log (`d3`); `null` before the store lists it. */
  keyId: string | null;
  fingerprint: string;
  /** The log entry that revoked this browser, when one did. */
  revoked: number | null;
  /** Always `null`: a browser keeps no master key. */
  masterIndex: null;
  protection: string;
  store: string;
  /** The log's head seq. */
  head: number | null;
  /** Always `false`. */
  biometrics: boolean;
}

export interface DeviceView {
  keyId: string;
  fingerprint: string;
  name: string;
  /** `phone-app`, `desktop-app`, `browser`, …; `null` when the record does not say. */
  kind: string | null;
  addedSeq: number;
  revokedSeq: number | null;
  thisDevice: boolean;
  holdsMaster: 'yes' | 'offered' | 'no';
  masterIndex: number | null;
  mayKeepMaster: boolean;
  bot: boolean;
}

/** The phone's `DeviceKey` plugin, the methods a linked device has. */
export interface DeviceKeyPlugin {
  /** Always `{ ready: true }`: a page needs no gate here. */
  pageReady(): Promise<{ ready: boolean }>;
  status(): Promise<DeviceKeyStatus>;
  /** Makes the two keys. Refuses (`KeysExist`) when the browser has them already. */
  create(): Promise<DevicePublic & { protection: KeyProtection }>;
  /** Claims the offer in `link` (an offer link, or the `coasys:offer:1:` string) and posts the claim to its store. */
  join(options: { link: string; hint?: string }): Promise<{ did: string; matchCode: string; progress: ClaimProgress }>;
  /** Asks the store how the pending claim stands, for up to `seconds` (60 by default). */
  waitJoined(options?: { seconds?: number }): Promise<{ progress: ClaimProgress }>;
  /** Drops the pending claim; nothing pending is no error, and a joined identity is never touched. */
  cancelJoin(): Promise<Record<string, never>>;
  signSession(request: SessionSignRequest): Promise<SignedSessionStatement>;
  identityStatus(): Promise<BrowserIdentityView>;
  devices(): Promise<{ devices: DeviceView[] }>;
}

/** The two JavaScript ports the key file and its sealing need. */
export interface StoragePort {
  get(key: string): Promise<Uint8Array | null>;
  put(key: string, value: Uint8Array): Promise<void>;
}
export interface SealerPort {
  seal(label: string, plain: Uint8Array): Promise<Uint8Array>;
  open(label: string, sealed: Uint8Array): Promise<Uint8Array>;
}

export interface DeviceKeyConfig {
  /** The identity store's base URL. It must answer this page's origin with CORS headers. */
  storeUrl: string;
  /** The store's pinned keys (the multibase part of its `did:key`), as the offer's store shows them. */
  storeKeys: string[];
  /** Defaults to IndexedDB (`idbStorage()`). */
  storage?: StoragePort;
  /** Defaults to a non-extractable WebCrypto AES-GCM key in IndexedDB (`webCryptoSealer()`). */
  sealer?: SealerPort;
  /** Defaults to the global `fetch`. */
  fetch?: typeof fetch;
  /** The wasm module, when the app serves it itself (see `init`). */
  wasm?: RequestInfo | URL | Response | BufferSource | WebAssembly.Module;
}

/** Loads the wasm module, once. `openDeviceKey` calls it. */
export function init(module?: DeviceKeyConfig['wasm']): Promise<unknown>;
export function openDeviceKey(config: DeviceKeyConfig): Promise<DeviceKeyPlugin>;
export function deviceKeyPlugin(custody: BrowserCustody): DeviceKeyPlugin;
export function idbStorage(name?: string, factory?: IDBFactory): StoragePort;
export function webCryptoSealer(
  name?: string,
  env?: { indexedDB?: IDBFactory; crypto?: Crypto },
): Promise<SealerPort>;
