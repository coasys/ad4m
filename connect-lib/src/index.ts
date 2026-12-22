import { Ad4mClient } from '@coasys/ad4m';
import Ad4mConnect, { Ad4mConnectOptions } from './core';

export { Ad4mConnect };
export type { Ad4mConnectOptions, AuthStates } from './core';
export type {
  ConnectApp,
  ConnectGrant,
  ConnectRequest,
  ConnectSigner,
  RenewProof,
  RenewRequest,
} from './signer';
export { isEmbedded } from './utils';
/**
 * Asks the app's signer to sign in and returns the core at once and the client as a promise, so
 * listeners can be attached before the person has signed in.
 *
 * @example
 * ```typescript
 * const { core, client } = getAd4mConnect({
 *   appId: 'coasys-app',
 *   signer, // the app's own ConnectSigner: it has the master key sign the web login
 *   capabilities: [{ with: { domain: '*', pointers: ['*'] }, can: ['*'] }],
 * });
 * core.addEventListener('authstatechange', (e) => console.log((e as CustomEvent).detail));
 * const ad4mClient = await client;
 * ```
 */
export function getAd4mConnect(options: Ad4mConnectOptions): { core: Ad4mConnect; client: Promise<Ad4mClient> } {
  const core = new Ad4mConnect(options);
  return { core, client: core.connect() };
}
