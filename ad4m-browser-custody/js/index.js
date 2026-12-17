// `@coasys/browser-custody`: a browser as a linked device of a person's identity.
//
//   import { openDeviceKey } from '@coasys/browser-custody';
//   const deviceKey = await openDeviceKey({ storeUrl: 'https://identity.example', storeKeys: ['z6Mk…'] });
//   await deviceKey.create();                      // once: the device key and the enc key
//   await deviceKey.join({ link, hint: 'Chrome' }); // an offer link a holder showed
//
// `deviceKey` has the shape of the phone's `DeviceKey` plugin (the part a linked device has).
// The browser keeps no master key: nothing here makes, restores or rotates an identity, or takes,
// asks for or sends the master key.

import initWasm, { BrowserCustody } from './browser_custody.js';
import { idbStorage } from './storage.js';
import { webCryptoSealer } from './sealer.js';

export { BrowserCustody, idbStorage, webCryptoSealer };

let loading;

/**
 * Loads the wasm module, once. `openDeviceKey` calls it, so an app calls it only to hand over the
 * module itself (bytes, a `Response`, a `WebAssembly.Module` or a URL) instead of having the
 * package fetch `browser_custody_bg.wasm` beside this file.
 *
 * @param {RequestInfo | URL | Response | BufferSource | WebAssembly.Module} [module]
 */
export function init(module) {
  loading ??= initWasm(module === undefined ? undefined : { module_or_path: module });
  return loading;
}

/**
 * The device key, shaped as the phone's `DeviceKey` plugin.
 *
 * @param {import('./index').BrowserCustody} custody
 */
export function deviceKeyPlugin(custody) {
  return {
    pageReady: async () => ({ ready: true }),
    status: async () => custody.status(),
    create: () => custody.create(),
    join: ({ link, hint }) => custody.join(link, hint),
    waitJoined: async (options) => ({ progress: await custody.waitJoined(options?.seconds) }),
    cancelJoin: () => custody.cancelJoin(),
    signSession: async (request) => custody.signSession(request),
    identityStatus: () => custody.identityStatus(),
    devices: async () => ({ devices: await custody.devices() }),
  };
}

/**
 * Opens the browser's key file and returns the plugin. Makes no key: call `create()` for that.
 *
 * @param {import('./index').DeviceKeyConfig} config
 */
export async function openDeviceKey(config) {
  await init(config.wasm);
  const custody = await BrowserCustody.open({
    storeUrl: config.storeUrl,
    storeKeys: config.storeKeys,
    storage: config.storage ?? idbStorage(),
    sealer: config.sealer ?? (await webCryptoSealer()),
    fetch: config.fetch,
  });
  return deviceKeyPlugin(custody);
}
