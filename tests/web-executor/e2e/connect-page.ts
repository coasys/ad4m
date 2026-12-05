// A minimal app on ADAM Connect, for the "Run ADAM in this browser" case of `run.mjs`. It
// uses Connect as an app would (`getAd4mConnect`); the test drives Connect's own UI. The web
// executor's assets (worker.js and its Wasm files) sit next to this page: `assetBaseUrl: './'`.

import { getAd4mConnect } from '../../../connect/src/index.ts'

const LOG_LEVEL = new URLSearchParams(location.search).get('log') ?? 'error'

const { core, client } = getAd4mConnect({
  appInfo: { name: 'Connect e2e', description: 'Run ADAM in this browser', url: location.origin },
  capabilities: [{ with: { domain: '*', pointers: ['*'] }, can: ['*'] }],
  webExecutor: { assetBaseUrl: './', logLevel: LOG_LEVEL },
})

let ready = false
client.then(() => { ready = true })

;(globalThis as any).connectE2E = {
  authState: () => core.authState,
  mode: () => core.mode,
  ready: () => ready,
  browserAgent: () => core.browserAgent,
  /** The DID through the client Connect handed to the app. */
  did: async () => (await (await client).agent.status()).did,
  storage: () => core.browserStorage(),
}
document.title = 'connect e2e: ready'
