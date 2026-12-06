// A minimal app on ADAM Connect, for the "Run ADAM in this browser" cases of `run.mjs`. It
// uses Connect as an app would (`getAd4mConnect`); the test drives Connect's own UI. Where the
// web executor's files come from is the `source` query: unset, they sit next to this page
// (`assetBaseUrl: './'`); `package`, Connect's default (the package tarball, which the test
// routes); `cross`, the directory at the `assets` query, on another origin.

import { getAd4mConnect } from '../../../connect/src/index.ts'

const query = new URLSearchParams(location.search)
const LOG_LEVEL = query.get('log') ?? 'error'
const SOURCE = query.get('source')
const assetBaseUrl = SOURCE === 'package' ? undefined : SOURCE === 'cross' ? query.get('assets')! : './'

const { core, client } = getAd4mConnect({
  appInfo: { name: 'Connect e2e', description: 'Run ADAM in this browser', url: location.origin },
  capabilities: [{ with: { domain: '*', pointers: ['*'] }, can: ['*'] }],
  webExecutor: { assetBaseUrl, logLevel: LOG_LEVEL, name: `connect-e2e-${SOURCE ?? 'same'}` },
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
