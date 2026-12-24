# ad4m-connect

**Deprecated.** [Connect](connect.md) (`@coasys/connect`, `connect-lib/`) replaces this package. It is still built and published. Its email sign-in does not work with an executor from this release on, because the executor no longer has the email calls. New apps use `@coasys/connect`.

`@coasys/ad4m-connect` (directory `connect/`) is the browser and Node library that gives an app a connected, authenticated `Ad4mClient`. It finds the executor (local port 12000 by default, a remote URL, or the [web executor](../../executor/web/README.md) in the page's own tab), runs a login flow, keeps the token in `localStorage`, and shows the connection UI. In **embedded mode** a host page sends the executor URL and the token by `postMessage`, and can proxy the socket.

**Why:** Every app needs the same steps: find the executor, get a grant, keep it, and react when the executor refuses it. One library does them. Embedded mode lets a host page own the credential, so an app inside it does not ask the person again.

**Parent:** [TypeScript SDK](README.md)

<details><summary>How it works</summary>

| Mode | Steps | Token kind |
|---|---|---|
| Local executor | `requestCapability()` → person approves in the launcher → `verifyLocalAd4mCode(code)`: the capability-request flow of [App grants](../../access/app-grants.md) | app grant on the main agent |
| Remote, multi-user | `isMultiUser()`; `loginWithPassword`, or `submitEmail` + `verifyEmailCode`, or `createAccount` | user token (managed agent) |
| Guest | `connectAsGuest(hostUrl)`: a guest with an email and password stored for that host in `localStorage` logs in with `user.login`; a new guest gets a random `guest-<uuid>@flux.demo` email and password, `user.create` + `user.login`, and they are stored only after both succeed | user token |
| In this browser | `connectInBrowser()`: lazy-loads `startTabExecutor` (`@coasys/ad4m-executor/browser`, in this repo `web-executor/js/browser.ts`) with the Worker the `assetSource` resolves — the `@coasys/ad4m-executor` package of the build's own commit (baked `AD4M_EXECUTOR_SNAPSHOT`) or version, fetched as a tar+gzip (bounded: size ceilings, validated sizes, length-parsed pax, only the wanted files, no duplicates), every file checked against the sha512 digests the publish job baked into Connect (`AD4M_EXECUTOR_DIGESTS`; a mismatch or a build without them refuses to start), then run from typed blob: URLs. A blob: URL is no base, so the Worker gets each file's URL in `assets` and passes it explicitly (`init({ module_or_path })`, brotli's `init(url)`, a per-language shim blob with the key in its source; `worker-assets.ts`); `webExecutor.assetBaseUrl` overrides with a directory, same-origin straight (unchecked: the app's deploy) or cross-origin the blob way, every file fetched by the page and checked against `webExecutor.integrity` or the baked digests; a failed Worker boot (`tab.leading` rejects) fails the start at once; the live `agent.status` entry is followed, so another tab's create/unlock and a fresh locked leader show up → `createBrowserAgent(passphrase)` (`agent.generate`, then `files.flush`; a failed flush keeps the agent in memory and sets `browserSaveError`) or `unlockBrowserAgent(passphrase)` (`agent.unlock`). `ad4m-mode` = `browser` in `localStorage` (unversioned key; an older `${version}/ad4m-mode` is moved) makes the next `connect()` start it again; `hasStoredBrowserSession()` is the app's read of it | none: the Worker socket is an operator connection, so `capabilities` is the operator's grant (all) and `operator` is true |
| Embedded | wait for `AD4M_CONFIG` from `window.parent`; the origin is checked against `allowedOrigins` when the app sets it, and proxy mode requires it | the parent's token |

1. `connect()` runs the health check and the first authenticated read together. Before the health check passes, the token goes only to the URL where it was last accepted; a new URL gets it after its health check passes.
2. When the executor later refuses the token (`onAuthFailed`), the library discards the token and the state becomes `unauthenticated`.
3. A locked executor (`Executor is locked…`, close 1013) keeps the token.
4. In this browser, the state is `locked` until the agent is created or unlocked, then `authenticated`. `browserAgent.initialized` tells the UI to ask for a new passphrase or for the existing one. The settings view reads `browserStorage()`: the backend (`opfs`, `file-store`, `memory`), `navigator.storage.persisted()` and the tab's role. Picking another option (`leaveBrowser()`) removes `ad4m-mode` and closes the tab's part; the agent stays in the browser's storage.
5. The executor's files come from the `@coasys/ad4m-executor` package (`web-executor/npm/dist/`: `worker.js`, `web_executor_bg.wasm`, `brotli_wasm_bg.wasm`, `ad4m-host-shim.mjs`, `mainnet_seed.json`). A directory of them under `webExecutor.assetBaseUrl` overrides; `pnpm run build:web-executor` writes one to `connect/dist/ad4m-web-executor/`. `capabilities`/`operator` read the grant: browser mode answers the operator's grant (all capabilities, `operator` true — the Worker socket is the operator); a node answers the grant inside the token's JWT and whether the token is no grant at all.

</details>

<details><summary>Where in the code</summary>

- [connect/src/core.ts](../../../../connect/src/core.ts): `Ad4mConnect` (`connect`, `requestCapability`, `verifyLocalAd4mCode`, `loginWithPassword`, `submitEmail`, `verifyEmailCode`, `createAccount`, `connectAsGuest`, `connectInBrowser`, `createBrowserAgent`, `unlockBrowserAgent`, `browserStorage`, `leaveBrowser`, `capabilities`, `operator`, embedded mode).
- [connect/src/browserExecutor.ts](../../../../connect/src/browserExecutor.ts): `startBrowserTab`, `assetSource`, `resolveSeedUrl`, `hasStoredBrowserSession`, `readBrowserStorage`; [connect/scripts/build_web_executor_assets.js](../../../../connect/scripts/build_web_executor_assets.js): the Worker and Wasm files; [connect/scripts/webExecutorPlugin.js](../../../../connect/scripts/webExecutorPlugin.js): resolves `@coasys/ad4m-executor/browser` and bakes `AD4M_EXECUTOR_SNAPSHOT`.
- [connect/src/PostMessageWebSocket.ts](../../../../connect/src/PostMessageWebSocket.ts), [connect/src/PostMessageFetch.ts](../../../../connect/src/PostMessageFetch.ts): the proxy transport.
- [connect/src/web.ts](../../../../connect/src/web.ts), [connect/src/components/](../../../../connect/src/components): the UI.
- [connect/src/services/](../../../../connect/src/services): the hosting index (`fetchUserInfo`, `requestPayment`).
- [docs-src/pages/auth.mdx](../../../../docs-src/pages/auth.mdx), [docs-src/pages/multi-user.mdx](../../../../docs-src/pages/multi-user.mdx).

</details>
