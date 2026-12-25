# AD4M Connection Library and Authentication Wizard

> **Deprecated.** This package, `@coasys/ad4m-connect`, is deprecated.
> New apps use [`@coasys/connect`](../connect-lib/README.md).
>
> The email sign-in of this package does not work with an executor from this release on.
> This covers `createUser`, `loginUser`, `requestLoginVerification` and `verifyEmailCode`.
> The executor no longer has these calls.
> This package is still published. It depends on the published `@coasys/ad4m` 0.13.1-staging.31,
> not on the `@coasys/ad4m` of this repository.

A powerful library that simplifies connecting applications to AD4M executors by handling:
- Executor discovery and connection
- Capability-based authentication
- Token management and storage
- Connection state management

<div style="text-align: center">
<img src="/docs-src/public/images/connect1.jpg" width="400" alt="AD4M Connect Initial Screen"></img>
</div>

## Overview

AD4M uses a capability-based security model to protect user data and control access to agent functionality. Every application that wants to interact with an AD4M executor needs to request specific capabilities, which are then granted (or denied) by the user.

### What are Capabilities?

Capabilities in AD4M are like permission tokens that:
- Define what data an application can access (which perspectives)
- Specify what operations an application can perform
- Are scoped to specific domains and functions
- Can be revoked by the user at any time

A capability token might grant permissions like:
- Read access to specific perspectives
- Write access to create or modify links
- Ability to create new perspectives
- Permission to manage agent relationships
- Access to specific language functions

## Installation

```bash
npm install -s @coasys/ad4m-connect
```

## Authentication Flow

When an application wants to connect to an AD4M executor, it goes through a secure authentication handshake:

1. The application requests access with specific capabilities
2. The AD4M executor generates a random verification code
3. The user must confirm the request and enter the code
4. Upon successful verification, a capability token is issued

### Visual Flow

1. Initial Connection Screen:
   ![Initial Connection](/docs-src/public/images/connect1.jpg)

2. Executor Found:
   ![Executor Found](/docs-src/public/images/connect2.jpg)

3. Authorization Request:
   ![Authorization Request](/docs-src/public/images/authorize1.jpg)

4. Verification Code:
   ![Verification Code](/docs-src/public/images/authorize2.jpg)

## Usage

### In the Browser

```js
import Ad4mConnectUI from "@coasys/ad4m-connect";

const ui = Ad4mConnect({
  // Required parameters
  appName: "My AD4M App",
  appDesc: "A description of what your app does",
  appDomain: "myapp.com",
  capabilities: [{ 
    with: { domain: "*", pointers: ["*"] }, 
    can: ["*"] 
  }],
  
  // Optional parameters
  appIconPath: "https://myapp.com/icon.png",
  port: 12345,  // Custom port
  token: "existing-token",  // Existing JWT token
  url: "custom-executor-url"  // Custom executor URL
});

// Listen for authentication state changes
ui.addEventListener("authstatechange", (e) => {
  switch(e.detail) {
    case "authenticated":
      console.log("Successfully authenticated");
      break;
    case "unauthenticated":
      console.log("Not authenticated");
      break;
    case "locked":
      console.log("Agent is locked");
      break;
  }
});

// Connect and get AD4M client
ui.connect().then((client) => {
  // Client is now ready to use
  console.log("Connected with capabilities");
});
```

### Run ADAM in this browser

The options include **"Run ADAM in this browser"**: the web executor runs in a Worker of the
app's tab (one leader tab per origin, the other tabs share it). The user creates an agent with a
passphrase; after a reload Connect starts the executor again and asks only for the passphrase.
The connected dialog is a compact header (logo, "Connected", the agent, its lock state,
Disconnect) over tabs, and it reopens on the tab last used: **Status** shows the storage backend
(`opfs`, `file-store` or `memory`), whether the browser marked the storage persistent, and the
ADAM status panel; **AI** lists the model servers found on this machine and adds one by hand;
**Calls** holds the ICE servers calls go over; **Advanced** asks the browser to keep the data,
lets a tab that follows another run ADAM itself, and copies diagnostics. A native or remote node
shows its connection details alone. The client Connect hands out is an operator connection:
there is no token, and `capabilities` are not asked for (see "Security model" below).

Connect follows the live agent status, so a tab whose agent another tab created or unlocked, or
which reconnected to a fresh leader after the leading tab closed, shows the right screen. A Worker
that fails to boot (a missing file, a CSP block, a store that does not open) fails the start at
once with its error. A new agent that could not be written to IndexedDB (for example quota) stays
usable in memory, and the dialog's Status tab says it was not saved.

The executor's page-side code is bundled into Connect's build (no code splitting yet): what is
lazy is starting the Worker and fetching the ~15 MB Wasm, not the JS. `@coasys/ad4m-executor/browser`
is a build alias inside this repo, not a published package export.

Connect fetches the files the Worker needs itself, from the `@coasys/ad4m-executor` package
matching its build — the pkg.pr.new snapshot a snapshot build was made of, else the npm
tarball of its version:

| File | What |
|---|---|
| `worker.js` | the Worker (executor glue, file store, brotli shim) |
| `web_executor_bg.wasm` | the executor (~15 MB raw) |
| `brotli_wasm_bg.wasm` | brotli for link-language commits (Chromium has no brotli stream) |
| `ad4m-host-shim.mjs` | what local language bundles import as `ad4m:host` |
| `mainnet_seed.json` | the bootstrap seed Connect reads into `config.seed` |

**Integrity.** This code runs as the agent's operator: it reads the stored keystore, receives
the unlock passphrase and signs as the agent, and the seed is the bootstrap trust root. So
Connect does not run fetched bytes unchecked. The build that publishes Connect builds the
executor package first and bakes the sha512 of each of the five files into Connect
(`AD4M_EXECUTOR_DIGESTS`). Connect checks every file against those digests before it makes any
`blob:` URL or parses the seed, and refuses to start on a mismatch. A Connect built without the
digests (a local dev build) refuses the package source; use a same-origin `assetBaseUrl` there.

A Worker script cannot come from another origin, so the fetched files run from `blob:` URLs;
nothing is served from the app's origin.

**Content-Security-Policy — two scopes to consider.**

*Page CSP* (what the browser enforces for the tab that loads Connect):

- **Package source or cross-origin `assetBaseUrl`**: add `script-src 'self' blob:
  'wasm-unsafe-eval'`, `worker-src 'self' blob:`, and `connect-src` reaching the package host
  (pkg.pr.new or registry.npmjs.org) or the asset origin. Know what that grants: `blob:` in
  `script-src` allows blob scripts *document-wide*, not only in Connect's Worker, and the
  package host becomes a party that delivers code with agent authority (bounded by the digest
  check above: it can withhold the files but not alter them).
- **Same-origin `assetBaseUrl`** (the narrower option): `script-src 'self'
  'wasm-unsafe-eval'` and `worker-src 'self'` are enough to start the Worker. No `blob:` is
  needed in the *page* CSP. Your own deploy decides what runs.

*Worker CSP* (what the browser enforces inside the Worker context — a separate policy):

The Worker's language loader imports language bundles as `blob:` URLs regardless of how the
Worker script itself was loaded. Even on a same-origin deploy, the Worker therefore needs
`script-src 'self' blob: 'wasm-unsafe-eval'` in the policy that governs the Worker context.
For a `blob:` Worker the Worker context inherits the page CSP (so the page's `blob:` already
covers it). For a same-origin Worker the Worker context is governed by the CSP header the
server sends with `worker.js`; that header must include `blob:`. Concretely: set a
`Content-Security-Policy` response header on `worker.js` that includes `script-src 'self'
blob: 'wasm-unsafe-eval'`, or serve it under the same CSP route as the page if your server
sends the same headers for all same-origin resources.

`webExecutor.assetBaseUrl` overrides the source with a directory of the same files, for an app
that serves them itself or wants a CDN. On the page's origin the files are served straight and
not digest-checked (they are your deploy). Cross-origin, the page fetches every file (the
origin must send `Access-Control-Allow-Origin` for the page), checks it against
`webExecutor.integrity` (the `digests.json` written beside the files) or else the baked
digests, and runs it from a `blob:` URL. The files come from the ad4m repo:

```bash
bash scripts/web-executor/build.sh web     # web-executor/pkg/web
(cd web-executor/js && npm ci)             # brotli-wasm
cd connect && pnpm run build:web-executor  # -> dist/ad4m-web-executor/
cp -r dist/ad4m-web-executor <app>/public/
```

```js
getAd4mConnect({
  ...,
  webExecutor: {
    assetBaseUrl: "/static/adam/", // optional; where the four files are
    // integrity: { ...digests.json },  // for a cross-origin assetBaseUrl
    name: "my-app",   // one name for all resources: lock, channel, IndexedDB, OPFS (default ad4m-web)
  },
});
```

`webExecutor: false` hides the option. The executor's database (settings, API
keys, perspectives) is not encrypted at rest; see `web-executor/js/browser.ts` (`StorageStatus`).

#### Security model / limits (pending a decision)

- The executor runs on the **app's origin**. Every Worker socket is an operator session without a
  token, so the app and **every script on its page** have full operator rights: all perspectives,
  and the agent's signing once it is unlocked.
- There is no capability request or grant step, unlike a native node; `core.capabilities`
  answers the operator's grant (all capabilities) and `core.operator` is true.
- The passphrase form's event is `composed`, so the page can read the passphrase.

This fits an app that *is* the agent's home (a trusted operator app). It does not fit a
third-party app that expects the native grant model. Which of the two this mode is for is not
decided yet; until then, use `webExecutor: false` in apps that load untrusted scripts.

### In Node.js / Electron

```js
const { ad4mConnect } = require("@coasys/ad4m-connect/electron");

ad4mConnect({
  // Provide the name of your app to be displayed in the dialog
  appName: "Perspect3ve",
  // Provide an icon to be displayed in the dialog as well
  appIconPath: path.join(__dirname, "graphics", "Logo.png"),
  // Name the capabilities your app needs
  // (this is an example with all capabilities)
  capabilities: [{ with: { domain: "*", pointers: ["*"] }, can: ["*"] }],
  // Provide a directory in which the capability token and the executor
  // URL will be stored such that future calls won't even open a dialog
  // but try the token against that URL and resolve immediately
  // if it works.
  dataPath: path.join(homedir(), ".perspect3ve"),
})
  .then(({ client, capabilityToken, executorUrl }) => {
    // Retrieved `capabilityToken` and selected `executorUrl` are returned
    // but all that is really needed is `client` which is a fully setup
    // (including capability token) and working Ad4mClient.
    //
    // Both, the URL and the token have already been stored on disk
    // in the directory provided as `dataPath`.
    //
    // Consequetive calls
    createWindow(client);
  })
  .catch(() => {
    console.log("User closed AD4M connection wizard. Exiting...");
    app.exit(0);
    process.exit(0);
  });
```

### Capability Specification

When requesting capabilities, specify:

```js
{
  with: {
    domain: string | "*",     // Which perspective/domain
    pointers: string[] | "*"  // Which parts of the domain
  },
  can: string[] | "*"         // Which operations are allowed
}
```

Examples:
```js
// Full access (development only)
{ with: { domain: "*", pointers: ["*"] }, can: ["*"] }

// Read-only access to a perspective
{ with: { domain: "perspective-uuid", pointers: ["*"] }, can: ["read"] }

// Specific operations on a domain
{ with: { domain: "friends", pointers: ["*"] }, can: ["read", "add", "remove"] }
```

## Events

The library emits various events to help track connection state:

- `authstatechange`: 
  - `authenticated`: Successfully connected with capabilities
  - `unauthenticated`: No valid authentication
  - `locked`: Agent is locked

- `connectionstatechange`:
  - `connecting`: Attempting to connect
  - `connected`: Successfully connected
  - `not_connected`: No connection
  - `disconnected`: Lost connection
  - `error`: Connection error

- `configstatechange`: Configuration changes for `token`, `url`, or `port`

## Mobile Integration

### Android Setup

Add to `android/app/src/main/AndroidManifest.xml`:
```diff
<?xml version="1.0" encoding="utf-8"?>
<manifest
  xmlns:android="http://schemas.android.com/apk/res/android"
+  xmlns:tools="http://schemas.android.com/tools"
  package="com.example">

  <application
+    android:hardwareAccelerated="true"
  >
  </application>

+  <uses-permission android:name="android.permission.CAMERA" />

+  <uses-sdk tools:overrideLibrary="com.google.zxing.client.android" />
</manifest>
```

### iOS Setup

Add to `Info.plist`:
```diff
<dict>
+  <key>NSCameraUsageDescription</key>
+  <string>To be able to scan barcodes</string>
</dict>
```

After changes, run:
```bash
npx cap sync
npx cap build
```

## Best Practices

1. **Request Minimal Capabilities**
   - Only request permissions your app actually needs
   - Use specific domains and operations instead of wildcards
   - Consider read-only access when possible

2. **Handle Authentication States**
   - Check if capabilities are still valid
   - Implement reconnection logic
   - Handle capability revocation gracefully

3. **Secure Storage**
   - Store capability tokens securely
   - Never expose admin credentials
   - Implement token refresh mechanisms

4. **User Experience**
   - Clearly explain why your app needs certain capabilities
   - Provide feedback during the authentication process
   - Handle errors gracefully

## More Information

For more details about AD4M authentication and capabilities:
- [AD4M Documentation](https://docs.ad4m.dev/auth)
