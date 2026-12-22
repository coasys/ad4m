# @coasys/connect

The app's side of Coasys Connect on the web. It replaces `@coasys/ad4m-connect`: no dialog, no
host browser, no token in storage. The master key is sealed in the browser on coasys.id, behind a
signer the app passes in (no device key is ever in a browser); this library has no frame and no postMessage.

## Flow (`src/core.ts`)

`Ad4mConnect.connect()`:

1. Make `codeVerifier` (32 random bytes, `src/pkce.ts`); `codeChallenge` = base64url SHA-256 of
   the verifier (RFC 7636 S256).
2. `signer.connect({app, origin, capabilities, codeChallenge, signal})` (types in
   `src/signer.ts`). The signer asks the person, has the master key sign the web login and answers
   a `ConnectGrant`: the executor URL, the one-time code and the person's DID.
3. `user.redeemCode {code, codeVerifier}` on an anonymous client at that executor (http, https,
   ws, wss only). Build the `Ad4mClient` with the token.
4. Renew `RENEW_LEAD_S` before expiry: `agent.sessionChallenge`, `signer.renew` answers the signed
   statement (`RenewProof`), `agent.renewSession`, `client.setToken`. `disconnect()` calls
   `agent.logout` (a guest's too) and `signer.signOut` when there is a web session. A
   `disconnect()` during a sign-in (a guest's too) cancels it: `signal` aborts, and a code or
   guest token that arrives late is logged out, not adopted. `disconnect()` forgets the old
   session before it tells the executor and the signer, so a `connect()` after it starts a new
   sign-in, and a sign-in that completes meanwhile keeps its session.

## Rules

- The token lives in the object's memory. Never write it to storage. `removeLegacyTokens`
  (`src/utils.ts`) removes the `<version>/ad4m-token` keys the old package left, at start.
- The verifier goes to no signer call: a signer cannot redeem a code it was given.
- The signer is the app's code, but trust nothing in its answer beyond its shape: the executor URL
  is checked for its scheme, and the executor checks the code, the statement and the origin.
- `connectAsGuest(hostUrl)` is the one path without a signer (hosted multi-user nodes): a random
  account per call; its credentials and its token stay in memory, nothing in storage.
- The signer types (`ConnectSigner`, `ConnectRequest`, `ConnectGrant`, `RenewRequest`,
  `RenewProof`, `ConnectApp`) are the contract with the app's signer (WE `apps/we-web`). Change
  one only together with it.
- Entry points `@coasys/connect`, `/core` (default export `Ad4mConnect`) and `/utils`
  (`getLocal`, `setLocal`) are used by WE. Keep them.

## Commands

- `pnpm run typecheck`, `pnpm run build` (`tsc` declarations, then esbuild into `dist/`).
- `pnpm test` (vitest + happy-dom). Needs Node 24: under Node 26 `localStorage.clear` is
  undefined.
- Tests use a fake signer and a fake `Ad4mClient`; the executor side is tested in
  `rust-executor/src/identity/key_login.rs`.
