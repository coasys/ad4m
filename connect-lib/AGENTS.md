# @coasys/connect

The app's side of Coasys Connect on the web. It replaces `@coasys/ad4m-connect`: no dialog, no
host browser, no token in storage. A web-only person's master key is sealed on coasys.id (or that
site has a linked browser's own sign-in key; the app's page never has a key); the library reaches it by a popup the app's click opens
(`src/popup.ts`) and `postMessage` (`src/messages.ts`). coasys.id runs top level, never as a
signing iframe: browsers partition a frame's storage by the top-level site.

## Flow (`src/core.ts`)

`Ad4mConnect.connect()`:

1. Make `codeVerifier` (32 random bytes, `src/pkce.ts`); `codeChallenge` = base64url SHA-256 of
   the verifier (RFC 7636 S256).
2. `signer.begin()` first, synchronously (the popup opens inside the click), then
   `signer.connect({app, origin, capabilities, state, codeChallenge, host?, signal})` (types in
   `src/signer.ts`). The default signer is `PopupSigner(authDomain)`: it opens
   `{authDomain}/connect`, waits for `ready`, posts the request to the auth origin only (again on
   each later `ready`, so a reload of the window does not strand the sign-in) and takes
   the answer only from that origin and that window (`event.origin`, `event.source`). It answers a
   `ConnectGrant`: the executor URL, the one-time code and the person's DID. A blocked popup is
   `PopupBlocked`: the core stores `{state, verifier}` in `sessionStorage`, goes top level to
   `signer.redirectUrl(...)` with this page as `return`, and the next `connect()` redeems the
   `#coasys-connect=` answer in the fragment once and removes it from the URL (an answer for
   another `state` is ignored).
3. `user.redeemCode {code, codeVerifier}` on an anonymous client at that executor (http, https,
   ws, wss only). Build the `Ad4mClient` with the token.
4. Renew `RENEW_LEAD_S` before expiry: `agent.sessionChallenge`, `signer.renew` answers the signed
   statement (`RenewProof`; the popup opens again, the master key is on the site),
   `agent.renewSession`, `client.setToken`. A blocked renewal popup fires `renewblocked`; the
   app's button calls `renewNow()`. `disconnect()` calls
   `agent.logout` and `signer.signOut` when there is a web session. A
   `disconnect()` during a sign-in cancels it: `signal` aborts, and a code that arrives late is
   logged out, not adopted. `disconnect()` forgets the old
   session before it tells the executor and the signer, so a `connect()` after it starts a new
   sign-in, and a sign-in that completes meanwhile keeps its session.

## Rules

- The token lives in the object's memory. Never write it to storage. The one thing kept in
  `localStorage` is the executor of the last sign-in (`coasys-connect/executor`, `grant.executor` as
  the signer answered it): an address, not a secret. The next sign-in names it as `host`, so the
  site signs there without a picker. `disconnect()` removes it; an expired session or a failed
  renewal keeps it. Leave the keys of the
  deprecated `@coasys/ad4m-connect` (`<version>/ad4m-token`) alone: both packages can run on one
  origin.
- The verifier goes to no signer call: a signer cannot redeem a code it was given.
- The signer is the app's code, but trust nothing in its answer beyond its shape: the executor URL
  is checked for its scheme, and the executor checks the code, the statement and the origin.
- The message types in `src/messages.ts` are the contract with the coasys.id Connect page (WE
  `apps/identity-site`, which imports them); the signer types (`ConnectSigner`, `SignInRequest`,
  `ConnectGrant`, `RenewRequest`, `RenewProof`, `ConnectApp`) are the contract with an app's own
  signer. Change them only together with those.
- Post to the auth origin only (never `*`), and take a message only through `isSiteMessage`.
- Entry points `@coasys/connect`, `/core` (default export `Ad4mConnect`) and `/utils`
  (`getLocal`, `setLocal`) are used by WE. Keep them.

## Commands

- `pnpm run typecheck`, `pnpm run build` (`tsc` declarations, then esbuild into `dist/`).
- `pnpm test` (vitest + happy-dom). Needs Node 24: under Node 26 `localStorage.clear` is
  undefined.
- Tests use a fake signer and a fake `Ad4mClient`; the executor side is tested in
  `rust-executor/src/identity/key_login.rs`.
