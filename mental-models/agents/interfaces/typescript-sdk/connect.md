# Connect

`@coasys/connect` (directory `connect-lib/`) is the app's side of Coasys Connect on the web. `Ad4mConnect.connect()` opens the Connect frame on the auth domain, redeems the one-time code with a PKCE verifier, and builds an `Ad4mClient` with the token. The token stays in the object's memory.

**Why:** The person signs in on the auth domain. The app redeems the code with a verifier that stays on the page.

**Parent:** [TypeScript SDK](README.md)

<details><summary>How it works</summary>

1. `connect()` makes a `state` (`newState`) and a PKCE verifier (`newVerifier`). The challenge (`challengeOf`) is the base64url SHA-256 of the verifier.
2. It opens the Connect frame at `<authDomain>/connect`, an iframe (the browser key is per app site, so the frame that signs a renewal must be the one that holds the key: [connect-lib/AGENTS.md](../../../../connect-lib/AGENTS.md)), and posts the connect request to the auth origin. `isFrameMessage` keeps a message from another origin or window. A message for another `state` is ignored. `denied` rejects.
3. It calls `user.redeemCode` with the code and the verifier on an anonymous client at the executor the frame named, then holds the `Ad4mClient` for that token.
4. Before the session ends it renews through the frame. `disconnect()` calls `agent.logout` (a guest's grant too), posts a sign-out to the frame, and cancels a sign-in still pending (a code redeemed late is logged out, not adopted).
5. `connectAsGuest(hostUrl)` is the path with no frame: a new guest account on that host for each call. The credentials and the token stay in memory; a reload makes a new guest.

</details>

<details><summary>Where in the code</summary>

- [connect-lib/src/core.ts](../../../../connect-lib/src/core.ts): `Ad4mConnect` (`connect`, `connectAsGuest`, `disconnect`).
- [connect-lib/src/pkce.ts](../../../../connect-lib/src/pkce.ts): `newState`, `newVerifier`, `challengeOf`.
- [connect-lib/src/messages.ts](../../../../connect-lib/src/messages.ts): `isFrameMessage`.
- [rust-executor/src/identity/connect.rs](../../../../rust-executor/src/identity/connect.rs): the one-time code.
- [rust-executor/src/api/key_login_ws.rs](../../../../rust-executor/src/api/key_login_ws.rs): `user.redeemCode`.

</details>
