# Connect

`@coasys/connect` (directory `connect-lib/`) is the app's side of Coasys Connect on the web. `Ad4mConnect.connect()` opens the coasys.id site in a popup from the app's click (the site has the person's master key sign a web login), takes the one-time code by `postMessage` from that origin only, redeems the one-time code with a PKCE verifier, and builds an `Ad4mClient` with the token. The token stays in the object's memory; the library keeps only the address of the last executor in `localStorage` and names it as `host` to the site, so a reload signs in again without the device picker.

**Why:** A web-only person's master key stays on the coasys.id site, which runs top level (a popup, or a redirect when the popup is blocked) because a frame's storage is partitioned; no device key is ever in a browser. The app redeems the code with a verifier the signer never sees.

**Parent:** [TypeScript SDK](README.md)

<details><summary>How it works</summary>

1. `connect()` makes a PKCE verifier (`newVerifier`). The challenge (`challengeOf`) is the base64url SHA-256 of the verifier.
2. It calls `signer.begin` (the popup opens inside the click) and `signer.connect` with the app, the page's origin, the capabilities, a `state`, the challenge and the last executor (`host`, when there is one) ([connect-lib/AGENTS.md](../../../../connect-lib/AGENTS.md)). The popup signer answers the executor URL, the one-time code and the person's DID, or rejects. A blocked popup sends the page top level to the site and back; the answer comes back in the URL fragment and is redeemed once.
3. It calls `user.redeemCode` with the code and the verifier on an anonymous client at the executor the signer named, then holds the `Ad4mClient` for that token.
4. Before the session ends it renews through `signer.renew` (the popup opens again; a blocked one fires `renewblocked`, and `renewNow()` in a click renews). `disconnect()` calls `agent.logout`, calls `signer.signOut`, and cancels a sign-in still pending (a code that arrives late is logged out, not adopted). It forgets the remembered executor (a session that only ends or fails to renew keeps it) and the old session first, so a `connect()` after it starts a new sign-in.

</details>

<details><summary>Where in the code</summary>

- [connect-lib/src/core.ts](../../../../connect-lib/src/core.ts): `Ad4mConnect` (`connect`, `disconnect`).
- [connect-lib/src/pkce.ts](../../../../connect-lib/src/pkce.ts): `newVerifier`, `challengeOf`.
- [connect-lib/src/signer.ts](../../../../connect-lib/src/signer.ts): `ConnectSigner`.
- [connect-lib/src/popup.ts](../../../../connect-lib/src/popup.ts): `PopupSigner`, the popup and its origin checks.
- [connect-lib/src/messages.ts](../../../../connect-lib/src/messages.ts): the messages with the coasys.id page.
- [rust-executor/src/identity/connect.rs](../../../../rust-executor/src/identity/connect.rs): the one-time code.
- [rust-executor/src/api/key_login_ws.rs](../../../../rust-executor/src/api/key_login_ws.rs): `user.redeemCode`.

</details>
