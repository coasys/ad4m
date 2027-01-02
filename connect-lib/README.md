# @coasys/connect

Sign a web app in with the person's master key. A web-only person's key is sealed on the coasys.id
site (or signs with a linked browser's own sign-in key; the app's page never holds a key). The library makes the PKCE verifier, opens
`{authDomain}/connect` in a popup from the app's click, takes the one-time code the site answers
by `postMessage`, redeems it at the executor and renews the session. The app gets an
authenticated `Ad4mClient`. The token stays in memory.

```ts
import { getAd4mConnect } from "@coasys/connect";

const { core, client } = getAd4mConnect({
  appId: "my-app", // your app's id, kept with the grant
  authDomain: "coasys.id",
  capabilities: [{ with: { domain: "*", pointers: ["*"] }, can: ["*"] }],
});
// Call it from the person's click: the popup must open before anything is awaited.
```

The popup talks by `postMessage`, to and from the exact origin of `authDomain` and that window only
(`event.origin` and `event.source` are checked). Messages (`src/messages.ts`): the site posts
`{type:'ready'}`; the app answers `{type:'connect', app, origin, capabilities, state, codeChallenge, host?}`,
and posts it again on each later `ready` of that window until the answer comes (a reload of the window);
the site replies `{type:'connected', state, executor, code, did}` or `{type:'denied', state, reason}`.
A renewal is `{type:'renew', state, executor, challenge, grantId}` and
`{type:'renewed', state, proof}`. The site runs top level, never in a frame: browsers partition a
frame's storage by the top-level site.

**A blocked popup.** The library goes to `{authDomain}/connect?…&return=<this page>` instead, after it
kept the PKCE verifier and `state` in `sessionStorage`. The site sends the person back with
`#coasys-connect=<JSON of the connected or denied message>`. The next `connect()` takes the answer
out of the URL (`history.replaceState`), redeems it once with the stored verifier and drops the
verifier. An answer for another `state` is ignored.

**The last executor.** After a sign-in the library keeps the executor address (`grant.executor`) in
`localStorage` under `coasys-connect/executor`. It is an address, not a token: the token stays in
memory. The next sign-in sends it as `host` (in the `connect` message and as the `host` query
parameter of the redirect), so the site can sign in there without asking the person. `disconnect()`
removes it; a session that ends or fails to renew keeps it.

**Renewals** need the master key, so they open the popup again. A timer is no click: when the
browser blocks the window the core fires `renewblocked`, and the app shows a button that calls
`core.renewNow()`.

An app may pass its own `signer` instead of `authDomain`:

```ts
import type { ConnectSigner } from "@coasys/connect";

const signer: ConnectSigner = {
  // Ask the person, have the master key sign the web login statement bound to `codeChallenge`,
  // post it to the executor (`user.loginWithKey`) and answer its one-time code.
  async connect({ app, origin, capabilities, codeChallenge, signal }) {
    return { executor: "https://host.example:12000", code: "…", did: "did:scid:coasys:1:…" };
  },
  // Sign a renewal of grant `grantId` for the executor's challenge.
  async renew({ state, executor, challenge, grantId }) {
    return { proof: signedStatement };
  },
  // Optional: the person signed out; forget the session.
  async signOut(grantId) {},
};

const { core, client } = getAd4mConnect({
  appId: "my-app", // your app's id, kept with the grant
  capabilities: [{ with: { domain: "*", pointers: ["*"] }, can: ["*"] }],
  signer,
});

core.addEventListener("authstatechange", (e) => console.log((e as CustomEvent).detail));
const ad4m = await client;
```

Options:

| Option | Meaning |
| --- | --- |
| `appId` | The app's id (letters, digits, `-`, `_`, `.`; at most 64). The executor keeps it with the grant. A web login never gets the operator role. |
| `capabilities` | What the app asks for. |
| `appInfo` | Name, description and icon the signer shows the person. Default: the page's title. |
| `authDomain` | The coasys.id site: a host (`coasys.id`) or an origin. Builds the popup signer (`PopupSigner`). |
| `signer` | A `ConnectSigner` instead of the popup: `connect`, `renew` and optionally `begin`, `redirectUrl` and `signOut`. Without `authDomain` or `signer`, `connect()` refuses. |

The library never sees the master key. `signer.connect` receives the PKCE `codeChallenge`, never the
verifier, so the one-time code the signer returns is useless to it. The signer builds its
statements with [`@coasys/identity-wasm`](../identity-wasm).

`core.disconnect()` ends the session: it logs the token out at the executor, calls `signer.signOut`
and aborts a sign-in still pending (`request.signal`). A `connect()` after it
starts a new sign-in.

The types `ConnectSigner`, `SignInRequest`, `ConnectGrant`, `RenewRequest`, `RenewProof`,
`ConnectApp` and the message types (`ConnectRequest`, `ConnectAnswer`, `ConnectDenied`, `ConnectReady`,
`ConnectRenew`, `ConnectRenewed`), `originOf`, `PopupSigner` and `PopupBlocked` are exported.

This package replaces `@coasys/ad4m-connect`, which is deprecated. Both can run on one origin.
