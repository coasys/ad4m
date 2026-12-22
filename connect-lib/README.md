# @coasys/connect

Sign a web app in with the person's master key. The key is sealed in the browser on the coasys.id
site, behind a **signer** the app passes in (no device key is ever in a browser). The library makes the PKCE verifier, asks the signer
to sign the person in, redeems the one-time code at the executor and renews the session. The app
gets an authenticated `Ad4mClient`. The token stays in memory.

```ts
import { getAd4mConnect, type ConnectSigner } from "@coasys/connect";

const signer: ConnectSigner = {
  // Ask the person, have the master key sign the web login statement bound to `codeChallenge`,
  // post it to the executor (`user.loginWithKey`) and answer its one-time code.
  async connect({ app, origin, capabilities, codeChallenge, signal }) {
    return { executor: "https://host.example:12000", code: "…", did: "did:scid:coasys:1:…" };
  },
  // Sign a renewal of grant `grantId` for the executor's challenge, without the person.
  async renew({ executor, challenge, grantId }) {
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
| `signer` | The `ConnectSigner` the app provides: `connect`, `renew` and optionally `signOut`. Without one, `connect()` refuses; `connectAsGuest` needs none. |

The library never sees the master key. `signer.connect` receives the PKCE `codeChallenge`, never the
verifier, so the one-time code the signer returns is useless to it. The signer builds its
statements with [`@coasys/identity-wasm`](../identity-wasm).

`core.disconnect()` ends the session: it logs the token out at the executor, calls `signer.signOut`
and aborts a sign-in still pending (`request.signal`), a guest's too. A `connect()` after it
starts a new sign-in. `core.connectAsGuest(hostUrl)` connects to a hosted multi-user node as a
guest, with no signer.

The types `ConnectSigner`, `ConnectRequest`, `ConnectGrant`, `RenewRequest`, `RenewProof` and
`ConnectApp` are exported.

This package replaces `@coasys/ad4m-connect`. When it starts it removes the `ad4m-token` keys that
package left in `localStorage`.
