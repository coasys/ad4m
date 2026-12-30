# Relay login

The TURN login of a universe: a Cloudflare Worker that gives a member with a membrane pass a login for the universe's TURN relay. It holds the relay's shared secret (coturn `static-auth-secret`), so no executor and no identity store does. `universes.json` names each universe's service (`relayLogin`); the executor reads it from its seed and asks it for a login when `sfu_ice_servers` is empty (`rust-executor/src/sfu/turn_grant.rs`). A universe with no `relayLogin` has no such service, and its executors ask nobody.

| Request | Answer |
| --- | --- |
| `POST /v1/login` with an empty body and the header `X-Coasys-Membrane` | `200` a `TurnGrant`: `{"iceServers":[{"urls":[...],"username":"<expiry>:<did>","credential":"<base64>"}],"expiresAt":<expiry>}` |
| the same without `TURN_URLS` or `TURN_SECRET` | `404 {"error":"no-relay"}` |
| the same with no valid membrane | `401 {"error":"membrane-required","reason":"<reason>"}` |
| `OPTIONS` | `204` with the CORS headers |
| another method on `/v1/login` | `405` |
| another path | `404 {"error":"not-found"}` |

The service checks the membrane as the [gateway](../bootstrap-store-gateway/README.md) does: a pass that the universe's identity store signed for a vouched identity (`POST /v1/pass`), and a request signature by the device key that the pass names. The request names this service's host, `POST`, `/v1/login` and the hash of the empty body. The worker checks both signatures with `@coasys/identity-wasm` (the same Rust code as the identity store) and makes no network call. `STORE_KEYS` says whose pass counts. `reason` is one of the reasons of the gateway. The store refuses a pass (`not-vouched`, `sign-in-key`, `denied`) before the executor can ask; the store's `DENY_DIDS` is the one deny list.

The login is the coturn REST API login (`ad4m_identity_core::turn::turn_credential`, one implementation for the executor and this worker, as the `turnCredential` export of `@coasys/identity-wasm`): the username is `<expiry>:<did>` with the identity's DID, the credential is the base64 of the HMAC-SHA1 of the username under `TURN_SECRET`. The expiry is 12 hours from the request, not the pass's: coturn checks the expiry only when an allocation is made, so a call keeps the allocations it has past the end of its login, and the SDK reads the executor's current list again before each new connection and each ICE restart. The pass is the proof at the door, not the length of the stay. The executor asks again before the login ends, and a DID that the store stops passing (`DENY_DIDS`) loses its relay at the end of its last login, 12 hours at most. The relay's operator sees the DIDs of the members that use it.

## Settings

| Setting | Kind | Meaning |
| --- | --- | --- |
| `STORE_KEYS` | var | comma-separated multikeys of the universe's identity store (`identityStore.keys` of `universes.json`); a login needs a pass signed by one of them |
| `TURN_URLS` | var | comma-separated URLs of the TURN relay (`turn:` and `turns:`); without them the service answers `404 no-relay` |
| `TURN_SECRET` | secret | the relay's shared secret; a Worker secret, never a var, never logged, never answered; without it the service answers `404 no-relay`. To stop every login at once, change it here and on the relay together: the relay then refuses each login made before, those that executors keep in their cache too |

## Universes

| Universe | Service | Worker |
| --- | --- | --- |
| development | `https://relay-dev.coasys.app` | `relay-login-development` |
| staging | `https://relay-staging.coasys.app` | `relay-login-staging` |
| production | none | none |
| local | none: the local seed has no `relayLogin`; a test starts the Worker itself (`startRelayLogin` of `scripts/local-universe/stack.mjs`) | `npx wrangler dev` in this folder |

## Deploy (a human with the Cloudflare account)

Do these steps once per universe. `<universe>` is `development` or `staging`. Build `identity-wasm` first: the Worker imports its `pkg/` (`pnpm --filter @coasys/identity-wasm build`).

```bash
cd relay-login
npx wrangler login
npx wrangler deploy --env <universe>     # also adds the custom domain in wrangler.toml
npx wrangler secret put TURN_SECRET --env <universe>   # paste the coturn static-auth-secret; the human operators only
```

Add `TURN_URLS` to `vars` of `[env.<universe>]` in `wrangler.toml` (for example `"turns:<relay host>:443?transport=tcp"`) and deploy again. `wrangler.toml` sets no `TURN_URLS` yet: no relay host is committed, so the service answers `404 no-relay` until you add one. The relay's `coturn` runs `use-auth-secret` with the same `static-auth-secret` as `TURN_SECRET`.

The custom domain needs the `coasys.app` zone in the same Cloudflare account. Wrangler makes its DNS record and certificate.

Check (replace `R` with the universe's service):

```bash
R=https://relay-dev.coasys.app
curl -s -X POST $R/v1/login   # {"error":"membrane-required","reason":"missing"}, or {"error":"no-relay"} without TURN_URLS or TURN_SECRET
```

## Test

`pnpm test` in this folder (`node --test src/relay-login.test.mjs`) checks the contract with stand-in verifier and minter. It needs no build. `node --test src/wasm.test.mjs` checks the real `@coasys/identity-wasm` verifier and minter against the shared membrane vectors and the OpenSSL vector of the credential. Build that package first. CI runs it in `integration-tests-identity`, after that build. The end-to-end suite is `tests/js/tests/sfu-turn.test.ts` (`pnpm run test-sfu-turn`): coturn, this Worker under `wrangler dev`, an identity store and an executor.
