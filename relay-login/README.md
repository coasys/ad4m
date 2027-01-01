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
| `TURN_URLS` | var | comma-separated URLs of the TURN relay (`turn:` and `turns:`, one host, one `turns:` URL); without them the service answers `404 no-relay` |
| `TURN_SECRET` | secret | the relay's shared secret; a Worker secret, never a var, never logged, never answered; without it the service answers `404 no-relay`. The Relay workflow uploads it from the GitHub environment `relay-<universe>`, the value it gives the relay too. To stop every login at once, set a new one there and run the workflow: the relay then refuses each login made before, those that executors keep in their cache too |

## Universes

| Universe | Service | Worker | Relay (`TURN_URLS`) | Deployed by |
| --- | --- | --- | --- | --- |
| development | `https://relay-dev.coasys.app` | `relay-login-development` | none | hand (`npx wrangler deploy --env development`) |
| staging | `https://relay-staging.coasys.app` | `relay-login-staging` | `turn-staging.coasys.app` | the Relay workflow, on a push to `staging` |
| production | none yet (`relay.coasys.app` in `wrangler.toml`) | `relay-login-production` | `turn.coasys.app` | the Relay workflow, on a push to `main`; refused until `STORE_KEYS` is set |
| local | none: the local seed has no `relayLogin`; a test starts the Worker itself (`startRelayLogin` of `scripts/local-universe/stack.mjs`) | `npx wrangler dev` in this folder |

## Deploy

The Relay workflow ([`.github/workflows/relay.yml`](../.github/workflows/relay.yml)) deploys a universe's relay and this Worker together, on a push to `staging` (staging) or `main` (production) that touches this folder, its verifier or the relay's config, or by hand (Actions → Relay → Run workflow on that branch):

1. `scripts/relay-config.mjs <universe>` reads `[env.<universe>]` of `wrangler.toml` as wrangler does and refuses a universe with no `STORE_KEYS` or no `TURN_URLS` with one `turns:` URL.
2. It deploys coturn on the relay's host with `TURN_SECRET` (`../deploy/services/README.md`, "The TURN relay"), fails when the host's checkout does not hold this push's relay scripts (the host needs a `git pull`), then checks TLS and a login on the `turns:` port.
3. It runs the tests here with the real verifier, then `wrangler deploy --env <universe> --secrets-file …`: the code and `TURN_SECRET` go up as one version. Then `POST /v1/login` without a pass must answer `401 membrane-required` (not `404 no-relay`: `TURN_URLS` and `TURN_SECRET` are set) at the seed's `relayLogin`; otherwise `wrangler rollback` serves the version before (a rollback keeps the secret, which the relay already runs with).

Once per universe: the relay's host (`../deploy/services/README.md`, "One-time setup of the relay's host") and the GitHub environment `relay-<universe>`, whose branch policy allows only the universe's branch, with the secrets `TURN_SECRET`, `CLOUDFLARE_API_TOKEN` (Workers Scripts: Edit, and Workers Routes on the zone), `CLOUDFLARE_ACCOUNT_ID` and `DEPLOY_SSH_KEY`, and the variables `DEPLOY_SSH_TARGET` and `DEPLOY_SSH_KNOWN_HOSTS`. The custom domain needs the `coasys.app` zone in the same Cloudflare account. Wrangler makes its DNS record and certificate on the first deploy.

Development is deployed by hand, as no workflow deploys dev services: build `identity-wasm` first (`pnpm --filter @coasys/identity-wasm build`), then `npx wrangler deploy --env development`. It has no relay (`TURN_URLS`), so it answers `404 no-relay`.

Check (replace `R` with the universe's service):

```bash
R=https://relay-dev.coasys.app
curl -s -X POST $R/v1/login   # {"error":"membrane-required","reason":"missing"}, or {"error":"no-relay"} without TURN_URLS or TURN_SECRET
```

## Test

`pnpm test` in this folder checks the contract with stand-in verifier and minter (`src/relay-login.test.mjs`) and the relay settings the workflow reads (`scripts/relay-config.test.mjs`). It needs no build. `node --test src/wasm.test.mjs` checks the real `@coasys/identity-wasm` verifier and minter against the shared membrane vectors and the OpenSSL vector of the credential. Build that package first. CI runs it in `integration-tests-identity`, after that build. The end-to-end suite is `tests/js/tests/sfu-turn.test.ts` (`pnpm run test-sfu-turn`): coturn, this Worker under `wrangler dev`, an identity store and an executor.
