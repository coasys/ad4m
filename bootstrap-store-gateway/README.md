# Bootstrap store gateway

The store of a universe's language bundles, language metas, neighbourhood expressions and centralized files: a Cloudflare Worker over the universe's own R2 bucket. `universes.json` names each universe's gateway (`bootstrapStoreGateway`). The bootstrap languages (`language-language`, `neighbourhood-language`, `centralized-file-storage`) call it.

| Request | Answer |
| --- | --- |
| `POST /` with JSON `{"key": string, "value": string}` and a membrane | `200 Stored`. A key that exists: `400 Key already exists` (write once). No valid membrane: `401 {"error":"membrane-required","reason":"<reason>"}`. |
| `GET /?key=<key>` | `200 {"url": "<gateway>/object/<key>"}` |
| `GET /object/<key>` | `200` the value as `text/plain;charset=UTF-8`, or `404` |

A key is 1 to 256 characters of `A-Z a-z 0-9 . _ -` and does not start with `.`. A value is at most 10 MiB (`MAX_VALUE_BYTES`): an app lets a person attach a file of up to 7 MiB, and file storage stores it as base64 (x 4/3, about 9.33 MiB) inside JSON; the largest bootstrap language bundle is 1,444,938 bytes. A body larger than 6 x `MAX_VALUE_BYTES` + 2 KiB (JSON can escape each byte of the value as `\u00XX`, 6 bytes) is `413`. The binding `STORE` is the R2 bucket.

### The membrane

The gateway checks a write in this order, and reads the body only after the first two: (1) no `X-Coasys-Membrane` header and no matching replace token: `401 membrane-required`, reason `missing`; (2) a `content-length` above the body bound: `413`; (3) the membrane; (4) the body and the key. A write carries the header `X-Coasys-Membrane`: a pass that the universe's identity store signed for a vouched identity (`POST /v1/pass`), and a request signature by the device key that the pass names. The request names this gateway's host, the method, the path and the hash of the body, and it expires within 120 seconds. The executor adds the header to each write of a language; an app does not. The worker checks the two signatures with `@coasys/identity-wasm` (the same Rust code as the identity store) and makes no network call. `STORE_KEYS` (comma-separated multikeys, `identityStore.keys` of `universes.json`) says whose pass counts. `reason` is one of `missing`, `malformed`, `pass-expired`, `pass-too-long`, `request-expired`, `request-too-long`, `audience`, `method`, `path`, `body`, `pass-signature`, `request-signature`. The store refuses a pass (`not-vouched`, `sign-in-key`, `denied`) before the executor can write. The store's `DENY_DIDS` is the one deny list.

The key must be a content address of the value: `bafk...` or `Qmz...` equal to the hash of the value or of the `data` of the signed expression that is the value (a neighbourhood or a file; the languages hash `JSON.stringify(expression.data)` of the expression they store, because signing sorts the keys of `data`), or `meta-<address>`. Other keys are `400 Key is not the content address of the value`. The writer's DID is kept as the object's custom metadata `writer` and is never served. A stored key is not overwritten. A key can still be stored by someone else before its publisher: a bootstrap language's hash follows from public source. Then the publish run fails its published-seed check, and a human repairs the key with the replace token (below). The worker's one secret, `REPLACE_TOKEN`, is set only by a human. A request with the token needs no membrane.

The bootstrap publish (`.github/workflows/bootstrap-publish.yml`, `ad4m-executor dev --universe <universe> generate-bootstrap`) signs as the universe's trusted agent, a `did:key` with no Coasys ID, so it gets no pass. It sends the replace token: the executor adds `authorization: Bearer <token>` to each write to the seed's gateway when the environment variable `AD4M_GATEWAY_TOKEN` is set. So the secret `BOOTSTRAP_GATEWAY_TOKEN` of the GitHub environment `bootstrap-publish-<universe>` must equal the `REPLACE_TOKEN` of that universe's gateway. `bootstrap-languages/universe-build.ts` and `.github/actions/check-seed-published` only read.

## Universes

| Universe | Gateway | Worker and bucket |
| --- | --- | --- |
| development | `https://bootstrap-dev.coasys.app` | `bootstrap-store-development` |
| staging | `https://bootstrap-staging.coasys.app` | `bootstrap-store-staging` |
| production | `https://bootstrap.coasys.app` | `bootstrap-store-production` |
| local | `http://127.0.0.1:8787` | `npx wrangler dev` in this folder |

### Staging reads through to the earlier gateway

Staging spaces made before this worker stored their languages and neighbourhoods in the earlier gateway, `https://bootstrap-store-gateway.perspect3vism.workers.dev`. The staging worker sets `FALLBACK_GATEWAY` to it: `GET /object/<key>` for a key the bucket does not hold reads the key from the earlier gateway, stores it in the bucket, and answers it. Those spaces still open. Executors of earlier releases keep the earlier gateway until they update, so that gateway stays up. The earlier gateway is open to writes too. So read-through refuses a value under a content address (`bafk…`, `Qmz…`) that is not the content of that address, as a direct write would be refused. A key of an older form (a classic `Qm…` hash) is taken as it is, because the earlier gateway is write-once and no new write uses such a key. A wrong value that the bucket keeps is repaired with the replace token. Read-through is a bridge, not a feature: when staging no longer needs spaces made before the move, delete the `vars` line of `[env.staging]` in `wrangler.toml` and deploy staging again. From then on, a key the bucket lacks answers `404`.

## Deploy

A push to `staging` or `main` that changes this folder, `identity-wasm/`, `ad4m-identity-core/` or `Cargo.lock` deploys the gateway (`.github/workflows/gateway.yml`). `staging` deploys the staging universe. `main` deploys the production universe. To deploy a branch again with no change, run the workflow by hand (Run workflow) on `staging` or `main`. No workflow deploys the development gateway: no workflow deploys dev services (`deploy/dev/README.md`). A human deploys it with the first-time steps below.

The workflow does these steps:

1. It builds `identity-wasm` and runs both test files (Test, below).
2. It stops when `STORE_KEYS` of `[env.<universe>]` in `wrangler.toml` is empty (`scripts/require-store-keys.mjs`). A gateway with no store key refuses every write. So production deploys only after its `STORE_KEYS` holds the production store's keys.
3. It runs `wrangler deploy --env <universe>` with this folder's `wrangler`. The version message names the branch, the commit and the run.
4. It checks the gateway. A write with no pass must get `401 membrane-required` (it tries for one minute, while the edge takes up the new version). Each language of `seeds/<universe>.json` must read from the gateway (`.github/actions/check-seed-published`).
5. When a check fails after the upload, it runs `wrangler rollback --env <universe>`: the version before this deploy serves again, and the run stays red. To go back by hand, run `npx wrangler deployments list --env <universe>` in this folder, then `npx wrangler rollback <version id> --env <universe>`.

### First-time setup (a human with the Cloudflare account)

Build `@coasys/identity-wasm` first, before every deploy. The worker imports its `pkg/` (`src/index.js`), and git does not keep it, so without the build `wrangler deploy` stops with `Could not resolve "../../identity-wasm/pkg/identity.js"`. From the repo root:

```bash
pnpm install
cargo install wasm-bindgen-cli --version <the wasm-bindgen version in Cargo.lock> --locked --root ~/.local/share/wasm-bindgen-<version>
WASM_BINDGEN_BIN=~/.local/share/wasm-bindgen-<version>/bin/wasm-bindgen node identity-wasm/scripts/build.mjs
(cd bootstrap-store-gateway && npx wrangler deploy --env <universe> --dry-run)
```

The CLI must be the version that `Cargo.lock` pins for the `wasm-bindgen` crate; the build refuses another. Its own `--root` keeps a different global `wasm-bindgen` as it is. The dry run lists the bindings (`STORE`, `STORE_KEYS`) without a deploy.

Build `@coasys/identity-wasm` first, before every deploy. The worker imports its `pkg/` (`src/index.js`), and git does not keep it, so without the build `wrangler deploy` stops with `Could not resolve "../../identity-wasm/pkg/identity.js"`. From the repo root:

```bash
pnpm install
cargo install wasm-bindgen-cli --version <the wasm-bindgen version in Cargo.lock> --locked --root ~/.local/share/wasm-bindgen-<version>
WASM_BINDGEN_BIN=~/.local/share/wasm-bindgen-<version>/bin/wasm-bindgen node identity-wasm/scripts/build.mjs
(cd bootstrap-store-gateway && npx wrangler deploy --env <universe> --dry-run)
```

The CLI must be the version that `Cargo.lock` pins for the `wasm-bindgen` crate; the build refuses another. Its own `--root` keeps a different global `wasm-bindgen` as it is. The dry run lists the bindings (`STORE`, `STORE_KEYS`) without a deploy.

Do these steps once per universe. `<universe>` is `development`, `staging` or `production`.

```bash
cd bootstrap-store-gateway
npx wrangler login
npx wrangler r2 bucket create bootstrap-store-<universe>
npx wrangler deploy --env <universe>     # also adds the custom domain in wrangler.toml
npx wrangler secret put REPLACE_TOKEN --env <universe>   # optional: paste a long random token; keep it with the human operators only
```

The custom domain needs the `coasys.app` zone in the same Cloudflare account. Wrangler makes its DNS record and certificate.

For `staging` and `production`, then give the workflow its credentials. Make a Cloudflare account API token with two permissions: Account, Workers Scripts, Edit; and Zone `coasys.app`, Workers Routes, Edit. Put it and the account id in the GitHub environment `gateway-<universe>`. That environment holds only these two secrets. Its branch policy allows only the universe's branch: `staging` for `gateway-staging`, `main` for `gateway-production`.

```bash
gh api -X PUT repos/coasys/ad4m/environments/gateway-<universe> \
  -F 'deployment_branch_policy[protected_branches]=false' -F 'deployment_branch_policy[custom_branch_policies]=true'
gh api -X POST repos/coasys/ad4m/environments/gateway-<universe>/deployment-branch-policies -f name=<staging|main> -f type=branch
gh secret set CLOUDFLARE_API_TOKEN --repo coasys/ad4m --env gateway-<universe>    # paste the token
gh secret set CLOUDFLARE_ACCOUNT_ID --repo coasys/ad4m --env gateway-<universe>   # paste the account id
```

`gateway-production` also gets required reviewers, so a push to `main` waits for a person:

```bash
gh api -X PUT repos/coasys/ad4m/environments/gateway-production \
  -F 'reviewers[][type]=User' -F 'reviewers[][id]=<GitHub user id>' \
  -F 'deployment_branch_policy[protected_branches]=false' -F 'deployment_branch_policy[custom_branch_policies]=true'
```

Before approving the first production deploy with `STORE_KEYS`, the reviewer checks that the production identity store issues passes (`POST /v1/pass`) and that an executor release that sends them is out. From that deploy on, an executor or app that sends no pass cannot write to the production gateway.

The token reaches every Worker of its Cloudflare account. When staging and production share one account, the token in `gateway-staging` can also change production's Workers, so a merge to `staging` is as trusted as one to `main`. A separate Cloudflare account for production removes that reach.

A deploy with a secret missing fails and names the environment and the secret.

### Check by hand

Build `identity-wasm` first (Test, below). Then check the bundle and the bindings with no upload:

```bash
cd bootstrap-store-gateway
pnpm install
node scripts/require-store-keys.mjs <universe>   # fails when the universe has no store key
npx wrangler deploy --env <universe> --dry-run
```

Check a deployed gateway (replace `G` with the universe's gateway). The first line sends a write with no pass and no key. This worker refuses it before it reads the body.

```bash
G=https://bootstrap-dev.coasys.app
curl -s -X POST $G/ -H 'content-type: application/json' -d '{}'   # {"error":"membrane-required","reason":"missing"}
curl -s "$G/?key=<key>"                                       # {"url":".../object/<key>"}
curl -s "$G/object/<key>"                                     # the value of a key that an executor stored
```

For staging, also read a key that only the earlier gateway holds, such as `meta-<agentLanguage>` of a seed from an earlier staging release:

```bash
curl -s "https://bootstrap-staging.coasys.app/object/meta-<hash>"   # the same text as the earlier gateway gives
```

Repair a key that holds a wrong value (a human with the token; `value.txt` is the right value, for example a language's `build/bundle.js`):

```bash
jq -Rs --arg key "<key>" '{key: $key, value: .}' value.txt |
  curl -s -X POST $G/ -H 'content-type: application/json' -H "authorization: Bearer $REPLACE_TOKEN" --data-binary @-   # Stored
```

Then push the merge to the universe's branch (`dev`; a release to `staging` or `main` runs the workflow first): the bootstrap seed workflow builds that universe's languages with its gateway, publishes them to it, and commits `seeds/<universe>.json`.

## Test

`pnpm test` in this folder (`node --test src/gateway.test.mjs`) checks the contract against an in-memory bucket, with a stand-in verifier. It needs no build. `node --test src/wasm.test.mjs` checks the real `@coasys/identity-wasm` verifier against the shared membrane vectors. Build that package first: `pnpm --filter @coasys/identity-wasm build`. CI runs it in `integration-tests-identity`, after that build. `node --test scripts/require-store-keys.test.mjs` checks the deploy's store-key guard against `wrangler.toml`. It needs this folder's `wrangler` (`pnpm install`). CI runs it in `integration-tests-identity` too.
