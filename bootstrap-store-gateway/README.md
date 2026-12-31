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

## Deploy (a human with the Cloudflare account)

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

Check (replace `G` with the universe's gateway):

```bash
G=https://bootstrap-dev.coasys.app
curl -s -X POST $G/ -H 'content-type: application/json' -d '{"key":"x","value":"hello"}'   # {"error":"membrane-required","reason":"missing"}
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

`pnpm test` in this folder (`node --test src/gateway.test.mjs`) checks the contract against an in-memory bucket, with a stand-in verifier. It needs no build. `node --test src/wasm.test.mjs` checks the real `@coasys/identity-wasm` verifier against the shared membrane vectors. Build that package first: `pnpm --filter @coasys/identity-wasm build`. CI runs it in `integration-tests-identity`, after that build.
