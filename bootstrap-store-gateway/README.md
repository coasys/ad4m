# Bootstrap store gateway

The store of a universe's language bundles, language metas, neighbourhood expressions and centralized files: a Cloudflare Worker over the universe's own R2 bucket. `universes.json` names each universe's gateway (`bootstrapStoreGateway`). The bootstrap languages (`language-language`, `neighbourhood-language`, `centralized-file-storage`) call it.

| Request | Answer |
| --- | --- |
| `POST /` with JSON `{"key": string, "value": string}` | `200 Stored`. A key that exists: `400 Key already exists` (write once). |
| `GET /?key=<key>` | `200 {"url": "<gateway>/object/<key>"}` |
| `GET /object/<key>` | `200` the value as `text/plain;charset=UTF-8`, or `404` |

A key is 1 to 256 characters of `A-Z a-z 0-9 . _ -` and does not start with `.`; a value is at most 25 MiB. The binding `STORE` is the R2 bucket. The worker holds no secret. Anyone can store a new key; no key can be overwritten, and readers use only the content hashes a seed names.

## Universes

| Universe | Gateway | Worker and bucket |
| --- | --- | --- |
| development | `https://bootstrap-dev.coasys.app` | `bootstrap-store-development` |
| staging | `https://bootstrap-staging.coasys.app` | `bootstrap-store-staging` |
| production | `https://bootstrap.coasys.app` | `bootstrap-store-production` |
| local | `http://127.0.0.1:8787` | `npx wrangler dev` in this folder |

### Staging reads through to the earlier gateway

Staging spaces made before this worker stored their languages and neighbourhoods in the earlier gateway, `https://bootstrap-store-gateway.perspect3vism.workers.dev`. The staging worker sets `FALLBACK_GATEWAY` to it: `GET /object/<key>` for a key the bucket does not hold reads the key from the earlier gateway, stores it in the bucket, and answers it. Those spaces still open. Executors of earlier releases keep the earlier gateway until they update, so that gateway stays up. When the staging bucket holds every key that staging needs, remove `FALLBACK_GATEWAY`.

## Deploy (a human with the Cloudflare account)

Do these steps once per universe. `<universe>` is `development`, `staging` or `production`.

```bash
cd bootstrap-store-gateway
npx wrangler login
npx wrangler r2 bucket create bootstrap-store-<universe>
npx wrangler deploy --env <universe>     # also adds the custom domain in wrangler.toml
```

The custom domain needs the `coasys.app` zone in the same Cloudflare account. Wrangler makes its DNS record and certificate.

Check (replace `G` with the universe's gateway):

```bash
G=https://bootstrap-dev.coasys.app
curl -s -X POST $G/ -H 'content-type: application/json' -d '{"key":"probe-1","value":"hello"}'   # Stored
curl -s -X POST $G/ -H 'content-type: application/json' -d '{"key":"probe-1","value":"other"}'   # Key already exists
curl -s "$G/?key=probe-1"                                     # {"url":".../object/probe-1"}
curl -s "$G/object/probe-1"                                   # hello
```

For staging, also read a key that only the earlier gateway holds, such as `meta-<agentLanguage>` of a seed from an earlier staging release:

```bash
curl -s "https://bootstrap-staging.coasys.app/object/meta-<hash>"   # the same text as the earlier gateway gives
```

Then push the merge to the universe's branch (`dev`, `staging`, `main`): the bootstrap seed workflow builds that universe's languages with its gateway, publishes them to it, and commits `seeds/<universe>.json`.

## Test

`node --test bootstrap-store-gateway/src/index.test.mjs` checks the contract against an in-memory bucket.
