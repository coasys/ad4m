# Bootstrap store gateway

The store of a universe's language bundles, language metas, neighbourhood expressions and centralized files: a Cloudflare Worker over the universe's own R2 bucket. `universes.json` names each universe's gateway (`bootstrapStoreGateway`). The bootstrap languages (`language-language`, `neighbourhood-language`, `centralized-file-storage`) call it.

| Request | Answer |
| --- | --- |
| `POST /` with JSON `{"key": string, "value": string}` | `200 Stored`. A key that exists: `400 Key already exists` (write once). |
| `GET /?key=<key>` | `200 {"url": "<gateway>/object/<key>"}` |
| `GET /object/<key>` | `200` the value as `text/plain;charset=UTF-8`, or `404` |

A key is 1 to 256 characters of `A-Z a-z 0-9 . _ -`; a value is at most 25 MiB. The binding `STORE` is the R2 bucket. The worker holds no secret. Anyone can store a new key; no key can be overwritten, and readers use only the content hashes a seed names.

## Universes

| Universe | Gateway | Worker and bucket |
| --- | --- | --- |
| development | `https://bootstrap-dev.coasys.app` | `bootstrap-store-development` |
| staging | `https://bootstrap-store-gateway.perspect3vism.workers.dev` | the earlier gateway, not this worker |
| production | `https://bootstrap.coasys.app` | `bootstrap-store-production` |
| local | `http://127.0.0.1:8787` | `npx wrangler dev` in this folder |

## Deploy (a human with the Cloudflare account)

```bash
cd bootstrap-store-gateway
npx wrangler login
npx wrangler r2 bucket create bootstrap-store-development
npx wrangler deploy --env development      # also adds the custom domain bootstrap-dev.coasys.app
```

For production, use `bootstrap-store-production` and `--env production` (`bootstrap.coasys.app`).

Check:

```bash
G=https://bootstrap-dev.coasys.app
curl -s -X POST $G/ -H 'content-type: application/json' -d '{"key":"probe-1","value":"hello"}'   # Stored
curl -s "$G/?key=probe-1"                                     # {"url":".../object/probe-1"}
curl -s "$G/object/probe-1"                                   # hello
```

## Test

`node --test bootstrap-store-gateway/src/index.test.mjs` checks the contract against an in-memory bucket.
