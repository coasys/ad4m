# Network seeds

Each network has its own identity store, hosting index, Unyt signers, link server,
bootstrap-store gateway, language hashes and language-language bundle. The bootstrap languages
take their backend URLs from `networks.json` when they are built: their `esbuild.ts` passes
`bootstrap-languages/network-defines.mjs` to esbuild as `define`, for the network named in
`AD4M_NETWORK` (default `development`). No bootstrap language source holds a backend URL.

| Branch push | Network | Seed written |
|---|---|---|
| `dev` | development | `seeds/development.json` |
| `staging` | staging | `seeds/staging.json` |
| `main` | production | `seeds/production.json` |

On every such push that touches `cli/seed_proto.json`, a language it references or
`networks.json`, the `bootstrap-publish` workflow builds the languages for that branch's
network, publishes them through that network's language-language (so to its bootstrap-store
gateway), writes that network's seed and commits it to the same branch (or updates its
`bootstrap-seed/<branch>` PR when the push is refused). The other seeds are not touched: release
merges carry each network's seed along unchanged. Holochain bootstrap/relay is still shared.

Every native executor and CLI contains the development, staging and production seeds in
`seeds/`. `networks.json` is the public service manifest; regenerate a seed's profile (keeping its
languages), or put newly published languages into one seed, with:

```sh
node scripts/build-network-seeds.mjs development
node scripts/build-network-seeds.mjs development --languages <seed written by generate-bootstrap>
node scripts/build-network-seeds.mjs all --check
AD4M_NETWORK=staging pnpm exec turbo run build --filter=./bootstrap-languages/language-language
```

This never commits.

## Build default and explicit selection

`seeds/default-network.txt` chooses the default, not which seeds are compiled. Release jobs
continue to use `node scripts/network-seed.cjs staging|production`; the production seal still
requires `PRODUCTION_IDENTITY_STORE_URL` and `PRODUCTION_IDENTITY_STORE_KEYS`, rejects the
staging store and its keys, and fills the compiled production seed. `seeds/` is the one
source of seeds. The `bootstrap-publish` workflow commits each network's seed to its own
branch (see above); no other CI job auto-commits seeds. The production seal is unchanged:
the committed production seed has no identity-store keys and the release fills them.

```sh
ad4m-executor init --network development
ad4m-executor run --network development
```

`AD4M_NETWORK` is the fallback of `--network` on `init`, `run` and `config print`; the flag wins.
Without `--network`, a production-default build remains production. Explicit selection is
allowed even on a production-default build, with a warning. A process cannot switch after
selection. Default data folders are `.ad4m-dev`, `.ad4m-staging` and `.ad4m`; explicit paths
still cannot reuse another network's initialized data. Keep selection identical for init/run.

Only development accepts Unyt trust and transport environment overrides, with a warning;
staging and production refuse them. Production identity-store settings remain pinned to the
compiled production seed. The CLI's default hosting index comes from the selected seed.

## Runtime descriptor and seed hash

`runtime.info` includes a required `network` descriptor with the selected network name, `seedHash`,
Holochain bootstrap and relay URLs, hosting index, identity store, link server, bootstrap-store
gateway and trusted Unyt signers. Effective
Holochain configuration overrides are reflected in the descriptor; the hash identifies the
seed, not the process configuration.

Canonicalization **v1** hashes UTF-8 compact JSON, with object keys sorted recursively by
UTF-8 byte order, arrays in their original order, and serde_json string escaping. Booleans and
null are preserved; numbers are rejected (seeds have no numeric fields). There is no final
newline. This restricted contract is not general RFC 8785. The result is `sha256:<lowercase
hex>`. Example: `{}` hashes to
`sha256:44136fa355b3678a1146ad16f7e8649e94fb4fc21fe77e8310c060f61caaff8a`.
Whitespace and object-key order do not affect the hash; array order and exact bundle/string
contents do. Every seed field is required: a seed file that lacks one does not parse, and the
executor refuses it rather than filling it from a default.

## Deployment limits / open decisions

Development hosting index `https://hosting-dev.coasys.app` is running in test-signer mode
(private Unyt network seed `coasys-dev-hf-1`). The signed provision carries that payment
network's modifiers; this AD4M seed does not invent a second source of Unyt DNA modifiers.
Development-only `AD4M_UNYT_TRUSTED_SIGNERS` and URL overrides remain available for
intentional testing, with a warning.

- Development Unyt signer: `uhCAkNQsJqZDDNbrMkH9iCWDzLIwvK541Oxd1h1tBvoMcGLO4afgy`, the
  signer hosting-dev.coasys.app signs with.
- Development identity-store key: `z6Mkgy6ktQoSb5o5gmCs2Z9Pbd5nADKiAb2iQnjg1SV1e166`, the head
  key store-dev.coasys.app serves. It was made on the dev host under the dev-only exception; if a
  human-made key replaces it, update `networks.json` and regenerate the development seed.
- Staging deliberately keeps today's live `*.ad4m.dev` services and current worker gateway;
  the proposed `*-staging.coasys.app` services are not live yet.
- Production store remains `https://store.coasys.id` as #2206 uses; `.app` versus `.id` is
  undecided. No production store key is committed; production sealing must supply it.
- Production `coasys.app` endpoint names are target configuration, not deployment receipts.
- Until a branch's first publish run, its seed still holds the languages it had before per-network
  builds (all three the same). `bootstrap-dev.coasys.app` and `bootstrap.coasys.app` must serve
  the bootstrap store before the dev and main runs can publish; the release check reads each
  seed's own gateway, so a production release fails until production's languages are published there.
