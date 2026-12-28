# Local bootstrap languages

Plain-JS system languages that need no Holochain: agent, file-storage,
language, link, neighbourhood and perspective languages. They store data
through the `ad4m:host` KV (`storageGet` / `storagePut`), which belongs to one
language on one executor. Use them with `ad4m-executor run --run-holochain false` (plus an
admin credential, or `--insecure-no-admin-credential` in tests) for local,
standalone, Docker and test setups.

These are the bootstrap languages of the `local` universe: `seeds/local.json` holds their
addresses and the language-language bundle (`languages.mjs` computes them, and
`node scripts/build-universe-seeds.mjs local` at the repository root writes the seed; change a
language here and rerun it). `ad4m-executor init --universe local` uses that seed with no file.
The seed names only loopback services; `pnpm local up` starts them (`scripts/local-universe/README.md`).

The language-language bundle in the seed is `language-language.js` with the other languages'
`meta-<address>` and `bundle-<address>` entries in its `BOOTSTRAP` table, so a fresh executor
needs no store to fill and no setting. Its own store (the KV, or `storagePath` below) answers
first, so a language published there wins.

`node ../../scripts/build-universe-seeds.mjs local` writes `seeds/local.json` from these files; `all --check`
fails when the committed seed is out of date.

`pnpm test` runs the unit tests in `tests/` on Node (22.15 or later). `tests/ad4m-host.mjs`
stands in for `ad4m:host` with an in-memory store and a fake `httpFetch`.

## Identity interface: `storeUrl`

`agent-language.js` also serves the agent language's identity interface (`docs-src/language-interface-spec.md`,
section 5.8), so an executor on the `local` universe can make a key identity and join a host as a
tenant. Each call is one route of an `identity-store`, sent with `httpFetch` to the `storeUrl`
language setting. The request and reply shapes, the error mapping and the `wait` handling are those of
`centralized-agent-language`. The language signs nothing and holds no key.

The executor writes `storeUrl` and `storeKeys` into the language settings. It takes them from
`AD4M_IDENTITY_STORE_URL` and `AD4M_IDENTITY_STORE_KEYS` (config `identity.storeUrl`,
`identity.storeKeys`), else from the seed's `identityStore`. Without a `storeUrl`, every identity
call answers `invalid` (`store-url`). The URL must be `https`, or plain `http` to a loopback address.
Profiles stay in the KV (or `storagePath`), not in the store.

`tests/agent-identity.test.mjs` pins each call's route, method and body, and the error mapping.

## Shared mode: `storagePath`

`language-language.js`, `neighbourhood-language.js` and `agent-language.js`
accept one language setting, `storagePath`. Put it in `<data>/ad4m/languages/<address>/settings.json`
before the executor loads the language:

```json
{ "storagePath": "/abs/path/inside/the/executor/working/directory" }
```

With it, the language-language stores `meta-<address>.json` and
`bundle-<address>.js` in that directory, the neighbourhood store stores
`neighbourhood-<address>.json`, and the agent-language stores
`agent-<did>.json`. They read and write through the optional File
I/O extension (`readStorageFile` / `writeStorageFile`). Every executor that
points at the same directory sees the languages, neighbourhoods and agent
profiles the others published. Without the setting they use the KV and see only their own.

The executor lets a system language access files in its own storage directory
and in the executor's working directory, nowhere else, so the directory must lie
inside one of them. It must also exist already. `writeStorageFile` replaces a
file atomically (a temporary file, then a rename).

The integration tests (`tests/js`) use shared mode for every executor: see
`tests/js/utils/sharedStores.ts`.
