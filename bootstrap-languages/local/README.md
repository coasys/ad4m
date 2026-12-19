# Local bootstrap languages

Plain-JS system languages that need no Holochain: agent, file-storage,
language, link, neighbourhood and perspective languages. They store data
through the `ad4m:host` KV (`storageGet` / `storagePut`), which belongs to one
language on one executor. Use them with `ad4m-executor run --run-holochain false` (plus an
admin credential, or `--insecure-no-admin-credential` in tests) for local,
standalone, Docker and test setups.

These are the bootstrap languages of the `local` network: `seeds/local.json` holds their
addresses and the language-language bundle (`languages.mjs` computes them, and
`node scripts/build-network-seeds.mjs local` at the repository root writes the seed; change a
language here and rerun it). `ad4m-executor init --network local` uses that seed with no file.
The seed names only loopback services.

The language-language bundle in the seed is `language-language.js` with the other languages'
`meta-<address>` and `bundle-<address>` entries in its `BOOTSTRAP` table, so a fresh executor
needs no store to fill and no setting. Its own store (the KV, or `storagePath` below) answers
first, so a language published there wins.

`node generate-seed.mjs . dist` checks the committed seed against these files and writes it
(`dist/docker_seed.json`) and the language bundles under their addresses
(`dist/languages/<address>/bundle.js`).

`pnpm test` runs the unit tests in `tests/` on Node (22.15 or later). `tests/ad4m-host.mjs`
stands in for `ad4m:host` with an in-memory store.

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
