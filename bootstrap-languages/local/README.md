# Local bootstrap languages

Plain-JS system languages that need no Holochain: agent, file-storage,
language, link, neighbourhood and perspective languages. They store data
through the `ad4m:host` KV (`storageGet` / `storagePut`), which belongs to one
language on one executor. Use them with `ad4m-executor run --run-holochain false` (plus an
admin credential, or `--insecure-no-admin-credential` in tests) for local,
standalone, Docker and test setups.

`node generate-seed.mjs . dist` writes a bootstrap seed that uses them
(`dist/docker_seed.json`), the language bundles under their addresses
(`dist/languages/<address>/bundle.js`), and a store for the language-language
in shared mode (`dist/language-language-store/`: the other bootstrap languages'
`meta-<address>.json` and `bundle-<address>.js`, and `address.txt`). The Docker
entrypoint copies it into the `storagePath` of the language-language's
`settings.json`. When no `storagePath` is set, it uses `store/` in the
language-language's storage directory and adds `storagePath` to the settings.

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
inside the working directory. It must also exist already. Files there are
written in the clear (only files inside a language's own storage directory are
sealed), which is what lets several executors share them. A write replaces the
file atomically.

The integration tests (`tests/js`) use shared mode for every executor: see
`tests/js/utils/sharedStores.ts`.
