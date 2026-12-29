# Local bootstrap languages

Plain-JS system languages that need no Holochain: agent, file-storage,
language, link, neighbourhood and perspective languages. The server link
language (a build of `server-link-language`) joins them in the `local` seed. They store data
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

## Link languages of the seed

The seed lists two known link languages, in this order:

1. `server-link-language.js`: the build of `bootstrap-languages/server-link-language` for the `local`
   universe. It syncs a space through the link server of the universe (`linkServer` in `universes.json`,
   `http://127.0.0.1:3456`), so two executors on the universe share a space when they also share the
   neighbourhood and language stores ("Shared mode" below; the launcher sets it for its executors). Its meta declares the template
   parameters `SERVER_URL` and `UID`. WE offers a template with `SERVER_URL` first, and fills `SERVER_URL` from
   `runtime.info`.
2. `link-language.js`: the plain-JS link language. It keeps links in one executor. It needs no link server,
   so a space of one executor works with `--no-link-server`.

The seed's language-language `BOOTSTRAP` table carries both, so a fresh executor needs no store.

`server-link-language.js` is a build output, not a hand-written file. `server-link-language.sources.json`
records the SHA-256 of the build and of the files it is built from (`SERVER_LINK_SOURCES` in
`languages.mjs`: `server-link-language`'s `index.ts`, `esbuild.ts`, `package.json` and `src/`,
`bootstrap-languages/universe-build.ts`, and `ad4m-ldk/js`'s `package.json` and `src/`). The seed script refuses to write or check the `local` seed
when either hash differs, and when the bundle does not name the seed's link server. CI runs that check
on every pull request (`deploy-scripts`). Rebuild it after you change one of those files or `linkServer`:

```sh
pnpm --filter @coasys/ad4m-ldk build
cd bootstrap-languages/server-link-language
AD4M_UNIVERSE=local deno run --allow-all esbuild.ts
cp build/bundle.js ../local/server-link-language.js
cd ../.. && node bootstrap-languages/local/languages.mjs record-server-link
node scripts/build-universe-seeds.mjs local
```

The link server must admit the executors of the universe: `pnpm local up` starts it with `--auto-admit`
(its default, `allowlist`, refuses every agent except the admin of a room). The executor that creates a
neighbourhood loads the link language before the URL exists, because the first member of a room is its
admin. A joiner waits for the perspective state `LINK_LANGUAGE_INSTALLED_BUT_NOT_SYNCED` or `SYNCED`
before it uses the space.

Two executors find each other's neighbourhoods and languages only through the same stores. The plain-JS
neighbourhood and language-language store their data in one executor, unless the `storagePath` setting
points both at one folder (see "Shared mode"). The launcher's executors use one such folder
(`scripts/local-universe/README.md`). Two executors on two computers need their own shared stores.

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
