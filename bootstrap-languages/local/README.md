# Local bootstrap languages

Plain-JS system languages that need no Holochain: agent, file-storage,
language, link, neighbourhood and perspective languages. They store data
through the `ad4m:host` KV (`storageGet` / `storagePut`), which belongs to one
language on one executor. The `local` seed uses the plain-JS agent, perspective and link languages; its
language-language, neighbourhood language and file storage language are the real ones, built for the local
universe ("Built languages" below), and its server link language is a build of `server-link-language`. Use the plain-JS ones with `ad4m-executor run --run-holochain false` (plus an
admin credential, or `--insecure-no-admin-credential` in tests) for local,
standalone, Docker and test setups.

These are the bootstrap languages of the `local` universe: `seeds/local.json` holds their
addresses and the language-language bundle (`languages.mjs` computes them, and
`node scripts/build-universe-seeds.mjs local` at the repository root writes the seed; change a
language here and rerun it). `ad4m-executor init --universe local` uses that seed with no file.
The seed names only loopback services; `pnpm local up` starts them (`scripts/local-universe/README.md`).

## Built languages

The seed's language-language, neighbourhood language and file storage language are not the plain-JS ones. They are
`bootstrap-languages/language-language`, `neighbourhood-language` and `centralized-file-storage`, built with
`AD4M_UNIVERSE=local`, the same sources the development, staging and production universes use. The build replaces
`@ad4m-universe:bootstrapStoreGateway@` with the gateway of `universes.json` (`local.bootstrapStoreGateway`,
`http://127.0.0.1:8787`), so the local universe differs from them by that URL only. They keep the
spaces, languages and files in the gateway (`bootstrap-store-gateway/`), so every executor of the universe finds
the spaces, languages and files another published. Only the agent language still uses a shared folder.

The executor reads every system language through its language-language, so the gateway must hold them: `pnpm local up`
starts it and then puts them there (`publishLocalLanguages` in `languages.mjs`: each bundle under its address, its meta
under `meta-<address>`). The local gateway checks a membrane (`STORE_KEYS` is the local identity store's key), as the deployed
ones do, so `up` writes with the gateway's `REPLACE_TOKEN`, which it keeps in the state folder's `secrets.json`; an executor's
write (a neighbourhood, a language, a file) needs a pass of that store, which every identity the store admitted gets (`DENY_DIDS` aside). An executor on `--universe local` therefore needs `pnpm local up` (or a gateway on that address
that holds these keys). The plain-JS `language-language.js`, `neighbourhood-language.js` and `file-storage-language.js` stay
for the integration tests (`tests/js`), which run without a gateway.

`gateway-language-language.js`, `gateway-neighbourhood-language.js`, `gateway-file-storage-language.js` and
`server-link-language.js` are build outputs, not hand-written files. `built-languages.json` records the SHA-256 of each build
and of the files it is built from (`BUILT_LANGUAGES` in `languages.mjs`), with the `local` entry of `universes.json`
(the URLs the build writes into the bundle). The seed script refuses to write or check the `local` seed
when a hash differs. CI runs that check on every pull request (`deploy-scripts`). Rebuild one after you change its
sources, `universe-build.ts`, `ad4m-ldk/js` or the URL it names:

```sh
pnpm --filter @coasys/ad4m-ldk build
for language in language-language neighbourhood-language centralized-file-storage server-link-language; do
  (cd bootstrap-languages/$language && AD4M_UNIVERSE=local deno run --allow-all esbuild.ts)
done
cp bootstrap-languages/language-language/build/bundle.js bootstrap-languages/local/gateway-language-language.js
cp bootstrap-languages/neighbourhood-language/build/bundle.js bootstrap-languages/local/gateway-neighbourhood-language.js
cp bootstrap-languages/centralized-file-storage/build/bundle.js bootstrap-languages/local/gateway-file-storage-language.js
cp bootstrap-languages/server-link-language/build/bundle.js bootstrap-languages/local/server-link-language.js
node bootstrap-languages/local/languages.mjs record-builds
node scripts/build-universe-seeds.mjs local
```

`node ../../scripts/build-universe-seeds.mjs local` writes `seeds/local.json` from these files; `all --check`
fails when the committed seed is out of date.

## Link languages of the seed

The seed lists two known link languages, in this order:

1. `server-link-language.js`: the build of `bootstrap-languages/server-link-language` for the `local`
   universe. It syncs a space through the link server of the universe (`linkServer` in `universes.json`,
   `http://127.0.0.1:3456`), so two executors on the universe share a space (they find each other's
   neighbourhoods and languages in the gateway). Its meta declares the template
   parameters `SERVER_URL` and `UID`. WE offers a template with `SERVER_URL` first, and fills `SERVER_URL` from
   `runtime.info`.
2. `link-language.js`: the plain-JS link language. It keeps links in one executor. It needs no link server,
   so a space of one executor works with `--no-link-server`.

Both are in the gateway ("Built languages" above). The seed script also refuses a server link build that does not name the seed's
link server.

The link server must admit the executors of the universe: `pnpm local up` starts it with `--auto-admit`
(its default, `allowlist`, refuses every agent except the admin of a room). The executor that creates a
neighbourhood loads the link language before the URL exists, because the first member of a room is its
admin. A joiner waits for the perspective state `LINK_LANGUAGE_INSTALLED_BUT_NOT_SYNCED` or `SYNCED`
before it uses the space.

Two executors find each other's neighbourhoods and languages through the universe's gateway, so executors on two
computers need a reachable gateway at `127.0.0.1:8787`, as the universe's services are loopback.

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

The plain-JS `language-language.js`, `neighbourhood-language.js` and `agent-language.js`
accept one language setting, `storagePath`. The seed uses it for `agent-language.js` only (the launcher's executors share one
folder of agent profiles); the integration tests (`tests/js`) use it for all three. Put it in `<data>/ad4m/languages/<address>/settings.json`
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
