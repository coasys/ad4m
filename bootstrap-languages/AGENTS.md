# bootstrap-languages — agent guide

## bootstrap-languages/*/esbuild.ts: the `@coasys/ad4m-ldk` relative path

Every `bootstrap-languages/*/esbuild.ts` resolves `@coasys/ad4m-ldk` via a
hardcoded relative path from the language's own directory. Inside this monorepo
that path must be `../../ad4m-ldk/js/lib/index.js` (two levels up:
`bootstrap-languages/<lang>/` → `bootstrap-languages/` → repo root →
`ad4m-ldk/js/lib/index.js`) — this convention applies to all bootstrap-languages.
Verify with:

```bash
grep -n "ad4m-ldk/js/lib" bootstrap-languages/*/esbuild.ts
```

If you copy/scaffold a language from a **standalone repo** (one developed as
a sibling checkout next to `ad4m/`, e.g. via `ad4m-link-language-template`),
its `esbuild.ts` and `tsconfig.json` `paths` will default to a sibling-repo
path like `../ad4m/ad4m-ldk/js/lib/index.js` instead — that resolves to a
nonexistent location once the language lives inside the monorepo and must be
repointed to the `../../ad4m-ldk/...` form in both files before `build`/
`typecheck` will work. (`bootstrap-languages/server-link-language` needed
this fix when imported from its standalone repo.)

## Every universe has its own languages

A universe is one deployment's own set of bootstrap languages, defined by a hashed bootstrap seed;
its names in code and configuration are `AD4M_UNIVERSE`, `--universe`, `universes.json` and
`seeds/<name>.json`. A bootstrap language is built for one universe, `AD4M_UNIVERSE=<development|staging|production|local>`
(else `seeds/default-universe.txt`), so its hash is that universe's alone. Do not hard-code a
service URL in a language source: write it as a token in a string, `"@ad4m-universe:<field>@"`
(a field of `universes.json`, for example `bootstrapStoreGateway` or `linkServer`), and add
`universeBuild()` from `universe-build.ts` to the language's `esbuild.ts` (`plugins: [universe.plugin, ...]`,
`banner: universe.banner`). A Holochain DNA gets the universe from `hc-dna-build.sh`
(`network_seed: ad4m-universe-<universe>`); the Rust agent language from
`centralized-agent-language/rust-impl/inline.mjs`. A new language that goes into a seed follows
the same rules, or two universes would share its hash. `node scripts/build-universe-seeds.mjs all --check`
fails on a seed that shares a language with another. The build refuses an unknown `AD4M_UNIVERSE`
and a service URL that is not https (only `local` may use loopback http); `deno test --allow-read
--allow-env bootstrap-languages/universe-build.test.ts` pins both.

`local/` holds the languages of the `local` universe: `languages.mjs` computes their
addresses, `scripts/build-universe-seeds.mjs local` writes `seeds/local.json` from them.
`local/server-link-language.js`, `gateway-language-language.js`, `gateway-neighbourhood-language.js` and
`gateway-file-storage-language.js` are not plain JS written by hand: they are the builds of
`server-link-language`, `language-language`, `neighbourhood-language` and `centralized-file-storage` for the `local`
universe (its URLs are in `universes.json` `local`; the last three keep their data in the local gateway, as the
other universes' do in theirs, and `pnpm local up` puts the seed's languages in it).
After you change one of those four, `universe-build.ts`, `ad4m-ldk/js` or a URL they name, rebuild it, record it
(`node bootstrap-languages/local/languages.mjs record-builds`) and rerun the seed script
(`bootstrap-languages/local/README.md`). The seed script, and so `deploy-scripts` in CI, refuses a
bundle built from sources that have changed since.
`local/agent-language.js` serves the identity interface by `httpFetch` to the `storeUrl` setting,
like `centralized-agent-language`; after you change it, rerun the seed script (its address changes)
and `node --test local/tests/*.test.mjs`.

The seed's `fileStorageLanguage` is `centralized-file-storage` (`fileStorageLanguage` in
`cli/seed_proto.json`); `generate-bootstrap` writes its published address into the seed, and clients
name it by the system alias `file-storage`, never by an address.
