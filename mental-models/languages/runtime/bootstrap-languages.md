# Bootstrap languages

The **bootstrap seed** (`BootstrapSeed`) is a JSON file that names the languages an executor starts with: the language language bundle (inline), the addresses of the agent, neighbourhood, perspective and file storage languages and of the direct message template, the **known link languages**, the trusted agents, the universe's identity store (`identityStore`: URL and store keys) and the `network` key, which names the universe it belongs to (`development`, `staging`, `production` or `local`; none means staging; the committed default seed is development's and a release seals it). A hashed bootstrap seed defines a **universe**, and every universe has bootstrap languages of its own: the same sources, built per universe with that universe's service URLs and name in the bundle, so no two seeds share a language hash or a language-language bundle. An executor build compiles in every seed and runs no seed of another universe than the one it is selected for; a production build uses the compiled-in store, not the `identityStore` of the seed it loads. **Bootstrap languages** are the packages in `bootstrap-languages/` that the seed points at.

**Why:** A new executor must reach its universe's services before it can install anything. The seed gives it the one bundle it cannot fetch (the language language) and the addresses of the rest. A different seed gives a different universe: the local seed runs ADAM with no Holochain and no central services.

**Parent:** [Language runtime](README.md)

<details><summary>How it works</summary>

When the seed languages load (the executor's whole boot order is on [Executor startup](../../agents/executor/startup.md)):

1. `init` writes the seed to `<data>/mainnet_seed.seed` (the built-in `seeds/<universe>.json`, or `--bootstrap-seed <file>`), and its provenance to `<data>/mainnet_seed.origin`: `built-in <seed hash>` or `operator <seed hash>`. At every start `run` refreshes a stale seed — but only one the record proves built-in; a folder an older `init` wrote has no record and keeps its seed, which may be an operator's ([Executor startup](../../agents/executor/startup.md) for the order, [Executor data](../../agents/executor/data.md) for the files). `RuntimeService::init_global_instance` reads the seed; a seed that fails to load refuses the start (exit 78).
2. On agent generate or unlock (`agent_ws.rs`), `load_core_system_languages` loads the language language from the inline bundle, then the agent, neighbourhood, perspective and file storage languages by address, in parallel, and registers the aliases.
3. With `run_holochain`, `conductor_startup.rs` starts the Holochain conductor in the background and, once the system languages have loaded, runs `load_link_and_installed_languages` (not with `language_language_only`): the known link languages, then every other `languages/<addr>/bundle.js`. Without `run_holochain`, neither runs at unlock.

`ad4m-executor dev --universe <universe> generate-bootstrap` builds the seed of one universe from [cli/seed_proto.json](../../../cli/seed_proto.json), which names the languages only. The publishing agent must be in the universe's `trustedAgents` (`universes.json`); the seed it writes is `seeds/<universe>.json`, with that universe's services and identity store from its compiled-in seed, and the languages published to that universe's store. `local` has no publish: `scripts/build-universe-seeds.mjs local` writes its seed from `bootstrap-languages/local`. It works in `~/.ad4m-publish` with the universe's suffix, which holds a copy of the publishing agent. On a push to dev that changes the proto or a language it names, and as the first job of every release ([release.yml](../../../.github/workflows/release.yml), on staging and main), the [bootstrap-publish.yml](../../../.github/workflows/bootstrap-publish.yml) workflow builds the languages for that branch's universe (dev: development, staging: staging, main: production; `AD4M_UNIVERSE`, [universe-build.ts](../../../bootstrap-languages/universe-build.ts)), publishes them with that universe's GitHub environment, and commits its seed to the same branch (or to the PR `bootstrap-seed/<branch>`):

| Role | Package |
|---|---|
| language language | `language-language` (Cloudflare KV) |
| agent language | `centralized-agent-language` (the identity store, HTTP) |
| neighbourhood language | `neighbourhood-language` (Cloudflare KV) |
| perspective language | `perspective-language` |
| direct message template | `direct-message-language` (Holochain) |
| known link languages | `p-diff-sync`, `server-link-language` |
| file storage language | `centralized-file-storage` (Cloudflare KV; `fileStorageLanguage` in the seed, `file-storage` alias) |
| also published | `file-storage` (Holochain, published as `holochainFileStorageLanguage`), `eas`, `embedding-vector-language` |

On a deployed universe's seed, the language language and the neighbourhood language use that universe's Cloudflare Worker (`bootstrapStoreGateway`), and the agent language calls the identity store over HTTP. The Worker takes a write only with a membrane: the executor's `fetch` adds it to each write a language sends to a service of the seed (see [Universes](../../agents/executor/universes.md)), so the bundles do not change. The link layer offers both a peer-to-peer option (p-diff-sync) and a server option (the server link language).

`seeds/local.json` holds the languages of `bootstrap-languages/local` (written by `scripts/build-universe-seeds.mjs local`): its language language, neighbourhood language and file storage language are the real ones built for the local universe, so they use the local gateway like any universe's; `pnpm local up` puts the seed's languages in that gateway. Its first known link language is the `server-link-language`, built for the local link server (`bootstrap-languages/local/server-link-language.js`): a space of the local universe syncs through the link server, so two executors share it when they find each other's neighbourhoods and languages in the gateway. The plain-JS link language is the second one; it keeps links in one executor.

</details>

<details><summary>Where in the code</summary>

- [seeds/](../../../seeds), [rust-executor/src/globals.rs](../../../rust-executor/src/globals.rs) (`MAINNET_JSON`), [rust-executor/src/init.rs](../../../rust-executor/src/init.rs) (`write_seed_config`).
- [rust-executor/src/runtime_service/mod.rs](../../../rust-executor/src/runtime_service/mod.rs): `BootstrapSeed`, `RuntimeService`, known link languages (seed + DB table `known_link_languages`).
- [rust-executor/src/languages/mod.rs](../../../rust-executor/src/languages/mod.rs): `load_core_system_languages`; [conductor_languages.rs](../../../rust-executor/src/languages/conductor_languages.rs).
- [rust-executor/src/holochain_service/conductor_startup.rs](../../../rust-executor/src/holochain_service/conductor_startup.rs), [rust-executor/src/api/agent_ws.rs](../../../rust-executor/src/api/agent_ws.rs): when the loads run.
- [cli/seed_proto.json](../../../cli/seed_proto.json), [cli/src/dev.rs](../../../cli/src/dev.rs) (`GenerateBootstrap`), [cli/src/bootstrap_publish.rs](../../../cli/src/bootstrap_publish.rs): publish a universe's languages and write its seed.
- [bootstrap-languages/](../../../bootstrap-languages), [bootstrap-languages/local/](../../../bootstrap-languages/local): packages.

</details>