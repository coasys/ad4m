# Bootstrap languages

The **bootstrap seed** (`BootstrapSeed`) is a JSON file that names the languages an executor starts with: the language language bundle (inline), the addresses of the agent, neighbourhood and perspective languages, the **known link languages**, the trusted agents, the network's identity store (`identityStore`: URL and store keys) and the `network` it belongs to (`development`, `staging` or `production`; none means staging; the committed seed is development's and a release seals it). An executor build compiles in one seed and runs no seed of the other network; a production build uses the compiled-in store, not the `identityStore` of the seed it loads. **Bootstrap languages** are the packages in `bootstrap-languages/` that the seed points at.

**Why:** A new executor must reach the network before it can install anything. The seed gives it the one bundle it cannot fetch (the language language) and the addresses of the rest. A different seed gives a different network: the local seed runs ADAM with no Holochain and no central services.

**Parent:** [Language runtime](README.md)

<details><summary>How it works</summary>

When the seed languages load (the executor's whole boot order is on [Executor startup](../../agents/executor/startup.md)):

1. `init` writes the seed to `<data>/mainnet_seed.seed` (the built-in `seeds/<network>.json`, or `--network-bootstrap-seed <file>`). `RuntimeService::init_global_instance` reads it; a seed that fails to load refuses the start (exit 78).
2. On agent generate or unlock (`agent_ws.rs`), `load_core_system_languages` loads the language language from the inline bundle, then the agent, neighbourhood and perspective languages by address, in parallel, and registers the aliases.
3. With `run_holochain`, `conductor_startup.rs` starts the Holochain conductor in the background and, once the system languages have loaded, runs `load_link_and_installed_languages` (not with `language_language_only`): the known link languages, then every other `languages/<addr>/bundle.js`. Without `run_holochain`, neither runs at unlock.

`ad4m dev generate-bootstrap` builds the development seed from [cli/seed_proto.json](../../../cli/seed_proto.json). The proto's `trustedAgents` must include the publishing agent, and its `seedOutputs` is `seeds/development.json`. The seed it writes names the network of the build that ran it (`development` for an unsealed build) and takes its services and identity store from that network's compiled-in seed; `scripts/build-network-seeds.mjs` then propagates the language fields to the other networks' seeds. It works in `~/.ad4m-publish` with the network's suffix, which holds a copy of the publishing agent. On every push to dev that changes the proto or a language it names, the [bootstrap-publish.yml](../../../.github/workflows/bootstrap-publish.yml) workflow publishes the languages and commits the seed:

| Role | Package |
|---|---|
| language language | `language-language` (Cloudflare KV) |
| agent language | `centralized-agent-language` (the identity store, HTTP) |
| neighbourhood language | `neighbourhood-language` (Cloudflare KV) |
| perspective language | `perspective-language` |
| known link languages | `p-diff-sync`, `server-link-language` |
| also published | `file-storage`, `centralized-file-storage`, `eas`, `embedding-vector-language` |

On the default seed, the language language and the neighbourhood language use one Cloudflare Worker, and the agent language calls the identity store over HTTP. The link layer offers both a peer-to-peer option (p-diff-sync) and a server option (the server link language).

`bootstrap-languages/local/generate-seed.mjs` builds the local seed from `local/*.js`.

</details>

<details><summary>Where in the code</summary>

- [seeds/](../../../seeds), [rust-executor/src/globals.rs](../../../rust-executor/src/globals.rs) (`MAINNET_JSON`), [rust-executor/src/init.rs](../../../rust-executor/src/init.rs) (`write_seed_config`).
- [rust-executor/src/runtime_service/mod.rs](../../../rust-executor/src/runtime_service/mod.rs): `BootstrapSeed`, `RuntimeService`, known link languages (seed + DB table `known_link_languages`).
- [rust-executor/src/languages/mod.rs](../../../rust-executor/src/languages/mod.rs): `load_core_system_languages`; [conductor_languages.rs](../../../rust-executor/src/languages/conductor_languages.rs).
- [rust-executor/src/holochain_service/conductor_startup.rs](../../../rust-executor/src/holochain_service/conductor_startup.rs), [rust-executor/src/api/agent_ws.rs](../../../rust-executor/src/api/agent_ws.rs): when the loads run.
- [cli/seed_proto.json](../../../cli/seed_proto.json), [cli/src/dev.rs](../../../cli/src/dev.rs) (`GenerateBootstrap`), [cli/src/bootstrap_publish.rs](../../../cli/src/bootstrap_publish.rs): build the default seed.
- [bootstrap-languages/](../../../bootstrap-languages), [bootstrap-languages/local/](../../../bootstrap-languages/local): packages.

</details>