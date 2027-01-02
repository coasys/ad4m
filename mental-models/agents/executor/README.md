# Executor

The **executor** is the ADAM process (crate `ad4m-executor`, lib `rust_executor`). It hosts the agents, runs the perspectives, the language runtimes and the executor services, and serves the APIs. The operator starts it with `ad4m-executor run`, or an app embeds it: the **launcher** (`ui/`) does, and no release ships it. The same crate builds for wasm32 as the [web executor](web/README.md): on that target the crate root is `lib_wasm.rs`, and the `web-executor` crate exposes in-memory boot and RPC dispatch through wasm-bindgen, with nothing stored on disk ([Web executor boot](web/boot.md)).

**Why:** One process holds everything an agent needs, so an agent's data stays on the machine that runs it. Multi-user mode runs many agents on the same code paths, so a host can serve users who run no executor. Who may act on the executor is on [Access](../access/README.md).

**Releases** ship the executor and CLI as binaries, and the Coasys app, the Coasys browser from the commit pinned in `browser.ref` built against the same ad4m commit: the Electron app (executor and `ad4m-custody` inside) and the web app; there is no phone app until the browser has a phone build. The docs site is released with them. Every build belongs to one universe, fixed when it is built: a production release compiles in the production seed (the production store and `"network": "production"`), a staging release the seed sealed as `"network": "staging"`, every other build the committed development seed (the development store `store-dev`, `"network": "development"`). Each universe has its own data folder and custody keys, so the three run side by side on one computer. Which store a build uses and which seeds it refuses are on [Bootstrap languages](../../languages/runtime/bootstrap-languages.md). The apps of the three universes have different identities (name, application id), data folders (`~/.coasys-browser-dev`, `~/.coasys-browser-staging` and `~/.coasys-browser`) and custody folders and secret-store item names (`ad4m-custody --universe`), so one machine runs all three and they share none of that: the machine's ports and the OS keychain itself are still shared. The folders of the earlier Coasys app (`~/.coasys`, `~/.coasys-staging`) are not these: the browser does not read them, so a profile made in that app does not appear in it.

**Parent:** [Agents](../README.md)

## Parts
- [Executor startup](startup.md): the boot order in `run()`, the first `agent.generate`, unlock, shutdown.
- [Executor config](config.md): `Ad4mConfig` and where it comes from: config file, environment, flags, secrets, defaults.
- [Executor data](data.md): the files under the app data path, and the shared backends of hosted mode.
- [Managed agents](managed-agents.md): multi-user mode: user accounts, sign-up and login, how a managed agent acts.
- [Tenants](tenants.md): a multi-user executor serves a person's identity as a device: join gate, states, leave, usage, export and import.
- [Executor services](services/README.md): the Rust modules that are not languages: AI, SFU, Holochain, billing, runtime service.
- [Universes](universes.md): development, staging, production, local; the compiled seeds, universe selection and the seed hash.
- [Executor runtime](runtime.md): `crate::rt`, the tasks, clocks and timers. Native uses tokio. The web executor uses the JS event loop.
- [Web executor](web/README.md): the wasm32 build. It compiles the agent, the perspectives, the database and the wallet, and stubs the modules it does not run.

<details><summary>How it works</summary>

```
ad4m-executor run ──┐                    ┌── launcher (ui/src-tauri) embeds rust_executor::run
                    ▼                    ▼
              Ad4mConfig ──► rust_executor::run()
                                 │
     ┌───────────────┬───────────┼──────────────────┬───────────────┬────────────────┐
     ▼               ▼           ▼                  ▼               ▼                ▼
 wallet + db     AgentService  LanguageController  perspectives   executor        API threads
 backends        (main agent)  (Deno runtimes)     (Oxigraph)     services        RPC :12000, MCP :3001, dapp :8080
```

| Executor | Main agent | Managed agents | Operator |
|---|---|---|---|
| one process | one, created by `agent.generate` | zero or more, one per `users` row | whoever holds the admin credential, or logs in with a key of the operator record's identity ([Operator and main agent](../access/operator-and-main-agent.md)) |

`AgentService` holds the main agent. Managed agents are rows of the `users` table, reached through static functions in `agent/mod.rs` ([Identity](../identity/README.md)).

Every service is a global singleton (`lazy_static`, `OnceLock` or `OnceCell`): the database (`db_backend()` over `Ad4mDb`), `AgentService`, `LanguageController`, `AIService`, the pub/sub bus, the grants, the perspective registry. One process therefore runs one executor, and unit tests run serially.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/](../../../rust-executor) and its [AGENTS.md](../../../rust-executor/AGENTS.md): the module map.
- [rust-executor/src/lib.rs](../../../rust-executor/src/lib.rs): `run()`, the boot order.
- [rust-executor/src/config.rs](../../../rust-executor/src/config.rs): `Ad4mConfig`.
- [cli/src/ad4m_executor.rs](../../../cli/src/ad4m_executor.rs): the `ad4m-executor` binary.
- [ui/src-tauri/src/lib.rs](../../../ui/src-tauri/src/lib.rs): the launcher, which embeds the executor, holds the admin credential and shows the operator's UI.
- [.github/workflows/build-apps.yml](../../../.github/workflows/build-apps.yml) and [scripts/build-browser.sh](../../../scripts/build-browser.sh): what a release builds, called by `release.yml` (production on `main`, staging on `staging`).
- [scripts/fmt.sh](../../../scripts/fmt.sh): formats the workspace, then runs rustfmt on `lib_native.rs` and `lib_wasm.rs`. `cargo fmt` does not follow the `include!` in [lib.rs](../../../rust-executor/src/lib.rs).

</details>
