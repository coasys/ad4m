# Language controller

The **language controller** (`LanguageController`) is the executor's one registry of loaded languages. It maps a language address to a `LanguageRuntimeHandle` and resolves aliases. It is the only way Rust code calls into a language.

**Why:** One owner for all runtimes gives one place to resolve aliases, cache names and capability sets, and tear runtimes down. It is a `lazy_static` global singleton (`LanguageController::global_instance` in [languages/mod.rs](../../../rust-executor/src/languages/mod.rs)). It is not an [executor service](../../agents/executor/services/README.md), but it is held the same way as several of them, for example the AI service (`AI_SERVICE` in [ai_service/mod.rs](../../../rust-executor/src/ai_service/mod.rs)).

**Parent:** [Language runtime](README.md)

<details><summary>How it works</summary>

State is shared through `Arc`, so a clone of `LanguageController` is cheap. The registry fields use Tokio mutexes; the agent-profile cache uses a standard mutex.

| Field | Holds |
|---|---|
| `runtimes` | address → `LanguageRuntimeHandle` |
| `system_addresses` | `SystemLanguageAddresses`: language language, agent, neighbourhood, perspective, and the set of system addresses |
| `language_aliases` | `did`, `lang`, `neighbourhood`, `perspective`, `file-storage` → address |
| `language_names` | address → name, for log lines |
| `installs` | address → lock; `install_language` holds it, so one install of a language runs at a time |
| `agent_profiles` | `(language address, DID)` → cached profile or missing answer; see [Expressions and addresses](../expressions/README.md) |

Calls:

1. `call_language(addr, js, ctx, kind)` resolves the alias and sends `Execute(js, ctx, kind)`.
2. `execute_on_language(addr, js)` sends `AgentContext::main_agent()` as an ordered call; `execute_on_language_with_context(addr, js, ctx)` sends the caller's `AgentContext` as an ordered call.
3. `Language::new(addr)` (in `language.rs`) is the typed wrapper for link-language calls: `commit`, `sync`, `current_revision`, `render`, `set_local_agents`, `others`, telepresence. Each method checks the cached language capability set first and returns a default when the language lacks that language capability.
4. Every `Language` method sends `AgentContext::main_agent()`, so link-language calls run as the main agent; `others`, the online-agent list, signals and broadcasts run as concurrent calls. Inside the language, `agentDid()` returns the main agent's DID, also for a neighbourhood that a managed agent owns. A link language learns the local owners of its neighbourhood through `peersSetLocal` and `agentGetAllLocalUserDids` ([Managed agents](../../agents/executor/managed-agents.md)).

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/languages/mod.rs](../../../rust-executor/src/languages/mod.rs): `LanguageController`, `global_instance`, `call_language`, `execute_on_language[_with_context]`, `unload_language`, `reload_language`, `language_remove`, `get_installed_languages`, `write_settings`, `shutdown`.
- [rust-executor/src/languages/language.rs](../../../rust-executor/src/languages/language.rs): `Language`, the per-capability call wrappers.
- [rust-executor/src/languages/language_runtime_handle.rs](../../../rust-executor/src/languages/language_runtime_handle.rs): `LanguageRuntimeHandle::execute` (sends `AgentContext::main_agent()`), `execute_with_context`.
- [rust-executor/src/languages/error.rs](../../../rust-executor/src/languages/error.rs): `LanguageError`.
- [rust-executor/src/lib.rs](../../../rust-executor/src/lib.rs): boot order (`LanguageController` after V8 init).

</details>