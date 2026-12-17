# Executor services

An **executor service** is a Rust module inside the executor that is not a language. Each one has a global instance (or free functions) and its own RPC namespace. Some also expose ops to language isolates.

**Why:** These services need native code (GPU inference, WebRTC media, the Holochain conductor) or executor-wide state (credits, trust lists). A sandboxed language isolate cannot have either. The cost is a larger core with one access path per service.

**Parent:** [Executor](../README.md)

## Parts
- [AI service](ai.md): models on endpoints, one-click local AI, AI tasks, AI sessions and the OpenAI-compatible `/v1` API.
- [SFU](sfu.md): the WebRTC media server in the executor for neighbourhood calls, and cascades of SFUs.
- [Holochain service](holochain.md): the embedded conductor that Holochain languages and the Unyt DNA run on.
- [Billing and hosting](billing-and-hosting.md): compute credits per managed agent, host rates, top-ups through the Unyt DNA.

Email and the **runtime service** (bootstrap seed, trust and friend lists, notifications, `runtime.*` calls) have no page of their own; see the table below.

<details><summary>How it works</summary>

| Service | Global | RPC handlers | Reached by languages |
|---|---|---|---|
| AI | `AIService::global_instance()` | `api/ai_ws.rs` (`ai.*`), `api/openai_compat/` (`/v1`) | no |
| SFU | `get_sfu_service()` | `api/sfu_ws.rs` (`sfu.*`) | no |
| Holochain | `get_holochain_service()` and two softer accessors | none of its own | yes, 15 ops |
| Billing / Unyt | free functions in `billing.rs`, `unyt_service.rs` | `api/hosting_ws.rs` (`hosting.*`), `runtime.unyt*`, `runtime.setHostRates` | not directly; the Unyt app through the Holochain ops |
| Email | `EmailService` | through user signup and login | no |
| Runtime | `RuntimeService` (seed, trusted agents, known link languages, friends, outbox) | `api/runtime_ws.rs` (`runtime.*`: info, quit, restart, friends, notifications, export and import, link-language templates) | yes: `friends`, `add_message_outbox`, `get_trusted_agents` ops |

Direct messages go through each agent's inbox, the seed's direct-message template applied to the agent's DID ([Direct message language](../../../languages/other-kinds/direct-message-language.md)). `runtime.sendFriendMessage`, `runtime.inbox`, `runtime.setStatus` and `runtime.friendStatus` run as the calling agent, a managed user included, and a message arrives as the `direct-message` event: at once for a recipient hosted on the same executor, otherwise when it is signalled to an online recipient ([direct_messages/](../../../../rust-executor/src/direct_messages)). Only the main agent's sent messages are kept in the outbox. Each agent has its own friends; `runtime.addFriends` also readies each new friend's inbox, as the caller, and asks nothing of the friend.

Each RPC method of a service registers a guard. Some refuse user sessions (`Guard::Executor`, for example `ai.addModel`), some admit the operator only (`Guard::Operator`, for example `runtime.setHostRates`), and most `sfu.*` methods check a capability (`Guard::Cap`) ([Access checks](../../access/checks.md)).

The order in which `run()` starts the services is on [Executor startup](../startup.md). The Holochain conductor starts later, on agent generate or unlock.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/lib.rs](../../../../rust-executor/src/lib.rs): `run()`, `holochain_signal_receiver`, `build_sfu_gossip`.
- [rust-executor/src/ai_service/](../../../../rust-executor/src/ai_service), [rust-executor/src/sfu/](../../../../rust-executor/src/sfu), [rust-executor/src/holochain_service/](../../../../rust-executor/src/holochain_service).
- [rust-executor/src/billing.rs](../../../../rust-executor/src/billing.rs), [rust-executor/src/unyt_service.rs](../../../../rust-executor/src/unyt_service.rs), [rust-executor/src/email_service.rs](../../../../rust-executor/src/email_service.rs).
- [rust-executor/src/runtime_service/mod.rs](../../../../rust-executor/src/runtime_service/mod.rs): `BootstrapSeed`, `RuntimeService`; [runtime_service_extension.rs](../../../../rust-executor/src/runtime_service/runtime_service_extension.rs): its ops; [api/runtime_ws.rs](../../../../rust-executor/src/api/runtime_ws.rs): `runtime.*`.
- [rust-executor/AGENTS.md](../../../../rust-executor/AGENTS.md): module map.

</details>
