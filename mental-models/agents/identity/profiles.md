# Agent profiles

An **agent profile** is a DID, its **public perspective** (signed links that describe the agent) and the address of its **direct-message language** (the `Agent` type in the SDK). The executor stores the profile on disk and publishes it as an expression of the **agent language**, keyed by the DID. `agent.byDid` reads the main agent's profile from memory. Other DIDs go through the controller's agent-language cache.

**Why:** Other agents find a profile by DID alone. The agent language behind the lookup can be a Holochain DNA, a central service or a local stub. The default agent language (`centralized-agent-language`) writes agent records with `PUT /v1/agents/{did}` to the identity store selected by `storeUrl`. The language has no default store. With no `storeUrl`, every call is `invalid` (`store-url`) and sends nothing ([Agent languages](../../languages/other-kinds/agent-languages.md)).

**Parent:** [Identity](README.md)

<details><summary>How it works</summary>

| Agent | Stored in | Published by |
|---|---|---|
| Main agent | `ad4m/agent.json` (`AgentStore.agent`); `ad4m/agentProfile.json` is read first if it exists | `spawn_main_agent_publish` after `agent.generate` / `agent.unlock`; `agent.updateProfile` |
| Managed agent | `ad4m/users/<email>/profile.json` (named by email, because a DID contains `:`; `user_profile_path`) | `user.create`; `agent.updateProfile` in a user session; `publish_managed_profiles` after the main agent unlocks |

1. `agent.updateProfile { publicPerspective?, dmLanguage? }` needs `agent/UPDATE`. A user session updates only its own profile (`update_user_profile`). Any other session updates the main agent's profile.
2. RPC turns each link into a `DecoratedLinkExpression` with `link_expression_input_to_decorated`. That function drops the caller's `valid` field and verifies the signature on this executor.
3. `AgentService::publish_agent_to_language(ctx)` strips link decorations and calls `expression_create` on the agent language as that agent. A process-wide lock (`AGENT_PUBLISH_LOCK`) makes the last publish carry the latest profile. The lock serialises the publishes of all agents on the executor. When the agent's key speaks for a `did:scid` person, `publish_profile` then publishes the **person profile** under the `did:scid` (`publish_person_profile`, `PUT /v1/agents/{did:scid}` through the agent language). A failure there is logged, and the next publish tries again ([Person identity](person-identity/README.md)).
4. `agent.byDid(did)` answers the main agent's DID from memory. Other DIDs, including managed agents on this executor, go through `get_expression`. Its agent-language cache keeps found profiles for 5 minutes and missing profiles for 60 seconds. Each returned expression is verified again, and `agent_by_did` calls `verify_link_signatures` on that perspective's links. See [Expressions and addresses](../../languages/expressions/README.md).
5. `agent.get` answers `AgentWithIdentity { agent, identity }`: `identity` is the `did:scid` the agent speaks for, or none.
6. The SDK's `AgentClient.mutatePublicPerspective` builds the new link set, then calls `agent.updateProfile`.
7. `agent-updated` events carry the new profile.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/api/agent_ws.rs](../../../rust-executor/src/api/agent_ws.rs): `agent.get`, `agent.byDid`, `agent.byDIDs`, `agent.updateProfile`, `update_user_profile`, `publish_agent_updated`.
- [rust-executor/src/agent/mod.rs](../../../rust-executor/src/agent/mod.rs): `publish_agent_to_language`, `publish_profile`, `publish_managed_profiles`, `get_agent_for_context`, `user_profile_path`, `load_managed_agent_profile`, `store_managed_agent_profile`, `agent_to_publish_json`.
- [rust-executor/src/identity/person.rs](../../../rust-executor/src/identity/person.rs): `person_record`, `publish_person_profile`.
- [rust-executor/src/types/domain.rs](../../../rust-executor/src/types/domain.rs): `Agent`, `Perspective::verify_link_signatures`.
- [core/src/agent/AgentClient.ts](../../../core/src/agent/AgentClient.ts) and [core/src/agent/Agent.ts](../../../core/src/agent/Agent.ts): SDK side.
- [rust-executor/src/mcp/tools/profiles.rs](../../../rust-executor/src/mcp/tools/profiles.rs): profile tools for MCP clients.
- [bootstrap-languages/agent-language/](../../../bootstrap-languages/agent-language), [bootstrap-languages/centralized-agent-language/](../../../bootstrap-languages/centralized-agent-language): agent languages; see [Bootstrap languages](../../languages/runtime/bootstrap-languages.md). [agents.rs](../../../bootstrap-languages/centralized-agent-language/rust-impl/src/agents.rs): `create` (`PUT /v1/agents/{did}`); [store.rs](../../../bootstrap-languages/centralized-agent-language/rust-impl/src/store.rs): `storeUrl`.
- [rust-executor/src/languages/mod.rs](../../../rust-executor/src/languages/mod.rs): `get_expression`; [agent_profile_cache.rs](../../../rust-executor/src/languages/agent_profile_cache.rs): `FOUND_TTL`, `NOT_FOUND_TTL`.

</details>
