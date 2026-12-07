# Access checks

An **access check** applies a session's grant to one call: a capability check plus an ownership check. On RPC, each method registers one **method guard** (`Guard`), and dispatch runs it before the handler. MCP tools run the same guards, each event names its audience and capability, and language ops take the agent from the language runtime. This page lists where each check lives, so that a reader can study one surface at a time.

**Why:** A guard declared where the method registers makes every method state who may call it, and the executor does not start with a method that has none. Missing and not yours give one answer, 404, so a caller cannot learn which ids exist.

**Parent:** [Access](README.md)

<details><summary>How it works</summary>

`HandlerMap::dispatch`: method (404) → params fit the contract (400) → for a bot's session, the [bot grant](../identity/person-identity/bots/grant.md) check → the guard's capability, for every guard but `Open` and `Operator` (403) → the guard's rule → for a `.local_only()` method, the operator on this machine only (403 `LOCAL_ONLY`) → the handler. For a custody session, its method list (`identity::custody::admit_call`, 403) takes the place of the guard and the local-only check ([Custody channel](../identity/person-identity/client-flows/custody-channel.md)).

| Guard | Rule after the capability |
|---|---|
| `Open` | none, and no capability: the handler decides (`runtime.info`, `user.logout`) |
| `Operator` | the operator only, else 403; no capability check |
| `Cap(cap)` | none: any session that holds `cap`; the handler acts as `ctx.acts_as()` |
| `CapAnyPointer(cap)` | none, but `cap` needs to match on one pointer only; the handler narrows its answer to the pointers the session may read (`perspective.all`) |
| `Executor(cap)` | the operator or a grant on the main agent, else 403 (calls on the executor itself) |
| `UserOrOperator(cap)` | the operator or a session on a managed agent; a grant on the main agent gets 403 (`identity.cosignIncept`, `identity.publish`, `identity.record`, `identity.recordPut`, `identity.requests`, `identity.postRequest`, `identity.deleteRequest`) |
| `UserLoginOrOperator(cap)` | the operator or a managed agent's login session; every other grant gets 403 (`identity.unlinkSelf`) |
| `Owns { cap, id, owner }` | the resource that `id` names exists and the session's agent owns it (`guards::owns`), else 404; the operator reaches all |

`Owner` kinds: `Perspective` (its `owners`; none: the main agent), `Task` (`tasks.agent_did`; none: the main agent), `Grant` (`agent.revokeToken`, `agent.removeApp`), `Request` (a pending capability request, `agent.permitCapability`), `AiSession` (its `owner_did`; none: the main agent). A method flagged `.or_null()` (`perspective.get`, `perspective.snapshot`) answers `null` in place of 404.

| Surface | Capability check | Ownership check | Denied answer |
|---|---|---|---|
| RPC method | its `Guard` | its `Guard` (`Owns` → `get_perspective_with_access` → `can_access_perspective_with_did` for a perspective) | 403, or 404 for a resource |
| MCP tool that wraps an RPC method | the method's guard, through the shared handler map (`shared_handler_map`) | the same | the method's status, as JSON (`method_error`) |
| MCP tool without an RPC method | `Guard::perspective(perspective_query_capability)` to read, `perspective_update_capability` to write | the same guard (`get_readable_perspective`, `get_writable_perspective`) | the same |
| Event stream ([Events](../interfaces/events.md)) | any authenticated session; per event `Event::capability` (`Topic::capability`), except for the custody service | the event's `Audience`, which the publisher names; `Session::may_receive` | event not sent |
| Live query updates | at subscribe | the subscribing RPC connection only | — |
| Language ops (JS) | none: language code is trusted with the ops; it cannot publish executor events | signs as the call's agent (its call token); `agent_create_signed_expression_for_user` checks the call's user | error |

Ownership rule (`can_access_perspective_with_did`):

- A managed agent reaches only perspectives whose handle names its DID as owner.
- The main agent reaches unowned perspectives and those it owns.
- The operator skips the check.

A bot's session passes two checks: its [bot grant](../identity/person-identity/bots/grant.md), at each method call, `events.watch`, event and perspective that an MCP tool takes, and then the checks of this page. A bot can call only some [MCP](../interfaces/mcp-server.md) tools, and no HTTP route.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/api/guards.rs](../../../rust-executor/src/api/guards.rs): `Guard`, `Owner`, `IdParam`, `owns`, `OPERATOR_ONLY`, `LOCAL_ONLY`.
- [rust-executor/src/api/ws_handler.rs](../../../rust-executor/src/api/ws_handler.rs): `HandlerMap::dispatch`, `admit`, `admit_entry`, `admit_guarded` (the bot grant, the guard and the local-only check), `local_only`, `require_guards`, `shared_handler_map`.
- [rust-executor/src/bots/mod.rs](../../../rust-executor/src/bots/mod.rs): `admit`, `admit_watch`, `delivery` (the checks of a bot's session).
- [rust-executor/src/api/perspectives_ws.rs](../../../rust-executor/src/api/perspectives_ws.rs): `get_perspective_with_access`, `guarded_perspective`, `check_credits`.
- [rust-executor/src/helpers.rs](../../../rust-executor/src/helpers.rs): `can_access_perspective`, `can_access_perspective_with_did`.
- [rust-executor/src/mcp/tools/mod.rs](../../../rust-executor/src/mcp/tools/mod.rs): `call_method`, `admit_method`, `get_readable_perspective`, `get_writable_perspective`, `method_error`.
- [rust-executor/src/events.rs](../../../rust-executor/src/events.rs): `Topic::capability`, `Audience`; [rust-executor/src/api/events_ws.rs](../../../rust-executor/src/api/events_ws.rs): `build_event_stream`; [event_interest.rs](../../../rust-executor/src/api/event_interest.rs): `events.watch`.
- [rust-executor/src/runtime_service/notification_access.rs](../../../rust-executor/src/runtime_service/notification_access.rs): notification grants.
- [rust-executor/src/js_core/agent_extension.rs](../../../rust-executor/src/js_core/agent_extension.rs): agent ops for language code; [pubsub_extension.rs](../../../rust-executor/src/js_core/pubsub_extension.rs): the refused publish op.
- [rust-executor/src/api/AGENTS.md](../../../rust-executor/src/api/AGENTS.md): the generated guard table of every method; [rust-executor/src/mcp/AGENTS.md](../../../rust-executor/src/mcp/AGENTS.md): the MCP rules.
- [rust-executor/src/api/tests/method_matrix_tests.rs](../../../rust-executor/src/api/tests/method_matrix_tests.rs), [method_matrix_mcp_tests.rs](../../../rust-executor/src/api/tests/method_matrix_mcp_tests.rs): every method and wrapping tool as each kind of caller.

</details>
