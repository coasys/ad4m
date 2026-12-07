# mcp/ — agent guide

Model Context Protocol server exposing AD4M to LLM agents (`rmcp`). Transport in
`server.rs`; `Ad4mMcpHandler` in `tools/mod.rs` implements `list_tools` /
`call_tool`.

## Auth: one `Session` per MCP session (`caller.rs`)

- Each MCP session has a `Caller` (in `McpContext`), which holds the
  `agent::session::Session` its token opened with `Session::open` — the same
  function RPC uses. The token comes from the `Authorization` header (`Bearer x`
  or raw `x`) or from a login tool (`login_email`, `verify_email_code`,
  `generate_jwt` → `store_token_and_respond`). A remembered session wins over a
  later header; a header replaces a session that stopped working.
- No token: `Session::open("")` again on every call — the operator on a loopback
  listener of an executor without an admin credential, anonymous otherwise. The
  listener's `ListenerReach` comes from the bound socket (`mcp_router` adds it as
  an extension); a request with a forwarding header reads as `Network`, as on RPC.
- A bot's session (`bots::registered`) may call only `AUTH_TOOLS` and
  `bots::BOT_MCP_TOOLS` (`bot-grant: ...` for any other tool). Its grant applies in
  the handler map for the tools that dispatch through it, and in the perspective
  helpers (below) for what reaches a perspective past the map: both run
  `api::ws_handler::admit_guarded`. A tool call's `reason` argument is the call's
  reason (`bots::MCP_REASON`), as `meta.reason` is on RPC. `call_tool` reads it from
  the raw arguments, for every tool; the `reason` field of a params struct only
  declares it in the input schema, so each bot tool that writes or joins has one.
- A bot writes past the map only through `get_logged_writable_perspective`, which
  returns the open activity log entry for the tool to settle (`execute_commands`).
  `get_writable_perspective` refuses a bot. A tool added to `BOT_MCP_TOOLS` that
  reaches past the map gets a row in the MCP matrix's bot tests.
- `call_tool` resolves the caller on every call and refuses non-`AUTH_TOOLS`
  calls unless the session works and is not anonymous. Tools read it through
  `session()` / `get_agent_context()` and the perspective helpers, which run
  `Session::check` again, so a token whose grant was revoked or removed (logout,
  `revokeToken`, `removeApp`) or that has expired (a renewal moves the expiry) is refused mid-session. The in-process harness (`harness_bridge.rs`) skips `call_tool`, so
  these helpers are the check there.
- Never resolve tokens in a tool (`decode_jwt`): ask the `Session`. A JWT acts as its
  grant's agent (`Principal::Agent`), the JWT of an operator-role grant (key login)
  as the operator; `auth_status` names a grant on the main agent
  `"app"` and one on a managed agent `"user"` on the wire, and a token without an active
  grant "no active grant".
- An interpretation pass holds a session instead of a token (`McpContext::with_session`):
  the caller's RPC session, or for a pass without a caller (the auto-processor's) an
  in-process session (`Session::in_process`, no token, no grant) acting as the
  perspective's owner — the user who owns it, otherwise the main agent — and either way
  limited to querying that perspective. Never the operator
  (`perspectives::interpretation::run::pass_mcp_context`). The pass is offered the read
  tools generated for its offered classes only, matched by exact name
  (`Ad4mMcpHandler::class_tool_names`), never a static tool.

## Tools that wrap an RPC method dispatch through the handler map

A tool that does the job of an RPC method calls it with
`call::<T>(method, params, failed)` (`tools/mod.rs`), which wraps `call_method`, decodes the
result into the contract's type, answers a refusal (401, 403, 404) as `method_error` and any
other failure as `failed` words it (`labelled`, `labelled_json`, or `method_error`), so each
tool keeps its own output shape without its own match arms. `call_method`: the shared handler map (`api::ws_handler::shared_handler_map`) runs the
method's contract check, its guard and its handler with a `RequestContext` built from the
caller's `Session` (`request_context`). The tool has no capability or ownership check of its
own. A tool that does its own work before the call (cloning a link language, resolving a flow
name, loading the file-storage language) runs `admit_method` first, so a refused caller
causes no side effect.

| Tool | RPC method |
|---|---|
| `list_perspectives`, `add_perspective` | `perspective.all`, `perspective.create` |
| `add_link` | `perspective.addLink` |
| `query_links`, `get_flows` | `perspective.queryLinks` |
| `add_model` | `perspective.registerShapes` |
| `add_flow` | `perspective.addLinks` (the flow's links and its `ad4m://has_flow` name link) |
| `flow_proposal_accept`, `flow_proposal_reject`, `flow_valid_outputs` | `perspective.acceptFlowProposal`, `.rejectFlowProposal`, `.flowValidOutputs` |
| `language_meta` | `language.meta` |
| `list_link_language_templates` | `runtime.linkLanguageTemplates` |
| `neighbourhood_publish_from_perspective`, `neighbourhood_join_from_url` | `neighbourhood.publish`, `neighbourhood.join` |
| `get_my_did`, `get_agent_profile` | `agent.get` |
| `get_agent_public_perspective` | `agent.byDid` (a DID), `agent.get` (none) |
| `set_agent_profile`, `set_agent_public_perspective` | `agent.get` + `agent.updateProfile` |
| `set_agent_profile_picture` | `expression.create` + `agent.get` + `agent.updateProfile` |
| `login_email`, `signup`, `request_login_verification`, `verify_email_code` | `user.login`, `user.create`, `user.requestVerification`, `user.verifyEmail` |
| `request_capability`, `generate_jwt` | `agent.requestCapability` + `agent.permitCapability`, `agent.generateJwt` |

- The login tools and the capability request run as a caller without a token
  (`call_without_token` in `auth.rs`): they obtain the session that replaces the MCP
  session's one. `agent.permitCapability` (the inline mint code) runs as the caller.
- Refusals answer `{"error": .., "status": <code>}` (`method_error`). A missing perspective
  and one that is not the caller's both answer 404 from the guard itself (D6); MCP remaps
  nothing.
- `api/tests/method_matrix_mcp_tests.rs` runs every wrapping tool as each method-matrix
  caller on each resource (`World::id(owner, target)`) and checks that it answers the status
  of its methods' guards, and that its first method answers the row's
  `Expect::{Granted, Forbidden, NotFound}`. Per-tool tests do not restate those rows; they
  pin only what the matrix does not (guard order before side effects, capability scoped to
  another perspective, the operator's list, functional round trips). A new tool goes into
  its `tools()` list or its `NOT_WRAPPED` list; `every_tool_is_classified` fails otherwise.
- The `instance_*` write tools (`_create`, `_update`, `_remove`, `_add_to_collection`,
  `_remove_from_collection`) call the same functions that `perspective.mutate` runs
  (`perspectives/instances/`), not the method: they keep their own text, worded from
  the shared typed results and errors, and their own guard (below, the same rule as the
  methods'), so the MCP matrix lists them with the perspective tools.
- Tools with no RPC method keep their own logic: `describe_perspective`, `execute_commands`
  (`PerspectiveInstance::execute_commands` after the `get_logged_writable_perspective` guard),
  `instance_query` /
  `instance_get`, `instance_transcript`, `add_child` and `get_children` (the built-in `Container`),
  `flow_state`, `flow_actions`, `generate_waker_query`, `get_mention_waker_config`, `get_documentation`, `auth_status`, and the dynamic per-class
  tools. Those that take a perspective get it through `get_readable_perspective` /
  `get_writable_perspective`, which run the guard of the perspective RPC methods,
  `Guard::perspective(perspective_query_capability | perspective_update_capability)`, on the
  caller's `RequestContext` (`Owns { Perspective }`) and answer refusals through
  `method_error`. So the operator
  reaches every perspective, a user only its own, an app the unowned and main-agent ones, with
  the capability RPC requires. A dynamic write tool checks the write rule before it looks up
  the class; `generate_dynamic_tools` lists classes of perspectives the caller may read
  (`may_read_perspective`). `every_perspective_tool_without_a_method_follows_the_perspective_rule`
  (in the MCP matrix tests) runs each of them as every matrix caller; a new perspective tool
  without an RPC method goes into its `perspective_tools()` list.
- `auth_status` reports the same resolved session (principal, did, capabilities,
  or the `AuthError`), so `authenticated` is true exactly when `call_tool`'s session
  check passes. A tool's own check can still refuse the call, and so can a bot's
  tool list and grant (above).

## Tool files (`tools/`)

| File | Tools |
|---|---|
| `mod.rs` | `Ad4mMcpHandler`, dispatch, perspective access helpers (`get_readable_perspective`, `get_writable_perspective`, `get_logged_writable_perspective`), SHACL link helpers |
| `auth.rs` | login / capability request flow |
| `perspectives.rs` | perspective + link CRUD |
| `instances/` | the static instance surface (the writes word the results of `perspectives/instances/`, shared with the `perspective.mutate` RPC method): `instance_query` / `_get` / `_create` / `_update` / `_remove`, `instance_add_to_collection` / `_remove_from_collection`, `instance_transcript`, child links, and `describe_perspective`. Class-agnostic — the class is a parameter, not a tool name; `instance_transcript` takes no class at all, it is one model query on the built-in TextContent (#1446). Also `execute_commands` (`commands.rs`), the deliberate raw-SDNA escape hatch: it runs actions directly and does **not** go through the class's SHACL validation, so it is the one tool here that can write a shape the model would reject |
| `instances/template_tools.rs` | `template_read` / `template_update`: a WE template, edited by WE's own rules (`tool_bundles/builtin.rs`). Their descriptions and arguments are the bundle's (`from_bundle`); the record is read and written here, through the class setters, like `instance_update`. The bundle gets the perspective's models (`models`), so a template may query its own classes; `template_update` holds its record's lock (`lock_record`, one per perspective and record, so a slow read holds up no other template) from reading the record to the commit and re-reads the version before writing. Any other tool the bundle declares is named in `NOT_OFFERED` with the reason (`template_create`, until the executor knows which perspective is a caller's library) |
| `dynamic.rs` | Generates one tool per SHACL class (`query_<Class>`, `create_<Class>`, …) from `mcp/shacl.rs`. Listed over MCP **only** with `dynamicClassTools` (off by default), and the in-process harness surface (`harness_bridge::list_tool_schemas`) applies the same rule: an AI session follows the operator's flag, an interpretation pass sets it on for its pass. The MCP `tools/call` path (`dispatch_non_router_tool`) refuses a hidden name; the in-process `call_tool_by_name` dispatches one either way |
| `docs.rs` | `get_documentation` — the executor's own agent docs, one `DocTopic` per markdown file, compiled in via `include_str!`; `template` and the topics under it are served by the template tools' bundle |
| `flows.rs` | SHACLFlow state/transition tools |
| `subscriptions.rs` | query subscriptions / wakers |
| `neighbourhoods.rs`, `profiles.rs`, `languages.rs` | publish/join neighbourhoods, agent profiles, installed languages |
| `harness_bridge.rs`, `provider_impl.rs`, `side_effects.rs` | Adapters that expose MCP tools to the interpretation harness (`ai_service::harness::ToolProvider`) and classify their side effects. Moving to `agentic/` (spec item 7) |

`shacl.rs`: `ShaclClass`/`ShaclProperty` projections of `ModelShape` for tool
schemas. `load_class` uses the instance shape cache; `load_class_properties_with_uri`
is a second, raw-link parser slated for deletion.

## Rules

- A tool that does the job of an RPC method calls it (`call`), never the code behind
  it. The one exception is the five `instance_*` write tools: they call the functions in
  `perspectives/instances/` that `perspective.mutate` runs, under the same
  guard (above). The other tools call `PerspectiveInstance` directly; keep their semantics
  aligned with the WS handlers (same capability, same `Session::acts_as`).
- Permission denial on a perspective is 404 from the guard (D6), never 403: don't leak
  perspective existence. No tool names an AI task; an MCP session reaches tasks only through
  the handler map, under `Owns { Task }`
  (`main_agent_apps_reach_no_managed_agents_ai_task_through_mcp`).
- Multi-step writes must use `create_batch` … `commit_batch` so partial state is never
  visible.
- **New instance-level behaviour goes in `instances/` — `dynamic.rs` depends on it,
  not the reverse** (`dynamic.rs` calls `instances::generate_instance_uri`; nothing
  under `instances/` references `dynamic`). The static surface is the default one
  agents see, so a behaviour added only to `dynamic.rs` is invisible unless the
  operator opted into `dynamicClassTools`.
- Adding a doc topic means three edits that must stay in step: the markdown file,
  the `DocTopic` variant (+ `ALL`), and the `topic` description of
  `GetDocumentationParams` (`docs.rs`), which names every topic: `topic` is a plain
  string, so that description, captured into `plugins/ad4m/staticToolDefs.ts`, is all
  an agent learns the topics from. `docs_only_point_at_served_topics` and
  `get_documentation_serves_every_topic` fail if you miss one of the first two; the
  plugin's `index.test.ts` checks that the captured description names the topics in
  its list, so add the new one there too.
