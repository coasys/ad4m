# Executor interfaces

Callers reach the executor through two servers. The **RPC API** is one WebSocket at `/api/v1/ws` for calls, events and live-query updates, plus a few HTTP routes. The **MCP server** offers Model Context Protocol (MCP) tools to AI agents. Client libraries wrap the RPC API: the TypeScript SDK, Connect, the Rust client and the `ad4m` CLI.

**Why:** One socket per client carries everything, so a client has one connection to authenticate and resume. The TypeScript types are generated from the executor's method contracts, so SDK and executor of one revision cannot drift. MCP sits beside the RPC API because AI agents speak MCP.

**Parent:** [Agents](../README.md)

## Parts
- [RPC API](rpc-api.md): the message format, dispatch and checks, and the HTTP routes.
- [Events](events.md): what the executor pushes on a socket, and who receives each event.
- [MCP server](mcp-server.md): the tools for AI agents, their login tools, the listeners.
- [TypeScript SDK](typescript-sdk/README.md): `@coasys/ad4m`, with Connect and model classes below it.
- [Rust client and CLI](rust-client-and-cli.md): `ad4m-client`, the `ad4m` CLI and the `ad4m-executor` binary.
- [OpenClaw plugin](openclaw-plugin.md): the executor's MCP tools in an OpenClaw gateway, and the command that joins an identity as a bot.

<details><summary>How it works</summary>

| Caller | Library | Endpoint | Token |
|---|---|---|---|
| Web app | `@coasys/connect` → `@coasys/ad4m` | `ws(s)://<executor>/api/v1/ws?token=` | session from `user.redeemCode` |
| Launcher UI | `@coasys/ad4m` | same | admin credential |
| Operator script / CLI | `ad4m` → `ad4m-client` | same | admin credential or app grant |
| AI agent (Claude Code, OpenClaw, …) | any MCP client | `http(s)://host:3001` (TLS on 3002) | admin credential, app grant or user token, via tools or `Authorization` |
| OpenAI-compatible client | any | `/v1/*`, `/api/v1/openai/v1/*` | `Authorization: Bearer` |
| Hosting service | — | `/health` (open), `/internal/shutdown` | `INTERNAL_API_TOKEN` for the shutdown |

Both servers open a `Session` with `Session::open`: the RPC API one per socket, the MCP server one per MCP session. MCP tools that wrap an RPC method run its guard ([Access checks](../access/checks.md)).

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/api/](../../../rust-executor/src/api) and [its AGENTS.md](../../../rust-executor/src/api/AGENTS.md).
- [rust-executor/src/mcp/](../../../rust-executor/src/mcp) and [its AGENTS.md](../../../rust-executor/src/mcp/AGENTS.md).
- [core/](../../../core): `@coasys/ad4m`.
- [connect-lib/](../../../connect-lib): `@coasys/connect`.
- [rust-client/](../../../rust-client) and [cli/](../../../cli).
- [ad4m-hooks/](../../../ad4m-hooks): React and Vue hooks over the SDK.
- [dapp/](../../../dapp): the bundled dapp; it uses the workspace `@coasys/ad4m` (`core/`) and the executor's capability request, not `@coasys/connect`.

</details>
