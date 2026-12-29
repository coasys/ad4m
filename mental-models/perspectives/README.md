# Perspectives

A **perspective** is a graph of signed **links** that the executor stores for one or more owning agents. **Social DNA**, stored as links in the same graph, defines the shape of the data (subject classes) and its behaviour (flows, interpretation). A perspective published or joined as a **neighbourhood** syncs its shared links with other agents through a link language.

**Why:** All app data is links, so one store, one query engine and one sync path serve every app. The schema is links too, so it syncs with the data and every member reads the same definitions.

**Parent:** [ADAM](../README.md)

## Parts
- [Links and store](links/README.md): the link types, local and shared status, the Oxigraph store and the write sequence.
- [Querying](querying/README.md): the four ways to read a perspective: link queries, SPARQL, model queries and live queries.
- [Social DNA](social-dna/README.md): subject classes, flows and interpretation, all defined as links in the perspective.
- [Neighbourhoods](neighbourhoods/README.md): publishing and joining, link sync and its status, telepresence and calls.

<details><summary>How it works</summary>

```
caller (SDK / MCP / CLI)                      other executors
   │  perspective.* / neighbourhood.* RPC            ▲
   ▼                                                  │ link language
PerspectiveInstance (one per uuid, in PERSPECTIVES)   │ (see Languages)
   ├─ SparqlStore (Oxigraph, RocksDB)  ◀── links ─────┤
   ├─ shape cache  ◀── SHACL links                    │
   ├─ live-query subscriptions                         │
   ├─ background loops: link language, sync, commit queue, fallback sync,
   │                    live queries, notifications, auto-processor, flow pass at load
   └─ link_language: Option<Language>  ───────────────┘
```

1. `perspectives::add_perspective` stores a `PerspectiveHandle` (uuid, name, shared URL, neighbourhood, state, owners) in SQLite and puts a `PerspectiveInstance` in the global registry `PERSPECTIVES`.
2. The instance opens its own Oxigraph store and starts its background loops (`start_background_tasks`). Every loop of a perspective that has nothing to do waits for an event, without a timer: the link-language, notification, commit-queue (a diff is queued, the language attaches) and live-query loops (a write); the sync and fallback-sync loops while the perspective has no link language or no neighbourhood; the auto-processor loops while the perspective declares no processor. The sync, fallback-sync and auto-processor loops of a neighbourhood or processor perspective keep their own intervals.
3. Callers reach it through the RPC handlers. Every `perspective.*` handler checks the caller against the handle's `owners` (`get_perspective_with_access`; see [Access checks](../agents/access/checks.md)).

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/perspectives/](../../rust-executor/src/perspectives): the whole subsystem. Start with its [AGENTS.md](../../rust-executor/src/perspectives/AGENTS.md).
- [perspectives/mod.rs](../../rust-executor/src/perspectives/mod.rs): registry `PERSPECTIVES`, `add_perspective`, `get_perspective`, `remove_perspective`, `import_perspective` / `export_perspective`, routing of link-language callbacks.
- [perspectives/perspective_instance.rs](../../rust-executor/src/perspectives/perspective_instance.rs): `PerspectiveInstance`, one `impl` block in a file of about 10,500 lines (tests included), with more of its methods in [perspective_instance/](../../rust-executor/src/perspectives/perspective_instance). It holds link writes, sync, SDNA, subjects, queries, subscriptions, telepresence and the auto-processor.
- [types/domain.rs](../../rust-executor/src/types/domain.rs): `PerspectiveHandle`, `PerspectiveState`.
- [api/perspectives_ws.rs](../../rust-executor/src/api/perspectives_ws.rs): every `perspective.*` RPC method; `get_perspective_with_access`.
- SDK: [core/src/perspectives/PerspectiveProxy.ts](../../core/src/perspectives/PerspectiveProxy.ts).
- Docs: [docs-src/pages/perspectives.mdx](../../docs-src/pages/perspectives.mdx).

</details>
