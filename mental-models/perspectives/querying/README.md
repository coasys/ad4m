# Querying

The executor answers four kinds of read over one perspective's Oxigraph store. **Link queries** match source, predicate, target and a time range. **SPARQL queries** are read-only and take any graph pattern. **Model queries** return instances of subject classes, built from their SHACL shapes. **Live queries** re-run a SPARQL or model query and push the changes to the caller.

**Why:** Because queries run in the executor, one implementation serves the SDK, MCP tools, the CLI and languages, and only results cross the socket. Model queries run there too, so filtering, relations and paging run next to the data. The model classes of the TypeScript SDK compile their reads to SPARQL ([Query compiler](../../agents/interfaces/typescript-sdk/query-compiler.md)).

**Parent:** [Perspectives](../README.md)

## Parts
- [SPARQL queries](sparql.md): the read-only SPARQL method, its limits, and how to read link metadata.
- [Model queries](model-queries.md): the pipeline that turns a subject class's shape into SPARQL and JSON instances.
- [Live queries](live-queries.md): when a subscription re-runs, how deltas reach the caller, and notifications.
- [Derived data](derived-data/README.md): the type index, the current values and the ordered index.

<details><summary>How it works</summary>

| RPC method | Engine | Code |
|---|---|---|
| `perspective.queryLinks` | link pattern on the store | `PerspectiveInstance::get_links_shown` → `SparqlStore` |
| `perspective.querySparql` | SPARQL (`engine: "sparql"`) | `sparql_query_cancellable` → `query_client` |
| `perspective.modelQuery` | model query | `model_query` → `execute_model_query` |
| `perspective.subjectClassesOf` | type index | `indexed_subject_classes_of` |
| `perspective.subscribe` (`sparql` or `model`) | live query | `subscribe_and_query`, `model_subscribe_and_query` |

Every method checks the perspective query capability and owner access first (see [Capabilities](../../agents/access/capabilities.md) and [Access checks](../../agents/access/checks.md)).

The reads are layered by [link verdict](../links/verdicts.md). SPARQL queries and model queries read the **admitted** links only, those whose verdict is `valid`: the store keeps them in their own graphs and the query's dataset holds no other link ([datasets.rs](../../../rust-executor/src/perspectives/sparql_store/datasets.rs)). A model query with `includeUnverified` reads all links.
`perspective.queryLinks` and `perspective.snapshot` leave out `invalid` links (`get_links_shown`); `queryLinks` returns them with `includeUnverified`. Each link they return carries its verdict (`verdict`).

The executor contains a disabled Prolog engine; it is not supported. Queries use SPARQL and model queries.

</details>

<details><summary>Where in the code</summary>

- [api/perspectives_ws.rs](../../../rust-executor/src/api/perspectives_ws.rs): the handlers listed above.
- [perspectives/sparql_store.rs](../../../rust-executor/src/perspectives/sparql_store.rs): store-level queries.
- [perspectives/model_query/](../../../rust-executor/src/perspectives/model_query): the model query engine.
- [perspectives/subject_classes_of.rs](../../../rust-executor/src/perspectives/subject_classes_of.rs): which classes a URI is an instance of, and the rules of the [type index](derived-data/type-index.md).
- SDK: [core/src/perspectives/PerspectiveProxy.ts](../../../core/src/perspectives/PerspectiveProxy.ts), [core/src/model/](../../../core/src/model).
- Guide: [docs-src/pages/developer-guides/sparql-queries.mdx](../../../docs-src/pages/developer-guides/sparql-queries.mdx).

</details>
