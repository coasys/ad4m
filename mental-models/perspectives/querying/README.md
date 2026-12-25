# Querying

The executor answers four kinds of read over one perspective's Oxigraph store. **Link queries** match source, predicate, target and a time range. **SPARQL queries** are read-only and take any graph pattern. **Model queries** return instances of subject classes, built from their SHACL shapes. **Live queries** re-run a SPARQL or model query and push the changes to the caller.

**Why:** Because queries run in the executor, one implementation serves the SDK, MCP tools, the CLI and languages, and only results cross the socket. Model queries run there too, not in the TypeScript SDK, so filtering, relations and paging run next to the data.

**Parent:** [Perspectives](../README.md)

## Parts
- [SPARQL queries](sparql.md): the read-only SPARQL method, its limits, and how to read link metadata.
- [Model queries](model-queries.md): the pipeline that turns a subject class's shape into SPARQL and JSON instances.
- [Live queries](live-queries.md): when a subscription re-runs, how deltas reach the caller, and notifications.
- [Type index](type-index.md): the derived `rdf:type` triples that answer class membership.
- [Current values](current-values.md): the derived graphs that hold the one current value of each single-valued property.

<details><summary>How it works</summary>

| RPC method | Engine | Code |
|---|---|---|
| `perspective.queryLinks` | link pattern on the store | `PerspectiveInstance::get_links_shown` → `SparqlStore` |
| `perspective.linkCount` | count over the store's index | `PerspectiveInstance::count_shown_links` → `SparqlStore` |
| `perspective.querySparql` | SPARQL (`engine: "sparql"`) | `sparql_query_cancellable` → `query_arbitrary` |
| `perspective.modelQuery` | model query | `model_query` → `execute_model_query` |
| `perspective.subjectClassesOf` | type index | `indexed_subject_classes_of` |
| `perspective.subscribe` (`sparql` or `model`) | live query | `subscribe_and_query`, `model_subscribe_and_query` |

Every method checks the perspective query capability and owner access first (see [Capabilities](../../agents/access/capabilities.md) and [Access checks](../../agents/access/checks.md)).

The reads are layered by [link verdict](../links/verdicts.md). A model query reads only `valid` links (`proof_valid_filter` in [sparql_builder.rs](../../../rust-executor/src/perspectives/model_query/sparql_builder.rs)), unless the query sets `includeUnverified`.
`perspective.queryLinks` and `perspective.snapshot` leave out `invalid` links (`get_links_shown`); `queryLinks` returns them with `includeUnverified`. `perspective.linkCount` counts that same shown set, from the index without materialising the links. SPARQL is the raw read: it returns every link. Each link carries its verdict (`verdict`, or `ad4m:linkVerdict` in SPARQL).

The executor contains a disabled Prolog engine; it is not supported. Queries use SPARQL and model queries.

</details>

<details><summary>Where in the code</summary>

- [api/perspectives_ws.rs](../../../rust-executor/src/api/perspectives_ws.rs): the handlers listed above.
- [perspectives/sparql_store.rs](../../../rust-executor/src/perspectives/sparql_store.rs): store-level queries.
- [perspectives/model_query/](../../../rust-executor/src/perspectives/model_query): the model query engine.
- [perspectives/subject_classes_of.rs](../../../rust-executor/src/perspectives/subject_classes_of.rs): which classes a URI is an instance of, and the rules of the [type index](type-index.md).
- SDK: [core/src/perspectives/PerspectiveProxy.ts](../../../core/src/perspectives/PerspectiveProxy.ts), [core/src/model/](../../../core/src/model).
- Guide: [docs-src/pages/developer-guides/sparql-queries.mdx](../../../docs-src/pages/developer-guides/sparql-queries.mdx).

</details>
