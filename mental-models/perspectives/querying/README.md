# Querying

Link, model and SPARQL queries default to admitted links. Omit `includeUnverified` to inherit the persisted perspective setting `includeUnverifiedByDefault` (initially false); pass true to include all evidence or false to require admission. A subscription that omits `includeUnverified` follows the setting on every run: a change of the setting runs it again and sends the new result to every client (`PerspectiveInstance::set_include_unverified_by_default`). A subscription that passes it keeps that choice. Interpretation and auto-processing follow the setting on shared data only. Provenance and governance never follow it.

The executor answers four kinds of read over one perspective's Oxigraph store. **Link queries** match source, predicate, target and a time range. **SPARQL queries** are read-only and take any graph pattern. **Model queries** return instances of subject classes, built from their SHACL shapes. **Live queries** keep the result of a SPARQL or model query current and push the changes to the caller.

**Why:** Because queries run in the executor, one implementation serves the SDK, MCP tools, the CLI and languages, and only results cross the socket. Model queries run there too, not in the TypeScript SDK, so filtering, relations and paging run next to the data.

**Parent:** [Perspectives](../README.md)

## Parts
- [SPARQL queries](sparql.md): the read-only SPARQL method, its limits, and how to read link metadata.
- [Model queries](model-queries.md): the pipeline that turns a subject class's shape into SPARQL and JSON instances.
- [Live queries](live-queries.md): which writes re-run a query, how deltas reach the caller, and notifications.
- [Ordered index](ordered-index.md): how the store answers a page of a class's members in time order, or their count, from the scope index, for raw SPARQL and model queries alike.
- [Current values](current-values.md): the rule that selects the one value of a single-valued property.

<details><summary>How it works</summary>

| RPC method | Engine | Code |
|---|---|---|
| `perspective.queryLinks` | link pattern on the store | `PerspectiveInstance::get_links` → `SparqlStore` |
| `perspective.querySparql` | SPARQL (`engine: "sparql"`) | `sparql_query_cancellable` → `query_terms` |
| `perspective.modelQuery` | model query | `model_query` → `read_model` |
| `perspective.subjectClassesOf` | structural test over the links | `subject_classes_of_with_pending` |
| `perspective.subscribe` (`sparql` or `model`) | live query | `subscribe_and_query`, `model_subscribe_and_query` |

Every method checks the perspective query capability and owner access first (see [Capabilities](../../agents/access/capabilities.md) and [Access checks](../../agents/access/checks.md)).

Every read runs on a dataset whose default graph holds the admitted links ([link verdict](../links/verdicts.md), [Oxigraph store](../links/oxigraph-store.md)). Widening adds unadmitted links to the default graph without exposing their graph by name. Each link carries its verdict (`verdict`, or `ad4m://ontology/linkVerdict` in SPARQL).

The executor contains a disabled Prolog engine; it is not supported. Queries use SPARQL and model queries.

</details>

<details><summary>Where in the code</summary>

- [api/perspectives_ws.rs](../../../rust-executor/src/api/perspectives_ws.rs): the handlers listed above.
- [perspectives/sparql_store.rs](../../../rust-executor/src/perspectives/sparql_store.rs): store-level queries.
- [perspectives/model_query/](../../../rust-executor/src/perspectives/model_query): the model query engine.
- [perspectives/subject_classes_of.rs](../../../rust-executor/src/perspectives/subject_classes_of.rs): which classes a URI is an instance of, and the membership rule (`membership_triples`), which a model query tests too (`class_member`, [model_query/membership.rs](../../../rust-executor/src/perspectives/model_query/membership.rs)).
- SDK: [core/src/perspectives/PerspectiveProxy.ts](../../../core/src/perspectives/PerspectiveProxy.ts), [core/src/model/](../../../core/src/model).
- Guide: [docs-src/pages/developer-guides/sparql-queries.mdx](../../../docs-src/pages/developer-guides/sparql-queries.mdx).

</details>
