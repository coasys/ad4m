# SPARQL queries

Omitting `includeUnverified` inherits the perspective default (initially false). True includes unadmitted evidence within the same visibility scope; false requires admission. Schema, provenance and consensus always require admission.

A **SPARQL query** (`perspective.querySparql`) runs a caller's read-only SPARQL 1.2 query on the perspective's Oxigraph store and returns the result as JSON. The query sees the raw data: the direct link triples and the reifier nodes with author, timestamp, proof, verdict and status ([Oxigraph store](../links/oxigraph-store.md)).

**Why:** SPARQL is the standard query language for RDF, the data model the store already uses. It gives apps every graph pattern that model queries do not cover. Writes stay on the signed link API, so a query can never create an unsigned link.

**Parent:** [Querying](README.md)

<details><summary>How it works</summary>

1. The method's guard checks the capability and owner access; the handler then reads `engine` (default `"sparql"`; any other value is refused).
2. `validate_readonly_query` parses the text as a SPARQL query. `INSERT`, `DELETE` and other updates fail to parse and are refused. `SELECT`, `ASK`, `CONSTRUCT` and `DESCRIBE` pass.
3. The query runs on a blocking thread, through `query_gate`, which bounds how many queries one RPC connection runs at once (`MAX_RUNNING_QUERIES_PER_CONNECTION`, 8, in [ws_rpc.rs](../../../rust-executor/src/api/ws_rpc.rs)). Once a slot is held, the gate gives the run a deadline (`query_deadline_secs`, 30 s by default; answer 504). The client can cancel with `request.cancel` (answer 499).
4. A caller gets `SELECT` rows as an array of JSON objects keyed by variable name, each binding a typed term as in the SPARQL 1.1 JSON results format: its kind (`uri`, `bnode`, `literal`, `triple`), its value, and a literal's datatype and language ([terms.rs](../../../rust-executor/src/perspectives/sparql_store/terms.rs)). `ASK` is a boolean, and a graph result (`CONSTRUCT`, `DESCRIBE`) is a list of `subject` / `predicate` / `object` typed terms, the same shape as a [live graph](live-queries.md). The executor's own readers (`query`) get each value as a string.

Agents reach the same path through the MCP tool `sparql_query` ([MCP server](../../agents/interfaces/mcp-server.md)).
5. Two custom functions are registered: `<ad4m://fn/expression_data>(?x)` gives the `data` of a signed expression (an `rdf:JSON` literal) and the lexical form of any other literal, `<ad4m://fn/strip_html>(?x)` removes HTML tags. A link target is stored as a typed RDF literal (an `xsd:` type for a string, number or boolean, `rdf:JSON` for JSON), so a query compares and sorts it with standard SPARQL. The exception is a signed expression: `STR` gives its whole envelope, so a query compares its data through `expression_data`.
6. A query that asks for a page of a class, of the links of one source and predicate, or for a count, in time order is answered from the [ordered index](ordered-index.md) when its shape and dataset allow it, with the rows plain evaluation gives.
7. The prefixes of the [prefix table](../links/link-expressions.md) are declared in each query.
8. The default graph holds the links. A query names a derived graph to read the [type index](type-index.md) or the [current values](current-values.md).

Read a link with its metadata. SPARQL reads admitted links by default, those with a `valid` verdict ([Link verdicts](../links/verdicts.md)).

```sparql
SELECT ?s ?p ?o ?author WHERE {
  ?s ?p ?o .
  ?r rdf:reifies <<( ?s ?p ?o )>> ;
     ad4m:author ?author ;     # the DID, as an IRI
     ad4m:timestamp ?time .    # xsd:dateTime
}
```

</details>

<details><summary>Where in the code</summary>

- [api/perspectives_ws.rs](../../../rust-executor/src/api/perspectives_ws.rs): `query_sparql`, `query_eval_error_ws`; [perspectives/sparql_store.rs](../../../rust-executor/src/perspectives/sparql_store.rs): `query_gate`, `EvalGate`, `EvalStop`.
- [perspectives/sparql_store/ordered.rs](../../../rust-executor/src/perspectives/sparql_store/ordered.rs): the shapes the [ordered index](ordered-index.md) answers.
- [perspectives/perspective_instance.rs](../../../rust-executor/src/perspectives/perspective_instance.rs): `sparql_query`, `sparql_query_cancellable`.
- [perspectives/sparql_store.rs](../../../rust-executor/src/perspectives/sparql_store.rs): `validate_readonly_query`, `query`, `query_terms`, `query_cancellable`, custom functions `expression_data` and `strip_html`.
- SDK: `PerspectiveProxy.querySparql` in [core/src/perspectives/PerspectiveProxy.ts](../../../core/src/perspectives/PerspectiveProxy.ts); result typing in [core/src/perspectives/SparqlBindings.ts](../../../core/src/perspectives/SparqlBindings.ts).
- Guide: [docs-src/pages/developer-guides/sparql-queries.mdx](../../../docs-src/pages/developer-guides/sparql-queries.mdx).

</details>
