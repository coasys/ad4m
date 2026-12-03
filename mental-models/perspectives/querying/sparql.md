# SPARQL queries

A **SPARQL query** (`perspective.querySparql`) runs a caller's read-only SPARQL 1.2 query on the perspective's Oxigraph store and returns the result as JSON. The query sees the admitted links the caller may read: the direct link triples and the reifier nodes with author, timestamp, proof, verdict and status ([Oxigraph store](../links/oxigraph-store.md)).

**Why:** SPARQL is the standard query language for RDF, the data model the store already uses. It gives apps every graph pattern that model queries do not cover. Writes stay on the signed link API, so a query can never create an unsigned link.

**Parent:** [Querying](README.md)

<details><summary>How it works</summary>

1. The method's guard checks the capability and owner access; the handler then reads `engine` (default `"sparql"`; any other value is refused).
2. `validate_readonly_query` parses the text as a SPARQL query. `INSERT`, `DELETE` and other updates fail to parse and are refused. `SELECT`, `ASK`, `CONSTRUCT` and `DESCRIBE` pass.
3. The query runs on a blocking thread, through `query_gate`, which bounds how many queries one RPC connection runs at once (`MAX_RUNNING_QUERIES_PER_CONNECTION`, 8, in [ws_rpc.rs](../../../rust-executor/src/api/ws_rpc.rs)). Once a slot is held, the gate gives the run a deadline (`query_deadline_secs`, 30 s by default; answer 504). The client can cancel with `request.cancel` (answer 499).
4. `query_client` sets the dataset of the query (below) and returns the executor's own JSON shape, not the W3C SPARQL JSON results format: `SELECT` rows as an array of JSON objects keyed by variable name, `ASK` as a boolean, and graph results as subject/predicate/object rows. Unlike the internal `query`, it does not re-encode `?target` / `?t` bindings as `literal:` strings.
5. ADAM's SPARQL extensions are the functions of the namespace `ad4m://fn/`: `<ad4m://fn/expression_data>(?x)` gives the `data` of a signed expression (an `rdf:JSON` literal) and the lexical form of any other literal, `<ad4m://fn/strip_html>(?x)` removes HTML tags. Both have no SPARQL standard form. All other reads are standard SPARQL 1.2: the rows of each parent (the first five replies of each post) are a `LATERAL` subquery with a `LIMIT`, and a link target is stored as a typed RDF literal (`xsd:string`, `xsd:integer`, `xsd:decimal`, `xsd:double`, `xsd:boolean`, `rdf:JSON`), so a query compares and sorts it.

A query can use the names of the [prefix table](../links/link-expressions.md) without a `PREFIX` line. The [ordered index](derived-data/ordered-index.md) answers the newest page of a class or of the links of one source and predicate, and their counts.

**The dataset.** ADAM's read rules are in the dataset, so a query needs no guard patterns:

| Graph | Holds | In the default graph |
|---|---|---|
| `ad4m://graph/shared` | admitted (`valid`) `Shared` links | yes |
| `ad4m://graph/local` | admitted `Local` links | yes |
| `ad4m://derived/shared`, `ad4m://derived/all` | the [type index](derived-data/type-index.md) | no |
| `ad4m://derived/current-shared`, `ad4m://derived/current` | the [current values](derived-data/current-values.md) | no |

- A link whose verdict is not `valid` is in no graph a caller can name. `FROM`, `FROM NAMED` and `GRAPH` can only narrow the dataset.
- A property path such as `+` walks admitted links only, so a walk needs no guard on each step.
- On a perspective that two or more agents own, `ad4m://graph/local` holds only the `Local` links the caller wrote, and `ad4m://derived/all` and `ad4m://derived/current` are not in the dataset: their triples do not say who gave the evidence. This applies to `perspective.querySparql`, SPARQL subscriptions, notification triggers and MCP getters.
- Read `GRAPH <ad4m://graph/shared>` for what other agents see.

On a reifier, `ad4m://ontology/author` is the DID as an IRI, `ad4m://ontology/timestamp` is an `xsd:dateTime` and `ad4m://ontology/proofValid` is an `xsd:boolean`. `ORDER BY` and `FILTER` on them need no cast.

Read a link with its metadata:

```sparql
SELECT ?s ?p ?o ?author WHERE {
  ?s ?p ?o .
  ?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( ?s ?p ?o )>> ;
     <ad4m://ontology/author> ?author .
}
```

</details>

<details><summary>Where in the code</summary>

- [api/perspectives_ws.rs](../../../rust-executor/src/api/perspectives_ws.rs): `query_sparql`, `query_eval_error_ws`; [perspectives/sparql_store.rs](../../../rust-executor/src/perspectives/sparql_store.rs): `query_gate`, `EvalGate`, `EvalStop`.
- [perspectives/perspective_instance.rs](../../../rust-executor/src/perspectives/perspective_instance.rs): `sparql_query`, `sparql_query_cancellable`.
- [perspectives/sparql_store.rs](../../../rust-executor/src/perspectives/sparql_store.rs): `validate_readonly_query`, `query`, `query_client`, `query_cancellable`, custom functions `expression_data` and `strip_html`.
- [perspectives/sparql_store/datasets.rs](../../../rust-executor/src/perspectives/sparql_store/datasets.rs): `LinkGraph`, `View`, `ViewerDataset`.
- SDK: `PerspectiveProxy.querySparql` in [core/src/perspectives/PerspectiveProxy.ts](../../../core/src/perspectives/PerspectiveProxy.ts); result typing in [core/src/perspectives/SparqlBindings.ts](../../../core/src/perspectives/SparqlBindings.ts).
- Guide: [docs-src/pages/developer-guides/sparql-queries.mdx](../../../docs-src/pages/developer-guides/sparql-queries.mdx).

</details>
