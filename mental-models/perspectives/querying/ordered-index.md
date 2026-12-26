# Ordered index

The **ordered index** answers a SPARQL query that asks for a page or a count in time order from the [scope index](../../GLOSSARY.md), so a page of a large class costs one seek instead of a scan of every member. It serves raw SPARQL (`perspective.querySparql`) and the page and total sub-selects of [model queries](model-queries.md) by one mechanism.

**Why:** A page of "the newest 20 messages" reads every member with plain SPARQL, and the cost grows with the perspective. The scope index already holds each class, each class under one parent, and each source and predicate in time order, written in the same transaction as the links, so the page is its first entries.

**Parent:** [Querying](README.md)

<details><summary>How it works</summary>

1. `SparqlStore` offers every `SELECT` and `CONSTRUCT` without a `FROM` clause to `ordered::answer` before it evaluates it, so a live `CONSTRUCT` with a page sub-select is served too. A query that is not one of the shapes below runs as written. A compiled model query holds its page as a sub-select beside the branches that read its fields; `answer` finds it there (`sites_of`), and finds the counts too.
2. **Shapes** are recognised in the algebra of the parsed query, not in its text:
   - the newest or oldest N of a class (`ORDER BY` the `MIN` of the class's [`since`](type-index.md), `LIMIT`, `OFFSET`), alone or under one parent (`<parent> <relation> ?member`, or a `UNION` of parents);
   - the links of one source and predicate by timestamp (`?r rdf:reifies <<( <source> <predicate> ?o )>>`, `?r ad4m:timestamp ?t`);
   - `COUNT(DISTINCT ?member)` of a class, alone or under a parent, and `COUNT` of the links of a source and predicate.

   A parent or source is an IRI, or a variable that a one-row `VALUES` binds to one in the same group.
3. **Exactness.** The index gives a window: the first `offset + limit` entries and every entry of the boundary time. The window is bound into the query with `VALUES`, and the query itself (its `ORDER BY`, any further pattern or filter) then runs over the window (a page of links from the window outwards, so no pattern reads the whole list), so ties at equal times, and a `where` filter give the rows plain SPARQL gives. When the filter leaves fewer rows than the page, the window grows (four times each round, up to `MAX_SCAN`) and past that the query runs as written. A count is the scope's counter, put in place of the aggregate; a `where` filter sends the count to plain SPARQL.
4. **Two stores.** A caller with a private store reads the shared store's lists and its private store's lists and merges them: the member of a name in both takes the earlier time, and a private list longer than `MAX_PRIVATE` sends the query to plain SPARQL. Abstract classes have no list of their own: a count reads the lists of the concrete classes and counts a member once, a page of an abstract class runs as written.
5. **Declines.** The index is not used when the dataset reads more than the admitted links of the shared and private stores (a `with_unadmitted` handle inside the executor, `linkStatus: local`), when the index is not ready (a bulk import is loading), for a window above `MAX_SCAN` (an `OFFSET` has no bound: the read walks the keys up to it), and a time that is no instant (a leap second is none: SPARQL orders it). A write, a change of type rules or a clear during the reads or the query also sends the query to plain SPARQL (`Guard`).
6. The index is rebuilt together with the [type index](type-index.md), under the same rule: a restart with unchanged type rules rebuilds neither. A bulk import marks the index not ready, loads, then rebuilds it, also when the load failed or added no link.

</details>

<details><summary>Where in the code</summary>

- [sparql_store/ordered.rs](../../../rust-executor/src/perspectives/sparql_store/ordered.rs): `answer`, the shape recognisers `Page::of` and `Count::of`.
- [sparql_store/ordered_rewrite.rs](../../../rust-executor/src/perspectives/sparql_store/ordered_rewrite.rs): `VALUES` injection and the order of evaluation of a page of links.
- [sparql_store/candidates.rs](../../../rust-executor/src/perspectives/sparql_store/candidates.rs): `Guard`, `Reader` (windows, counts, the merge of the private store).
- [scope_index/](../../../rust-executor/src/perspectives/scope_index): the lists and `ScopeReader`.
- Tests: [model_query/ordered_index_tests.rs](../../../rust-executor/src/perspectives/model_query/ordered_index_tests.rs) (random equality with plain SPARQL, private callers, guards, benches), [model_query/ordered_compiled_tests.rs](../../../rust-executor/src/perspectives/model_query/ordered_compiled_tests.rs) (the sub-selects of compiled queries), [sparql_store/ordered_rewrite_tests.rs](../../../rust-executor/src/perspectives/sparql_store/ordered_rewrite_tests.rs) (the plan of a page of links).

</details>
