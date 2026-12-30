# Ordered index

The **ordered index** answers a SPARQL query that asks for a page of a class's members in the order of their flag links, or for their count, from the [scope index](../../GLOSSARY.md). A page of a large class then costs a seek instead of a scan of every member. It serves raw SPARQL (`perspective.querySparql`) and the page and total sub-selects of compiled [model queries](model-queries.md) by one mechanism.

**Why:** A page of "the newest 20 messages" reads every member with plain SPARQL, and the cost grows with the perspective. The scope index already holds each class, and each class under one parent, in the order of the members' earliest flag links. The write of a link updates it in the same transaction, so the page is its first entries.

**Parent:** [Querying](README.md)

<details><summary>How it works</summary>

1. `SparqlStore` offers every `SELECT` and `CONSTRUCT` without a `FROM` clause to `ordered::answer` before it evaluates it, so a live `CONSTRUCT` with a page sub-select is served too. A query that is not one of the shapes below runs as written. A compiled model query holds its page as a sub-select beside the branches that read its fields; `answer` finds it there (`sites_of`), and finds the counts too.
2. **Shapes** are recognised in the algebra of the parsed query, not in its text:
   - a page of members by the time of their earliest flag link: `?r rdf:reifies <<( ?m <flag> <value> )>>`, `?r ad4m:timestamp ?t`, `GROUP BY ?m`, `ORDER BY` the `MIN` of `?t`, `LIMIT`, `OFFSET`. It reads the class, or the class under one parent (`<parent> <relation> ?m`, or a `UNION` of parents);
   - `COUNT(DISTINCT ?m)` of the members of a class (`?m <flag> <value>`, or `?m <flag> ?x` with a `sameTerm` filter), alone or under one parent.

   A parent is an IRI, or a variable that a one-row `VALUES` binds to one in the same group.
3. **Membership** is the flag rule of the class as the scope index holds it (`ClassRule`): `<flag> <value>` must be the flag of a class whose rule is `Ready`. Other patterns of the query only filter the rows.
4. **Exactness.** The index gives a window: the first `offset + limit` entries and every entry of the boundary millisecond. The window is bound into the query with `VALUES`. The query itself (its `ORDER BY`, any further pattern or filter) then runs over the window, so ties at one millisecond and a `where` filter give the rows plain SPARQL gives. When the filters leave fewer rows than the page, the window grows (four times each round, up to `MAX_SCAN` past the page). Past that, the query runs as written. A count is the scope's counter, put in place of the aggregate.
5. **Members the index does not list.** The index lists the members that admitted shared links make. The caller's private links and, with `includeUnverified`, the unadmitted links can add a member or make its time earlier. `Reader::open` collects the nodes such links name (`unindexed_ends`). The query places them by itself over those nodes alone, `PLACE_CHUNK` (8) nodes per read. Each scope read then skips their entries, which do not count toward the window, and the placed members join the window. A count adds the placed members the scope does not list. More than `MAX_UNINDEXED_NODES` (20,000) such nodes send the query to plain SPARQL.
6. **Declines.** The index is not used:
   - for a `LIMIT` above `MAX_SCAN` or an `OFFSET` above `MAX_INDEX_OFFSET` (1,000);
   - for a pattern that restricts the flag link's reifier or its time;
   - when no rule of that flag is ready;
   - for a class with a member whose flag time is not a whole millisecond in the executor's form (a leap second is none); the first such decline of a class is logged as a warning, once;
   - for a read of the private store alone;
   - for a count of a union of parents, or a count with other patterns.
7. **Guards.** `Guard` reads the rule epoch of the index and the store's write generation before the reads. It checks them again after the query ran. When a write landed or is in flight, it reads the index again, up to `MAX_INDEX_READS` (3) times in all; then the query runs as plain SPARQL. A rule installed meanwhile (even one replaced and restored) sends the query to plain SPARQL at once.

</details>

<details><summary>Where in the code</summary>

- [sparql_store/ordered.rs](../../../rust-executor/src/perspectives/sparql_store/ordered.rs): `answer`, the shape recognisers `Page::of` and `Count::of`, the placing of the unindexed nodes.
- [sparql_store/ordered_rewrite.rs](../../../rust-executor/src/perspectives/sparql_store/ordered_rewrite.rs): `VALUES` injection and the count put in place of the aggregate.
- [sparql_store/candidates.rs](../../../rust-executor/src/perspectives/sparql_store/candidates.rs): `flag_rule`, `Guard`, `Reader` (the unindexed nodes, windows, counts).
- [scope_index/](../../../rust-executor/src/perspectives/scope_index): the lists, `ClassRule` and `ScopeReader`.
- Tests: [model_query/ordered_index_tests.rs](../../../rust-executor/src/perspectives/model_query/ordered_index_tests.rs) (random equality with plain SPARQL, guards, benches), [ordered_index_tests/private.rs](../../../rust-executor/src/perspectives/model_query/ordered_index_tests/private.rs) (private and unadmitted links), [ordered_index_tests/raw.rs](../../../rust-executor/src/perspectives/model_query/ordered_index_tests/raw.rs) (raw SPARQL), [model_query/ordered_compiled_tests.rs](../../../rust-executor/src/perspectives/model_query/ordered_compiled_tests.rs) (the sub-selects of compiled queries).

</details>
