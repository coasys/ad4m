# Ordered index

The **ordered index** holds lists of the store in time order: the instances of each subject class, the instances of a class under each parent, and the admitted links of each source and predicate. The newest page of such a list and its count come from the index. Model queries and SPARQL queries use it when it gives the exact answer.

**Why:** A SPARQL page of the newest instances groups and sorts every instance of the class, so its cost grows with the class. The index keeps the order, so a page is one seek and a short scan. It answers plain SPARQL too, so an app needs no special method.

**Parent:** [Derived data](README.md)

<details><summary>How it works</summary>

| List | Order | Written by |
|---|---|---|
| members of a class, with and without a parent, for each view of the [type index](type-index.md) | creation time of the instance | the type index refresh |
| admitted links of one source and predicate, for `Local` and `Shared` | link time | the placement of the link in its graph |

1. Each list is written in the transaction of the quads.
2. A model query takes its page of ids from the index. With a `where`, it takes candidates from the index and filters them with the usual read.
3. A SPARQL query of a known shape (a page of members, a page of links, or a count) takes its candidates or its count from the index. The rest of the query runs on those candidates.
4. Any other query, a large offset, a scan past its limit, and a read during a write use SPARQL alone. The result is the same on both paths.

A query of one of two or more owners of a perspective does not use the index.

</details>

<details><summary>Where in the code</summary>

- [perspectives/scope_index/](../../../../rust-executor/src/perspectives/scope_index): `mod.rs` (member lists, `ScopeReader`), `links.rs` (`LinkScope`), `writer.rs`, `compact.rs`, `page.rs` (`Guard`, `MAX_INDEX_OFFSET`).
- [model_query/index_path.rs](../../../../rust-executor/src/perspectives/model_query/index_path.rs): `index_page`, `union_index_page`, `filtered_read`.
- [perspectives/sparql_store/ordered.rs](../../../../rust-executor/src/perspectives/sparql_store/ordered.rs): the SPARQL shapes (its module documentation lists them) and `answer`.

</details>
