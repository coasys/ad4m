# Current values

The **current-value graphs** hold one triple for each single-valued property of each instance of a subject class: the value that is current. A SPARQL query reads them to get one value where the links hold more than one.

**Why:** Two replicas can each write a value, so the link set can hold two values for a property that a class declares single-valued. The rule that selects one is in the executor, not in each query.

**Parent:** [Querying](README.md)

<details><summary>How it works</summary>

Each [store](../links/oxigraph-store.md) holds its own graph `ad4m://derived/current`:

| Store | Evidence |
|---|---|
| shared | `valid` links of the shared store |
| private store of an agent, for each subject it holds a `local` link of that a class reads (flag, required or single-valued property) | its `valid` `local` links and the `valid` shared links |

A read for an agent sees the private store's value in place of the shared one. A read of the shared store alone sees the shared value.

1. The link with the latest timestamp is current. Timestamps compare as instants, not as text: `.123Z` is before `.123001Z`, and two spellings of one instant are equal. With equal instants, the greater target is current. A timestamp that is no RFC 3339 time comes before every instant. A model query selects the value that it shows with the same function (`supersedes`).
2. A property declared `local: true` takes its `local` links only, so the shared store holds no value for it.
3. A collection, a flag, a getter property and a reverse relation have no current value.
4. A link write computes the values of its bases again, in the same transaction as the [type index](type-index.md).

```sparql
SELECT ?title WHERE {
  GRAPH <ad4m://derived/current> { <app://post/1> <app://title> ?title }
}
```

The graphs are not in the default graph. The triples are not links: they are not signed, synced or exported. A [model query](model-queries.md) sorts and counts by these graphs, so an instance sorts by what it shows; with `linkStatus: local`, or on a read that includes the unadmitted links, it reads the links instead. Its `where` matches any link of the property. The value that it returns comes from the link rows, because it also returns the author and times of each instance.

</details>

<details><summary>Where in the code</summary>

- [perspectives/sparql_store/current.rs](../../../rust-executor/src/perspectives/sparql_store/current.rs): `supersedes`, `SingleProperty`, `write`.
- [perspectives/sparql_store/type_index.rs](../../../rust-executor/src/perspectives/sparql_store/type_index.rs): `refresh`, `rebuild`.
- [perspectives/subject_classes_of.rs](../../../rust-executor/src/perspectives/subject_classes_of.rs): `single_valued`.
- [model_query/compile/links.rs](../../../rust-executor/src/perspectives/model_query/compile/links.rs): `current_link`, the sort and count reads.
- [model_query/rows.rs](../../../rust-executor/src/perspectives/model_query/rows.rs): the same rule over link rows.

</details>
