# Current values

The **current-value graphs** hold one triple for each single-valued property of each instance of a subject class: the value that is current. A SPARQL query reads them to get one value where the link graphs hold more than one.

**Why:** Two replicas can each write a value, so the link set can hold two values for a property that a class declares single-valued. The rule that selects one is in the executor, not in each query.

**Parent:** [Derived data](README.md)

<details><summary>How it works</summary>

| Named graph | Evidence |
|---|---|
| `ad4m://derived/current-shared` | `valid` links with status `shared` |
| `ad4m://derived/current` | `valid` links with status `shared` or `local` |

1. The link with the latest timestamp is current. With equal timestamps, the greater target is current. Model query hydration uses the same function (`supersedes`).
2. A property declared `local: true` takes its `local` links only, and is not in `ad4m://derived/current-shared`.
3. A collection, a flag, a getter property and a reverse relation have no current value.
4. A link write computes the values of its bases again, in the same transaction as the [type index](type-index.md).

```sparql
SELECT ?title WHERE {
  GRAPH <ad4m://derived/current> { <app://post/1> <app://title> ?title }
}
```

The graphs are not in the default graph. The triples are not links: they are not signed, synced or exported. A model query reads the link rows, because it also returns the author and times of each instance.

</details>

<details><summary>Where in the code</summary>

- [perspectives/sparql_store/current.rs](../../../../rust-executor/src/perspectives/sparql_store/current.rs): `supersedes`, `SingleProperty`, `write`.
- [perspectives/sparql_store/type_index.rs](../../../../rust-executor/src/perspectives/sparql_store/type_index.rs): `refresh`, `rebuild`.
- [perspectives/subject_classes_of.rs](../../../../rust-executor/src/perspectives/subject_classes_of.rs): `single_valued`.
- [model_query/hydration.rs](../../../../rust-executor/src/perspectives/model_query/hydration.rs): the same rule over link rows.

</details>
