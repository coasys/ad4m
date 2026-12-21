# Type index

The **type index** holds one derived `rdf:type` triple for each instance of a subject class. It is the answer to "which classes is this base an instance of". Model queries and `perspective.subjectClassesOf` read it.

**Why:** Membership follows from the links: a base is an instance when it has the flags and the required properties of the class. One stored triple replaces a join over the shape in each query. Stored types that an app declares itself are not used, so a class definition stays the one rule.

**Parent:** [Querying](README.md)

<details><summary>How it works</summary>

| Named graph | Evidence |
|---|---|
| `ad4m://derived/shared` | `valid` links with status `shared` |
| `ad4m://derived/all` | `valid` links with status `shared` or `local` |

1. The executor builds one rule for each concrete subject class from its shape, and one list of concrete classes for each abstract class.
2. The store keeps the rules in memory only. When the executor opens a stored perspective at start-up, and after each shape change, it gives the store the rules. At start-up it computes every base again; a shape change recomputes only the classes the change names.
3. A link write computes the bases of that link again, in the same transaction.
4. A bulk import does not. An import that adds links marks the index and the [current values](current-values.md) out of date before it commits. Until the rebuild that follows the load, model queries and `perspective.subjectClassesOf` test the links, and a SPARQL query reads the derived graphs as they are. That rebuild is not one transaction: it clears the derived graphs, reads the committed links and writes the derived triples in one small transaction per chunk of subjects (`type_index::rebuild_committed`). A shape change's rebuild (`type_index::rebuild_classes`) is chunked the same way but scoped: only the classes the change names — their `rdf:type` rows, the abstracts that read them, and the current values of the single-valued properties they declare — and only those types read as out of date while it runs. A model query on another class keeps the index; one on a class being rebuilt tests the links. Its chunks write to shadow graphs, and one transaction at the end swaps them in, so a SPARQL query on the derived graphs still sees the old complete set until the swap commits — unless the swap would write more rows than `SWAP_MAX_ROWS` (a ~1M-member class): then every class is marked out of date and the chunked rebuild rewrites the graphs — every class tests the links until it finishes. The chunked fallback does not let link writes through either: they wait for the whole rebuild under the same writer lock, exactly as they do on a first install — the bound is what keeps a small rebuild's publish short (about a second), not what frees writers. A rebuild that fails drops its staged shadow rows and leaves the diff pending, and the next install rebuilds it even when the rules it brings are the installed ones; when the chunked fallback fails the full rebuild it started stays owed instead, so the retry repairs every cleared graph, not only the diff's.

The triples are not links: they are not signed, synced, exported or read by link queries.

A class with no flag value and no required property has no rule. A model query for such a class tests the links when it runs.

</details>

<details><summary>Where in the code</summary>

- [perspectives/sparql_store/type_index.rs](../../../rust-executor/src/perspectives/sparql_store/type_index.rs): `TypeRules`, `refresh`, `rebuild`, `rebuild_classes`, `types_of`.
- [perspectives/subject_classes_of.rs](../../../rust-executor/src/perspectives/subject_classes_of.rs): `membership_triples`, `class_rules`, `indexed_subject_classes_of`.
- [perspectives/perspective_instance/abstract_classes.rs](../../../rust-executor/src/perspectives/perspective_instance/abstract_classes.rs): `refresh_type_index`, which gives the store the rules; `clear_shape_cache` calls it.
- [perspectives/mod.rs](../../../rust-executor/src/perspectives/mod.rs): `initialize_from_db`, which calls it at start-up.
- [model_query/sparql_builder.rs](../../../rust-executor/src/perspectives/model_query/sparql_builder.rs): `class_member`, `unindexed_member`.

</details>
