# Type index

The **type index** holds one derived `rdf:type` triple for each instance of a subject class. It is the answer to "which classes is this base an instance of". Model queries and `perspective.subjectClassesOf` read it.

**Why:** Membership follows from the links: a base is an instance when it has the flags and the required properties of the class. One stored triple replaces a join over the shape in each query. Stored types that an app declares itself are not used, so a class definition stays the one rule.

**Parent:** [Querying](README.md)

<details><summary>How it works</summary>

| Named graph | Evidence |
|---|---|
| `ad4m://derived/all` | `valid` links in the store: in the shared store the shared links, in a private store, for a subject with a `local` flag or required-property link, its owner's local links and the shared ones |

1. The executor builds one rule for each concrete subject class from its shape, and one list of concrete classes for each abstract class.
2. The store keeps the rules in memory only. When the executor opens a stored perspective at start-up, and after each shape change, it gives the store the rules, and the store computes every base again. The shared store and each private store do this with one `derive` function, for the admitted and for the wide view alike.
3. A link write computes the bases of that link again, in the same transaction.
4. A bulk import does not. An import that adds links marks the index and the [current values](current-values.md) out of date before it commits. Until the rebuild that follows the load, model queries and `perspective.subjectClassesOf` test the links, and a SPARQL query reads the derived graphs as they are. That rebuild is not one transaction: it clears the derived graphs, reads the committed links and writes the derived triples in one small transaction per chunk of subjects (`type_index::rebuild_committed`), each chunk derived on one thread per core. The shared store and each private store that imported rebuild this way, also when the rules are unchanged; a private store reads the shared store beside its own. A shape change still rebuilds in one transaction.

The triples are not links: they are not signed, synced, exported or read by link queries.

A class with no flag value and no required property has no rule. A model query for such a class tests the links when it runs.

</details>

<details><summary>Where in the code</summary>

- [perspectives/sparql_store/type_index.rs](../../../rust-executor/src/perspectives/sparql_store/type_index.rs): `TypeRules`, `refresh`, `rebuild`, `rebuild_committed`, `types_of`.
- [perspectives/subject_classes_of.rs](../../../rust-executor/src/perspectives/subject_classes_of.rs): `membership_triples`, `class_rules`, `indexed_subject_classes_of`.
- [perspectives/perspective_instance/abstract_classes.rs](../../../rust-executor/src/perspectives/perspective_instance/abstract_classes.rs): `refresh_type_index`, which gives the store the rules; `clear_shape_cache` calls it.
- [perspectives/mod.rs](../../../rust-executor/src/perspectives/mod.rs): `initialize_from_db`, which calls it at start-up.
- [model_query/sparql_builder.rs](../../../rust-executor/src/perspectives/model_query/sparql_builder.rs): `class_member`, `unindexed_member`.

</details>
