# Type index

The **type index** holds one derived `rdf:type` triple for each instance of a subject class. It is the answer to "which classes is this base an instance of". Model queries and `perspective.subjectClassesOf` read it.

**Why:** Membership follows from the links: a base is an instance when it has the flags and the required properties of the class. One stored triple replaces a join over the shape in each query. Stored types that an app declares itself are not used, so a class definition stays the one rule.

**Parent:** [Querying](README.md)

<details><summary>How it works</summary>

| Named graph | Evidence |
|---|---|
| `ad4m://derived/all` | `valid` links in the store: in the shared store the shared links, in a private store, for a subject with a `local` flag or required-property link, its owner's local links and the shared ones |

1. The executor builds one rule for each concrete subject class from its shape, and one list of concrete classes for each abstract class.
2. The store keeps the rules in memory only. When the executor opens a stored perspective at start-up, and after each shape change, it gives the store the rules. Each rebuild records a fingerprint of its rules, in its own transaction. The store computes every base again only when the recorded fingerprint differs from that of the given rules, or there is none: after a clear, and after a write that the store could not index (before it had rules, or a bulk load that did not finish). The shared store and each private store compute the bases with one `derive` function, for the admitted and for the wide view alike.
3. A link write computes the bases of that link again, in the same transaction.
4. Each member also has a **`since`** for each class: the latest, over the class's constraints (each fixed-value flag and each required property), of the earliest admitted link that satisfies that constraint. It is stored as one triple `<base> ad4m://derived/since/{class} "…"^^xsd:dateTime` beside the `rdf:type` triple. For a class with only a flag it is the time of the flag.
5. The same transaction keeps the [scope index](model-queries.md): each member of a class has a list entry at its `since` and a small record of that time and its author. A compiled query's creation-time order reads the same triple, so both paths give one order.
6. A bulk import does not keep them in step. An import that adds links marks the index and the [current values](current-values.md) out of date and forgets the recorded fingerprint before it commits, and the scope index is not ready. Until the rebuild that follows the load, model queries and `perspective.subjectClassesOf` test the links, and a SPARQL query reads the derived graphs as they are. That rebuild is not one transaction: it clears the derived graphs and the scope index, reads the committed links and writes the derived triples and list entries in one small transaction per chunk of subjects (`type_index::rebuild_committed`), each chunk derived on one thread per core, and records the fingerprint last. The shared store and each private store rebuild this way, also when the rules are unchanged; a private store reads the shared store beside its own. A shape change without an import rebuilds in one transaction.

The triples are not links: they are not signed, synced, exported or read by link queries.

A class with no flag value and no required property has no rule. A model query for such a class tests the links when it runs.

</details>

<details><summary>Where in the code</summary>

- [perspectives/sparql_store/type_index.rs](../../../rust-executor/src/perspectives/sparql_store/type_index.rs): `TypeRules`, `refresh`, `rebuild`, `rebuild_committed`, `types_of`.
- [perspectives/subject_classes_of.rs](../../../rust-executor/src/perspectives/subject_classes_of.rs): `membership_triples`, `class_rules`, `indexed_subject_classes_of`.
- [perspectives/perspective_instance/abstract_classes.rs](../../../rust-executor/src/perspectives/perspective_instance/abstract_classes.rs): `refresh_type_index`, which gives the store the rules; `clear_shape_cache` calls it.
- [perspectives/mod.rs](../../../rust-executor/src/perspectives/mod.rs): `initialize_from_db`, which calls it at start-up.
- [perspectives/scope_index/](../../../rust-executor/src/perspectives/scope_index): the lists and records the same transaction keeps.
- [model_query/compile/links.rs](../../../rust-executor/src/perspectives/model_query/compile/links.rs): `member`, the membership pattern of each kind of class ([read_shape.rs](../../../rust-executor/src/perspectives/model_query/read_shape.rs): `Membership`).

</details>
