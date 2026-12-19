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

## Bulk import readiness

The streaming loader bypasses per-link maintenance. Before a nonempty load commits,
the store marks derived data dirty. Readers use structural membership instead of
trusting stale types or current values. The perspective refreshes its shapes after
the load and rebuilds the derived graphs of the shared store and of every private store, even when the rules are unchanged. Each rebuild after an import reads the
committed store (a private store with the shared store beside it), derives in parallel and ingests the derived triples in bulk, one load for each chunk of subjects, so
the index stays dirty until the rebuild commits. A change of shape without an import rebuilds in one transaction, and readers keep the old graphs until it commits. Only a
successful publication for the latest generation restores readiness. If refresh
fails, readers keep using the fallback and the next refresh retries the rebuild.
