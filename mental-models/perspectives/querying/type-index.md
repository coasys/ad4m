# Type index

The **type index** holds one derived `rdf:type` triple for each instance of a subject class. It is the answer to "which classes is this base an instance of". Model queries and `perspective.subjectClassesOf` read it.

**Why:** Membership follows from the links: a base is an instance when it has the flags and the required properties of the class. One stored triple replaces a join over the shape in each query. Stored types that an app declares itself are not used, so a class definition stays the one rule.

**Parent:** [Querying](README.md)

<details><summary>How it works</summary>

| Named graph | Evidence |
|---|---|
| `ad4m://derived/all` | `valid` links in the store: in the shared store the shared links, in a private store, for a subject with a `local` flag or required-property link, its owner's local links and the shared ones |

1. The executor builds one rule for each concrete subject class from its shape, and one list of concrete classes for each abstract class.
2. The store keeps the rules in memory only. When the executor opens a stored perspective at start-up, and after each shape change, it gives the store the rules. At start-up it computes every base again; a shape change recomputes only the classes the change names. The shared store and each private store do this on their own derived graphs, with one `derive` function for the admitted and for the wide view alike.
3. A link write computes the bases of that link again, in the same transaction.
4. A bulk import does not. An import that adds links marks the index and the [current values](current-values.md) out of date before it commits. Until the rebuild that follows the load, model queries and `perspective.subjectClassesOf` test the links, and a SPARQL query reads the derived graphs as they are. That rebuild is not one transaction: it clears the derived graphs, reads the committed links and writes the derived triples in one small transaction per chunk of subjects (`type_index::rebuild_committed`), each chunk derived on one thread per core. The shared store and each private store that imported rebuild this way, also when the rules are unchanged; a private store reads the shared store beside its own.
5. A shape change's rebuild (`type_index::rebuild_classes`) is chunked the same way but scoped: only the classes the change names — their `rdf:type` rows, the abstracts that read them, and the current values of the single-valued properties they declare — and only those types read as out of date while it runs. The shared store rebuilds the rows of those classes alone. A private store works out again every subject it holds a link of, which gives the rows a full rebuild gives, and writes no abstract row (the shared store owns them). Each store marks its own classes out of date; a read of the overlay treats a class as out of date when either the shared store or the viewer's private store marks it. A model query on another class keeps the index; one on a class being rebuilt tests the links. The chunks write straight into the derived graphs — one transaction per chunk of subjects, with the changed abstracts' `rdfs:subClassOf` rows in the first — so during any rebuild a SPARQL query on the derived graphs can cross a partial set of the rows being rewritten. A model query and `perspective.subjectClassesOf` snapshot the out-of-date marks when they plan and compare them after the read: a mark that moved re-runs the query, and a class still marked tests the links, so neither answers a chunk boundary's partial set. A rebuild that fails mid-way leaves the chunks it committed; the changed classes stay marked out of date and their diff stays pending, so the next install rebuilds them even when the rules it brings are the installed ones.

The triples are not links: they are not signed, synced, exported or read by link queries.

A class with no flag value and no required property has no rule. A model query for such a class tests the links when it runs.

</details>

<details><summary>Where in the code</summary>

- [perspectives/sparql_store/type_index.rs](../../../rust-executor/src/perspectives/sparql_store/type_index.rs): `TypeRules`, `refresh`, `rebuild`, `rebuild_committed`, `rebuild_classes`, `types_of`.
- [perspectives/subject_classes_of.rs](../../../rust-executor/src/perspectives/subject_classes_of.rs): `membership_triples`, `class_rules`, `indexed_subject_classes_of`.
- [perspectives/perspective_instance/abstract_classes.rs](../../../rust-executor/src/perspectives/perspective_instance/abstract_classes.rs): `refresh_type_index`, which gives the store the rules; `clear_shape_cache` calls it.
- [perspectives/mod.rs](../../../rust-executor/src/perspectives/mod.rs): `initialize_from_db`, which calls it at start-up.
- [model_query/sparql_builder.rs](../../../rust-executor/src/perspectives/model_query/sparql_builder.rs): `class_member`, `unindexed_member`.

</details>
