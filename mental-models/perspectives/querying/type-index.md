# Type index

The **type index** holds one derived `rdf:type` triple for each instance of a subject class. It is the answer to "which classes is this base an instance of". Model queries and `perspective.subjectClassesOf` read it.

**Why:** Membership follows from the links: a base is an instance when it has the flags and the required properties of the class. One stored triple replaces a join over the shape in each query. Stored types that an app declares itself are not used, so a class definition stays the one rule.

**Parent:** [Querying](README.md)

<details><summary>How it works</summary>

| Named graph | Evidence |
|---|---|
| `ad4m://derived/all` | `valid` links in the store: in the shared store the shared links, in a private store, for a subject with a `local` flag or required-property link, its owner's local links and the shared ones |

1. The executor builds one rule for each concrete subject class from its shape, and one list of concrete classes for each abstract class.
2. The store keeps the rules in memory only. When the executor opens a stored perspective at start-up, and after each shape change, it gives the store the rules. Each rebuild records a fingerprint of its rules. The store computes every base again only when the recorded fingerprint differs from that of the given rules, or there is none: after a clear, and after a write that the store could not index (before it had rules, or a bulk load that did not finish). A shape change on a store built from the rules it replaces computes again only the classes the change names. The shared store and each private store compute the bases with one `derive` function, for the admitted and for the wide view alike. Each store takes its rules, and clears its owed full rebuild, while it holds its own writer lock.
3. A link write computes the bases of that link again, in the same transaction.
4. Each member also has a **`since`** for each class: the latest, over the class's constraints (each fixed-value flag and each required property), of the earliest admitted link that satisfies that constraint. It is stored as one triple `<base> ad4m://derived/since/{class} "…"^^xsd:dateTime` beside the `rdf:type` triple. For a class with only a flag it is the time of the flag.
5. The same transaction keeps the [scope index](model-queries.md): each member of a class has a list entry at its `since` and a small record of that time and its author. The ordered SPARQL time probe reads the same triple, so both paths give one order.
6. A bulk import does not keep them in step. An import that adds links marks the index and the [current values](current-values.md) out of date and forgets the recorded fingerprint before it commits, and the scope index is not ready. Until the rebuild that follows the load, model queries and `perspective.subjectClassesOf` test the links, and a SPARQL query reads the derived graphs as they are. That rebuild is not one transaction: it clears the derived graphs and the scope index, reads the committed links and writes the derived triples and list entries in one small transaction per chunk of subjects (`type_index::rebuild_committed`), each chunk derived on one thread per core, and records the fingerprint last. The shared store and each private store rebuild this way, also when the rules are unchanged; a private store reads the shared store beside its own.
7. A shape change's rebuild (`type_index::rebuild_classes`) is chunked the same way but scoped: only the classes the change names — their `rdf:type` rows, their `since` triples, their scope index lists, the abstracts that read them, and the current values of the single-valued properties they declare — and only those types read as out of date while it runs. Each chunk changes the derived rows and the scope index entries of its subjects in one transaction. The shared store rebuilds the rows of those classes alone. A private store works out again every subject it holds a link of, which gives the rows a full rebuild gives, and writes no abstract row (the shared store owns them). Each store marks its own classes out of date; a read of the overlay treats a class as out of date when either the shared store or the viewer's private store marks it. A model query on another class keeps the index, and so does an ordered SPARQL read of another class; one on a class being rebuilt tests the links, or runs as plain SPARQL. The chunks write straight into the derived graphs — one transaction per chunk of subjects, with the changed abstracts' `rdfs:subClassOf` rows in the first — so during any rebuild a SPARQL query on the derived graphs can cross a partial set of the rows being rewritten. A model query and `perspective.subjectClassesOf` snapshot the out-of-date marks when they plan and compare them after the read, and so does an ordered read: a mark that moved re-runs the query, and a class still marked tests the links (or runs as plain SPARQL), so none answers a chunk boundary's partial set. A scoped rebuild forgets the recorded fingerprint when it starts and records the new one when it ends. A rebuild that fails mid-way leaves the chunks it committed and no fingerprint; the changed classes stay marked out of date and their diff stays pending, so the next install rebuilds them even when the rules it brings are the installed ones, and a restart rebuilds in full.

The triples are not links: they are not signed, synced, exported or read by link queries.

A class with no flag value and no required property has no rule. A model query for such a class tests the links when it runs.

</details>

<details><summary>Where in the code</summary>

- [perspectives/sparql_store/type_index.rs](../../../rust-executor/src/perspectives/sparql_store/type_index.rs): `TypeRules`, `refresh`, `rebuild`, `rebuild_committed`, `rebuild_classes`, `types_of`.
- [perspectives/subject_classes_of.rs](../../../rust-executor/src/perspectives/subject_classes_of.rs): `membership_triples`, `class_rules`, `indexed_subject_classes_of`.
- [perspectives/perspective_instance/abstract_classes.rs](../../../rust-executor/src/perspectives/perspective_instance/abstract_classes.rs): `refresh_type_index`, which gives the store the rules; `clear_shape_cache` calls it.
- [perspectives/mod.rs](../../../rust-executor/src/perspectives/mod.rs): `initialize_from_db`, which calls it at start-up.
- [perspectives/scope_index/](../../../rust-executor/src/perspectives/scope_index): the lists and records the same transaction keeps.
- [model_query/sparql_builder.rs](../../../rust-executor/src/perspectives/model_query/sparql_builder.rs): `class_member`, `unindexed_member`.

</details>
