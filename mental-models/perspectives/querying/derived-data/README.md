# Derived data

The executor keeps **derived data** beside the links in each perspective's store: facts and lists that follow from the links and the subject classes. It writes them in the transaction of the link write. They are not links: they are not signed, synced or exported.

**Why:** A reader would otherwise compute the same answer from the links in each query. The links stay the truth, so the executor can compute all derived data again.

**Parent:** [Querying](../README.md)

## Parts
- [Type index](type-index.md): the derived `rdf:type` triples that answer class membership.
- [Current values](current-values.md): the derived graphs that hold one value for each single-valued property.
- [Ordered index](ordered-index.md): the time-ordered lists that answer the newest page and the count.
