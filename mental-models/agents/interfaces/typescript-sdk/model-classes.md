# Model classes

A **model class** is a TypeScript class that extends `Ad4mModel` and carries decorators (`@Model`, `@Property`, `@HasMany`, …). The SDK turns the decorators into a **subject class** (a SHACL shape), registers it in a perspective, and maps the class's methods to the executor's instance and model-query RPC calls. `useLiveQuery` in `ad4m-hooks` wraps the same calls for React and Vue.

**Why:** App authors work with typed objects, while the executor stores only links and SHACL. The decorators are the one place where an app declares its schema. The executor gets the generated SHACL and needs no app code to read or write instances ([Subject classes](../../../perspectives/social-dna/subject-classes.md)). Queries and live queries run in the executor ([Model queries](../../../perspectives/querying/model-queries.md)), so the SDK sends a query and receives instances, not raw links.

**Parent:** [TypeScript SDK](README.md)

<details><summary>How it works</summary>

| App call | SDK path | Executor RPC |
|---|---|---|
| `Message.register(perspective)`, `Ad4mModel.registerAll(perspective, [..])` | `generateSHACL()` from the decorators → `PerspectiveProxy.registerShapes`, one call for all classes | `perspective.registerShapes` (`RegisterResult`: `unchanged`, `written`, `generation`) |
| `new Message(perspective); m.save()` (new), `Message.create(..)` | one `create` op with the initial values and relations (and `parent` when given); adopts the returned id, including an interaction constructor's minted URL | `perspective.mutate` |
| `m.save()` (fetched), `Message.update(..)` | one `update` op with only the fields changed since the snapshot; a value of `null` or `''` clears the property (the executor refuses it on a required one) | `perspective.mutate` |
| `m.delete()`, `Message.delete(..)` | one `delete` op: the executor removes the links of the class's own predicates, then every incoming link | `perspective.mutate` |
| `Message.findAll(perspective, query)`, `findOne`, `findPage`, `count` | `Ad4mModel.of(Message)` → class name + the typed query (`ModelQueryInput`) | `perspective.modelQuery` |
| `Ad4mModel.of(A, B).findAll(perspective, query)` (also `findOne`, `findPage`, `count`); `Ad4mModel.of("Name", …)` by class name | a `ModelSet`: one query over several classes (a union) | `perspective.modelQuery` |
| `Message.query(perspective, query).subscribe(cb)`, `Ad4mModel.of(A, B).query(perspective, query)`, `useLiveQuery` | a `LiveQuery` (`first` for the first page; applies deltas, resyncs on a gap or a lag, subscribes again after a reconnect) | `perspective.subscribe` (with `model`), `resyncSubscription` ([Live queries](../../../perspectives/querying/live-queries.md)) |
| `Ad4mModel.transaction(perspective, fn)` | one batch for every call that passes `tx.batchId`; the model writes queue and go out as one `perspective.mutate` call at the end, so a refused op fails them all | `createBatch`, `perspective.mutate` with `batch`, `commitBatch` ([Link write path](../../../perspectives/links/write-path.md)) |

1. `@Model({ name })` names the class. `@Property`, `@Optional`, `@ReadOnly` and `@Flag` declare properties (predicate, resolve language, `local`). `@HasMany`, `@HasOne`, `@BelongsToOne` and `@BelongsToMany` declare relations.
2. `shacl-gen.ts` writes one `sh:PropertyShape` per property: declarations only, plus the `call` actions a mounted class gives.
3. `Ad4mModel.fromJSONSchema` and `fromSHACL` build a model class at runtime, without decorators.
4. A query is one object of the generated type `ModelQueryInput`. The SDK writes what only it knows (a `parent` given as a model class, the relation a `$` projection counts, `order` as key and direction pairs, `toWireQuery`); the executor does the rest and refuses a key it does not know.
5. `registerShapes` is idempotent in the executor: a class whose stored shape already is its shape writes nothing (`unchanged`), so registering on every start is cheap ([Subject classes](../../../perspectives/social-dna/subject-classes.md)).

</details>

<details><summary>Where in the code</summary>

- [core/src/model/Ad4mModel.ts](../../../../core/src/model/Ad4mModel.ts): `Ad4mModel` (`register`, `registerAll`, `save`, `delete`, `findAll`, `findOne`, `findPage`, `count`, `query`, `of`, `transaction`, `fromJSONSchema`, `fromSHACL`).
- [core/src/model/ModelSet.ts](../../../../core/src/model/ModelSet.ts): `ModelSet`, the reads of one class or several (`findAll`, `findOne`, `findPage`, `count`, `query`); every static read goes through it.
- [core/src/model/decorators.ts](../../../../core/src/model/decorators.ts): the decorators and their metadata registries.
- [core/src/model/shacl-gen.ts](../../../../core/src/model/shacl-gen.ts): decorators to `SHACLShape`.
- Model queries are compiled to SPARQL in the executor only ([model_query/compile/](../../../../rust-executor/src/perspectives/model_query/compile)); the SDK sends the typed query ([query-common.ts](../../../../core/src/model/query-common.ts)).
- [core/src/perspectives/PerspectiveProxy.ts](../../../../core/src/perspectives/PerspectiveProxy.ts): `registerShapes`, `shapes`, `modelQuery`, `liveSparql`, `mutate`.
- [core/src/perspectives/PerspectiveClient.ts](../../../../core/src/perspectives/PerspectiveClient.ts): `subscribe` opens a live query.
- [core/src/perspectives/LiveQuery.ts](../../../../core/src/perspectives/LiveQuery.ts): one live query on the client.
- [ad4m-hooks/react/src/useLiveQuery.ts](../../../../ad4m-hooks/react/src/useLiveQuery.ts), [ad4m-hooks/vue/src/useLiveQuery.ts](../../../../ad4m-hooks/vue/src/useLiveQuery.ts): the hooks.
- Tests against a running executor: [tests/js/tests/model/](../../../../tests/js/tests/model). Guide: [docs-src/pages/developer-guides/model-classes.mdx](../../../../docs-src/pages/developer-guides/model-classes.mdx).

</details>
