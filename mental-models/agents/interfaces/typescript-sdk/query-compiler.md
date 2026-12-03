# Query compiler

The **query compiler** (`core/src/query`) turns a query object into SPARQL, reads the rows with `perspective.querySparql`, and gives records. All reads of the [model classes](model-classes.md) use it. An app that has its own query language lowers that language to the query object.

**Why:** One compiler in the SDK means that a model class read and the read of an app give the same answer. The executor runs plain SPARQL, and its [dataset rules](../../../perspectives/querying/sparql.md) apply to each read, so the compiler adds no guard of its own. An app cannot make a second compiler that differs in a small way.

**Parent:** [TypeScript SDK](README.md)

<details><summary>How it works</summary>

1. `lowerQuery` makes a query object (`ReadQuery`) from the `Query` of one or more model classes.
2. A catalog says what the decorators of a class say about each field. An app adds what it knows with hooks (`createCatalog`, `Ad4mModel.readHooks`).
3. The id query selects the instances: membership from the [type index](../../../perspectives/querying/derived-data/type-index.md), the walk of a `parent` scope, `where`, `order` and the page. A page in the order of the time of creation uses a shape that the [ordered index](../../../perspectives/querying/derived-data/ordered-index.md) answers.
4. The row queries read the links of those instances with author and time. Each `include` is one more read.
5. `instancesOf` makes an instance of the class of each row.
6. A live read opens `perspective.liveSparql` for each query that it asks. A change starts the read again ([Live queries](../../../perspectives/querying/live-queries.md)).

The compiler refuses a query that it cannot compile. The error starts with `ad4m query:`.

</details>

<details><summary>Where in the code</summary>

- [core/src/query/](../../../../core/src/query): the compiler. [AGENTS.md](../../../../core/src/query/AGENTS.md) holds its rules and refusals.
- [ir.ts](../../../../core/src/query/ir.ts): the query object. [shape.ts](../../../../core/src/query/shape.ts): `createCatalog`. [read.ts](../../../../core/src/query/read.ts): `readRows`, `instancesOf`. [live.ts](../../../../core/src/query/live.ts): `createLiveRead`.
- [core/src/model/sparql-mapper.ts](../../../../core/src/model/sparql-mapper.ts): `lowerQuery`, `findBySparql`, `watchBySparql`.
- [testSpace.ts](../../../../core/src/query/testSpace.ts): the test store with the graph layout of ADAM. [vectors.test.ts](../../../../core/src/query/vectors.test.ts): the query vectors.

</details>
