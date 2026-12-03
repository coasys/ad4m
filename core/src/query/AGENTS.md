# The query compiler

This folder compiles a query object to SPARQL, reads the rows through `perspective.querySparql`, and
gives records. The reads of `Ad4mModel` use it. An app that has its own query language lowers it to
the query object of `ir.ts` and calls the compiler.

| File                 | Job                                                                      |
| -------------------- | ------------------------------------------------------------------------ |
| `ir.ts`              | The query object: filter, sort, page, include, aggregate, walk           |
| `shape.ts`           | What a model class says about each field, and the hooks of an app        |
| `where.ts`           | The id query: membership, `where`, `order`, page, walk, counts           |
| `rows.ts`            | The rows: fields, included records, counts, getters, content             |
| `read.ts`            | The steps of a read, the walk by depth, cursors, the instances           |
| `live.ts`            | The read that stays up to date                                           |
| `collectionOrder.ts` | The order of an ordered relation                                         |
| `terms.ts`           | The terms of a query, the prefix table and `SparqlRefusal`               |
| `testSpace.ts`       | For tests only: an Oxigraph store with the layout of ADAM                |

`../model/sparql-mapper.ts` makes the query object from the `Query` of a model class.

## Public surface

- `readRows(models, perspective, query, options)`: the rows, `totalCount` and `nextCursor`.
- `readIds(...)`: the ids only, in order.
- `watchRows(models, perspective, query, project, options)`: a `LiveQuery`.
- `instancesOf(perspective, result, query)`: an instance of the model class of each row.
- `createCatalog(hooks)`: the shapes of the classes. The hooks of an app: `classOf` (the class that
  a class IRI names in a perspective), `predicate` (the predicate as ADAM stores it) and `refine`
  (what the app knows about a class that its decorators do not say).
- `Ad4mModel.readHooks`: `{ catalog, parent, instances }`. An app sets it to give the reads of the
  model classes the same knowledge. `parent` translates the `parent` option. `instances` changes the
  instances that a read gives.

A caller can give a stand-in of a model class (a proxy that gives the statics and the prototype).
The compiler reads the metadata from `prototype.constructor`.

## What ADAM gives

`querySparql` runs with the dataset rules of ADAM
(`mental-models/perspectives/querying/derived-data/`):

- The default graph holds the admitted links only. A query adds no guard of its own.
- A link is a triple and a reifier: `?r rdf:reifies <<( s p o )>>`. The reifier holds `ad4m:author`
  (an IRI), `ad4m:timestamp` (`xsd:dateTime`), `ad4m:proofValid` and `ad4m:status`.
- A value is a typed literal. A link to another node is an IRI.
- `GRAPH derived:all { ?s a <Class> }` is the type index.
- `derived:current` holds the value that wins for a single-valued field.

A perspective with more than one owner uses `derived:shared` and `derived:current-shared`. A query
with `linkStatus` reads the named graph of that status.

The queries declare `PREFIX` lines for `rdf:`, `xsd:`, `ad4m:` (`ad4m://ontology/`) and `derived:`
(`ad4m://derived/`). `terms.ts` is the only place with these full IRIs.

## The steps of a read

1. **The id query** selects `?s`. Membership is the type index (`by: 'type'`), the initial link of
   the class (`'link'`), or a link of one of its predicates (`'any'`, a class with no rule). Then
   the walk, the `where` as one `FILTER`, the sort keys with `GROUP BY ?s`, `?s` as the last key,
   and the page.
2. **The rows** read the links of the selected ids with their time and author, and the type of each
   related node. Each `include` is one more read for its members.
3. **The instances** are made by the model class of each row.

### The shapes that the ordered index answers

The executor answers some queries from its ordered index
(`rust-executor/src/perspectives/sparql_store/ordered.rs`). A read of one class that is ordered by
`createdAt` only writes `(MIN(?t) AS ?c)` and `ORDER BY DESC(?c) ASC(?s)` (or `ASC`). The class
marker is a constant IRI, and the members have no `FILTER`, `VALUES` or `UNION`. A read with no
`order` is oldest first. Keep these shapes when you change `where.ts`.

### Walks

A walk to any depth over one predicate is a property path. A walk with `levels`, a `maxDepth` or
more than one edge goes breadth first, one query for each depth.

`levels` and `limitPerAnchor` use `LATERAL`: the query of one anchor runs for each anchor. The
`where` applies in that query, before the limit.

- `limitPerAnchor` is one step. An anchor that another anchor holds can be in the answer.
- `levels` keeps a number of instances for each node of each depth. The answer never has an anchor
  of the walk.

## Rules of the values

- An absent value matches no comparison. An empty string is absent. `exists` is the one operator
  that asks about absence.
- `author` and `createdAt` of an instance are those of the link of its class marker, or of its
  earliest link. `updatedAt` is the time of the latest link of its own data.
- An ordered relation follows its `ad4m://collection_order` entries.
- A projection over a relation with no target class gives IDs. A `polymorphic` relation gives
  records, each read as its own class.
- A getter runs one SPARQL query for all the ids.
- A field with `resolveLanguage` asks the language for the content of each address
  (`language://expression`). Then the `transform` of the field runs, or the file decode when it has
  none. A field with a `transform` and no `resolveLanguage` transforms the stored value.
  `../shacl/NodeExpression.ts` evaluates the expressions with the rules of ADAM.
- A comparison and a sort use the stored value, not the transformed one. On a field with
  `resolveLanguage` they use `<ad4m://fn/expression_data>(?v)`: the `data` of a signed value, and
  an address as it is. A sort reads that data as a number or a time when it can.
- An `author` test on a field asks who wrote the link of the value. It is refused on a getter, on
  `id` and on a time. A class that does not have the field matches nothing.
- A row gives `__links` for the names or predicate IRIs that a read asks for in `links`: only the
  links that go out from the row. The links of a `local` field are Local links only.

## Live reads

A live read opens `perspective.liveSparql` for each query that it asks, as the signal of a change.
It gets the rows with `querySparql`, which the client answers from the live result of the same text
(`../mirror/AGENTS.md`). The watches of queries that a new read did not ask are disposed.

`watchRows` takes an `ids` function for a set of ids that something outside the query names. The
read runs it each time, and watches the queries that it asks. `where.producedByFlow` uses it.

## What a read refuses

A refused read fails with `ad4m query: <reason>` (`SparqlRefusal`). Nothing else answers it. A key
that the query does not know is refused, because to ignore it would give a wrong answer. Also:

- a comparison or a sort on a field that a getter computes;
- a nested `where`, a filtered count or a sort through a relation that names no target class;
- an aggregate other than `count`;
- a relation with a filter and no getter;
- the `links` of a getter, of a reverse relation, or of a name that is not a field or an IRI;
- an abstract class that no registered class implements;
- `levels` with `transitive` or `limitPerAnchor`, `limitPerAnchor` with `transitive`, and
  `maxDepth` without `transitive`;
- a cursor with no limit, with an offset, with a bounded walk, or with an order other than the time
  of creation;
- a cursor from a page in the other direction, and a cursor that no page gave.

`../model/sparql-mapper.ts` adds the refusals of the model `Query`.

## Tests

`vectors.test.ts` runs the query vectors of `__fixtures__/query.vectors.json`: a dataset, a query
object and the rows that it must give, the live ones included. `../model/model-reads.test.ts`,
`../model/model-reads-values.test.ts` (languages and transforms) and `../model/Ad4mModel.test.ts`
run the reads of the model classes. All of them use `testSpace.ts`. A test that depends on the
dataset rules uses that store, not a mock of the answers. The npm Oxigraph cannot register a
function, so `testSpace.ts` writes the rule of `ad4m://fn/expression_data` into each query.
