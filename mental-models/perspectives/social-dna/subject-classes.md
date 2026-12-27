# Subject classes

A **subject class** is a named SHACL node shape stored in a perspective. It lists properties and relations (each with a predicate, a datatype or target class, and a cardinality) and **actions**: JSON command lists for the constructor, the destructor and each property's setter, adder and remover. An **instance** is a base whose links satisfy the shape. The executor writes instances by running the actions and reads them with model queries.

**Why:** One stored definition serves every writer: the SDK, MCP tools, interpretation and apps on other executors run the same actions for the same class. The links present decide conformance, not a stored type tag, so any data with the right links is an instance. Actions declare link writes or language interactions.

The store keeps a [type index](../querying/type-index.md) of the classes each counting subject conforms to, abstract classes included. Conformance stays the truth; the index only answers it. Containment and governance do not read the index.

**Parent:** [Social DNA](README.md)

<details><summary>How it works</summary>

Registration:

1. An app's [model class](../../agents/interfaces/typescript-sdk/model-classes.md) generates the SHACL and sends one or more shapes with `perspective.registerShapes` (`register_shapes`, [Social DNA](README.md)). A class is keyed by its **target class IRI**, not by a name: two classes may share a name (`class_name_of` their IRIs), and the bare name then reads the least IRI.
2. `register_shapes` compares the own links each shape gives with the ones stored, as triples. Equal sets write nothing (`unchanged` in `RegisterResult`); the rest get one `Shared` diff under `sdna_change_mutex`. A call whose classes all match the cached registry answers without the mutex and without reading the stored shapes, so registering on every start is cheap. It refuses, writing nothing: two shapes for one target class, a shape URI another class holds, a shape URI not ending in `{Name}Shape`.
3. The write syncs to the neighbourhood like any shared links. SHACL links that arrive by sync get the same treatment: the shape cache and registry are dropped inside the store write ([Link write path](../links/write-path.md)).

Stored shape (links): `<class> rdf:type ad4m://SubjectClass`, `<class> ad4m://shape <shape>`, `<shape> sh:property <propShape>`, plus action literals under `ad4m://constructor`, `ad4m://destructor`, `ad4m://setter`, `ad4m://adder`, `ad4m://remover`, and flags such as `ad4m://local` and `ad4m://interpretation_hint`.

Writes: `perspective.mutate` is the one model write RPC (`instances::mutate`). It takes an ordered list of ops and writes their links in one batch: all of those links or none. Without `batch` the call commits once; with a caller's `batch` it stages into it and commits nothing. A later op sees the staged graph writes of earlier ops; language interaction effects are visible in reads only when mirrored into links. Each op is checked against the shape before it writes; a refusal carries the `InstanceError` as its data (status 422 for a failed shape check) and names the op (`opIndex`).

| Op | Runs |
|---|---|
| `create` (`class`, `id?`, `values`, `parent?`) | constructor actions; an interaction command receives all values, otherwise initial properties and collections are written; required properties must be present; `parent` adds it to a parent's relation or links it under a predicate |
| `update` (`class`, `id`, `set`, `add`, `remove`) | setters for `set` (`null` or `""` clears; an array on a relation sets its members), then the remover and adder of each collection item |
| `delete` (`class`, `id`) | destructor actions, else the links of the class's declared predicates; then every link that points at the instance |

`returns` picks the answer: the ids (default), or `rows`, each written instance as a read shows it after the commit (only without `batch`). MCP and harness `instance_*` writes each run one op through the same mutate boundary, sharing its validation, deferred interactions, atomic graph writes and effect reporting; the MCP `execute_commands` tool runs a raw command list (`execute_commands`) with no shape check.

`execute_commands` turns link-writing commands (`addLink`, `removeLink`, `setSingleTarget`, `collectionSetter`) into link writes; a command marked `local` writes a local link. A `collectionSetter` on a relation with a declared ordering strategy also writes ordering entries on the parent (`apply_collection_ordering` in [perspective_instance.rs](../../../rust-executor/src/perspectives/perspective_instance.rs), entries under [ordering/](../../../rust-executor/src/perspectives/ordering)). The model API gives the order guarantee: `set*` and `add*` (`add_to_collection` in `instances/`, through `order_appended`) write an entry for every member that has none, and connect an older member to the head first. A Shared add leaves out a member whose counting links are all Local (`members_for_append` in [order_appended.rs](../../../rust-executor/src/perspectives/perspective_instance/order_appended.rs)); a member that also has a Shared link stays, and a Local add keeps every member. A raw `addLink` command, like a raw link write, records no entry and gives no order guarantee.

An interaction command (`interact`, `Action::Interact`) in a constructor, setter, adder, remover or destructor invokes a language interaction. It runs as the writing agent, whether main or managed: `run_interaction_commands` passes that agent's context to `expression_interact`. The request needs the `expression:update` capability: `Session::acts_as` stamps that grant on the `AgentContext` the write runs under, and `check_interaction_caller` in [interaction_commands.rs](../../../rust-executor/src/perspectives/perspective_instance/interaction_commands.rs) refuses a context without it. A create's initial setters and an abstract update's actions are classified and admitted before their link values are resolved. An interaction constructor has exactly one action, receives all initial values and must return a nonempty address. Its minted URL replaces a nonblank provisional id in later ops’ targets, parents and reference-typed values, and becomes the id returned by `mutate` and adopted by the SDK. A collection prepared as an interaction is refused if its action list no longer invokes a language at dispatch. Property interactions sharing an expression and interaction are grouped, including through abstract classes. Destructors deduplicate only identical resolved interactions; distinct parameters run separately. Each op validates and stages its graph work before running interactions whose answers it does not need to stage. A constructor runs when its minted id is needed. A WebSocket cancellation before the first interaction attempt drops the mutation; after that attempt, the mutation finishes and returns its result or partial-effects error. Language effects cannot be rolled back, and a caller-owned batch refuses interactions. A failure after an interaction returns `partialEffects` with known minted ids, says no staged graph writes were published and warns that the mutate is not safe to repeat. Its cause includes validation values and underlying language-error text. A required interaction-backed collection removal checks the final membership, including an interact setter’s replacement and additions in the same update; unavailable membership, or a mirror after any earlier language interaction in the same mutate, is refused unless a set supplies the membership.

Reads go through [Model queries](../querying/model-queries.md). `perspective.subjectClassesOf` lists the classes a URI conforms to. An **abstract class** (for example the built-ins `ad4m://TextContent` and `ad4m://Mentioning`) reads several concrete classes. A write through it goes to the instance's own classes; creating one is refused.

</details>

<details><summary>Where in the code</summary>

- [perspectives/shacl_parser.rs](../../../rust-executor/src/perspectives/shacl_parser.rs): `SHACLShape`, `PropertyShape`, `AD4MAction`, `shape_links`, `shape_from_links`, `is_own_link`, `parse_shacl_to_links`, `class_name_of`.
- [perspectives/perspective_instance/shapes.rs](../../../rust-executor/src/perspectives/perspective_instance/shapes.rs): `register_shapes`, `shapes`, `RegisterResult`, `ShapeSummary`.
- [perspectives/perspective_instance.rs](../../../rust-executor/src/perspectives/perspective_instance.rs): `Command`, `Action`, `create_subject_raw`, `execute_commands`, `apply_collection_ordering`, `get_constructor_actions`, `resolve_property_value`.
- [perspectives/instances/](../../../rust-executor/src/perspectives/instances): `mutate.rs` (`mutate`, `MutateOp`, `ParentRef`, `Returns`) plans the ops of `perspective.mutate` over the validated writes in `write.rs` (`create_with`, `update_with`, `remove_with`, collection writers), with single-op MCP and harness adapters in `single.rs`; the RPC is in [api/perspective_instances_ws.rs](../../../rust-executor/src/api/perspective_instances_ws.rs).
- [perspectives/perspective_instance/abstract_classes.rs](../../../rust-executor/src/perspectives/perspective_instance/abstract_classes.rs), [model_query/abstract_classes.rs](../../../rust-executor/src/perspectives/model_query/abstract_classes.rs), [model_query/builtin_classes.rs](../../../rust-executor/src/perspectives/model_query/builtin_classes.rs).
- [perspectives/subject_classes_of.rs](../../../rust-executor/src/perspectives/subject_classes_of.rs), [perspectives/ordering/](../../../rust-executor/src/perspectives/ordering).
- MCP tools generated from SHACL: [mcp/shacl.rs](../../../rust-executor/src/mcp/shacl.rs), [mcp/tools/dynamic.rs](../../../rust-executor/src/mcp/tools/dynamic.rs).
- SDK: [core/src/shacl/SHACLShape.ts](../../../core/src/shacl/SHACLShape.ts); the model class side is on [Model classes](../../agents/interfaces/typescript-sdk/model-classes.md).

</details>
