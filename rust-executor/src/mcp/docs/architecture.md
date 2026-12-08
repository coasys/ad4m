# AD4M Architecture

## Agent-Centric Model

AD4M inverts the traditional app-centric paradigm. Instead of users creating accounts on applications, each agent (user or AI) runs their own AD4M executor — a personal semantic web node.

- **No central servers** — agents communicate P2P via Holochain
- **Data sovereignty** — all data lives in agent-controlled perspectives
- **Protocol evolvability** — languages abstract away storage, enabling migration without data loss

## Perspectives

A perspective is a subjective graph of links — a personal knowledge graph. Every piece of data in AD4M exists as links within perspectives.

```
Perspective "My Notes"
├── Link: (ad4m://self) --has_name--> (literal:string:Data)
├── Link: (ad4m://self) --has_role--> (literal:string:AI Agent)
└── Link: (did:key:z6Mk...) --authored--> (Qm...expression-hash)
```

Perspectives are local by default. Publishing a perspective as a neighbourhood makes it shared.

### Key Operations

- `add_perspective(name)` — create a new perspective
- `query_links(perspective_id, source?, predicate?, target?)` — query links by source/predicate/target
- `add_link(perspective_id, source, predicate, target)` — add a link
- `add_model(perspective_id, class_name, shacl_json)` — register a subject class schema
- `describe_perspective(perspective_id)` — the way to discover what's registered: every class's properties/collections/flows as data, and the `prefixes` that stand for IRI namespaces, in one call, instead of inspecting the raw SHACL links
- `sparql_query(perspective_id, query)` — one read-only SPARQL 1.2 query on the links you may read, for what the instance tools cannot ask. `SELECT` rows keep each term's kind, datatype and language
- `instance_create` / `instance_query` / `instance_get` / `instance_update` / `instance_add_to_collection` / `instance_remove_from_collection` / `instance_remove` — the way to read/write instances of any registered class, taking `class_name` as a parameter. See "Generated MCP Tools" below for how this relates to per-class tool generation
- `instance_transcript(perspective_id, parent, limit?)` — the newest N children of a node (through the built-in `Container`) that carry text, as a chronological plain-text transcript (timestamp, author, text). One model query on the built-in abstract class TextContent: every class with a `text` property or a property aliased to `text`. The way to read a chat channel; `instance_query` has no ordering parameter and returns the oldest matches first
- `add_child(perspective_id, parent, child)` / `get_children(perspective_id, parent, limit?)` — the containment tree, class-agnostic: neither node needs to be an instance (e.g. channels under `ad4m://self`). A node's children are its `ad4m://has_child` targets, plus those of its class's own `children` relation (the built-in `Container`); `add_child` writes through that relation when the parent's class has one. `get_children` returns `id`, `timestamp`, `author` per child, oldest first, plus `total_count`

## Links

The fundamental data unit. An RDF-like triple:

```typescript
interface Link {
  source: string; // URI — what the link is about
  predicate?: string; // URI — the relationship type (optional)
  target: string; // URI — what it points to
}
```

Wrapped as `LinkExpression` with metadata:

```typescript
interface LinkExpression {
  data: Link; // The actual triple
  author: string; // DID of creator
  timestamp: string; // ISO datetime
  proof: object; // Cryptographic signature
}
```

### URI Conventions

- `ad4m://self` — the perspective itself
- `literal:string:value` — inline string literal
- `literal:number:42` — inline number
- `literal:json:{"key":"value"}` — inline JSON
- `did:key:z6Mk...` — agent identity
- `Qm...` — content-addressed expression (language-specific)

### Links Alone Don't Give You Uniqueness

`addLink` is a raw graph-edge primitive — `add_link(perspective_id, source, predicate, target)` writes exactly the triple you give it and has no opinion about whether `source` or `target` uniquely identifies anything in your domain. Link directly against content (e.g. using a message's text itself as the source or target of a link, instead of a dedicated instance IRI) and two logically distinct entities with identical content collapse onto the same graph node — there's nothing left to tell them apart.

**Reifiers provide provenance, not identity.** Every link is stored with an RDF 1.2 reifier — `<link:HASH> rdf:reifies <<( source predicate target )>>` — carrying author, timestamp, and signature metadata for that specific triple-assertion (`rust-executor/src/perspectives/sparql_store.rs`). This answers "who claimed this link, when, and is it validly signed" for any individual write. It does **not** give the entity the triple describes a stable, addressable identity. Two different messages, each independently reified with their own author and timestamp, are still indistinguishable as entities if both use the same literal as their source/target — the reifier authenticates the assertion, not the thing being asserted about.

**Subject classes are the canonical fix.** Instantiating a subject class always mints a fresh, random, content-independent base expression (called `base_uri` on the `instance_*` tools, `expression_address` on the legacy per-class tools — same concept, two names depending which surface you're on; `ad4m://obj/<24 random chars>`, see `core/src/model/Ad4mModel.ts`) *before* any property is written, and every property write for that instance uses this IRI as the link's `source` — never the property's own value. Two instances with byte-identical properties therefore stay distinct: identity lives in the instance's IRI, not in whatever its properties happen to hold. Work at the class/model level (`add_model` to define; `instance_create`/`instance_*` to consume, `{class}_create` as the opt-in legacy alternative) rather than writing raw links directly, unless you're deliberately reconstructing this uniqueness guarantee yourself.

## Languages

Protocol abstractions that handle expression storage and retrieval. A language defines:

- How to create expressions (write)
- How to retrieve expressions by address (read)
- Optionally: real-time sync via Holochain

Examples:

- **Holochain-based languages** — P2P shared state (used for neighbourhoods)
- **Note/IPFS language** — content-addressed immutable storage
- **Direct message language** — encrypted P2P messaging

Languages are installed from the bootstrap seed on first init.

## Neighbourhoods

A shared perspective. Created by publishing a local perspective with a link language (Holochain DNA for sync).

```
Agent A's Perspective ←──sync──→ Agent B's Perspective
         └──── Link Language (Holochain) ────┘
```

### Creating a Neighbourhood

1. Create a perspective
2. Publish with a link language: `neighbourhood_publish_from_perspective(perspective_uuid, link_language, name?)`
3. Share the `neighbourhood://...` URL

### Joining a Neighbourhood

1. `neighbourhood_join_from_url(url)` — downloads meta, installs required languages, syncs links

## Subject Classes (SHACL SDNA)

Subject classes impose structure on the link graph using SHACL (Shapes Constraint Language). They define schemas that map object-oriented concepts to link patterns.

### How It Works

Classes are registered via the `add_model` MCP tool (the `perspective.registerShapes` RPC; `register_shapes()` in Rust) using a JSON representation of a SHACL shape. The JSON is parsed by `SHACLShape` / `PropertyShape` structs and converted to RDF links in the perspective. A class is its target class IRI. Registering the same shape again writes nothing. A class name (the IRI's local name) is unique in a perspective: a class whose name another registered class already has is refused.

Each instance's identity is its base expression — a freshly generated, content-independent `ad4m://obj/<id>` IRI (see [Links Alone Don't Give You Uniqueness](#links-alone-dont-give-you-uniqueness) above). This is what makes subject classes the canonical way to model anything where two instances might end up with identical property values.

Registering a class this way is unaffected by the static-tools change — `add_model` is the same call either way. What changed is how you *consume* the class afterward: `describe_perspective` returns it as data, and `instance_*` tools read/write it by `class_name`, without requiring a generated tool per class (see "Generated MCP Tools" below).

### SHACL JSON Format

```json
{
  "target_class": "message://Message",
  "constructor_actions": [
    {
      "action": "addLink",
      "source": "this",
      "predicate": "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
      "target": "message://Message"
    }
  ],
  "destructor_actions": [
    {
      "action": "removeLink",
      "source": "this",
      "predicate": "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
      "target": "message://Message"
    }
  ],
  "properties": [
    {
      "path": "message://body",
      "name": "body",
      "datatype": "http://www.w3.org/2001/XMLSchema#string",
      "min_count": 1,
      "max_count": 1,
      "writable": true,
      "setter": [
        {
          "action": "setSingleTarget",
          "source": "this",
          "predicate": "message://body",
          "target": "value"
        }
      ]
    },
    {
      "path": "message://reactions",
      "name": "reactions",
      "node_kind": "IRI",
      "collection": true,
      "adder": [
        {
          "action": "addLink",
          "source": "this",
          "predicate": "message://reactions",
          "target": "value"
        }
      ],
      "remover": [
        {
          "action": "removeLink",
          "source": "this",
          "predicate": "message://reactions",
          "target": "value"
        }
      ]
    }
  ]
}
```

### Top-Level Fields

| Field                 | Type            | Description                                                                                                     |
| --------------------- | --------------- | --------------------------------------------------------------------------------------------------------------- |
| `target_class`        | string (URI)    | Fully qualified class URI. The scheme becomes the namespace (e.g. `message://Message` → namespace `message://`) |
| `constructor_actions` | AD4MAction[]    | Link operations executed when creating an instance                                                              |
| `destructor_actions`  | AD4MAction[]    | Link operations executed when deleting an instance                                                              |
| `properties`          | PropertyShape[] | Property definitions (see below)                                                                                |

### PropertyShape Fields

| Field              | Type         | Description                                                            |
| ------------------ | ------------ | ---------------------------------------------------------------------- |
| `path`             | string (URI) | Predicate URI used in links for this property                          |
| `name`             | string?      | Property name (derived from `path` if omitted)                         |
| `datatype`         | string?      | Value type constraint, e.g. `http://www.w3.org/2001/XMLSchema#string`, `http://www.w3.org/2001/XMLSchema#dateTime`           |
| `min_count`        | number?      | Minimum cardinality. `1` = required on creation                        |
| `max_count`        | number?      | Maximum cardinality, stored as `http://www.w3.org/ns/shacl#maxCount`. On a relation, `1` makes it hydrate as a single value. On an ordinary property it does **not** make the property multi-valued — that is `collection` below |
| `writable`         | bool?        | Whether the property can be updated after creation                     |
| `collection`       | bool?        | Marks an ordinary property multi-valued. This flag alone is what `describe_perspective` reads back as a collection; `max_count` is not a substitute |
| `node_kind`        | string?      | `"IRI"` if the value is a URI rather than a literal. **Does not by itself make the property a relation** — see below |
| `relation_kind`    | string?      | Makes the property a typed relation: `"hasOne"`, `"hasMany"`, `"belongsToOne"`, `"belongsToMany"` (camelCase values, snake_case field) |
| `target_class_name`| string?      | Bare local name of the class on the other end, e.g. `"Author"` (not the URI)                                        |
| `local`            | bool?        | If true, links are stored locally (not shared in neighbourhood)        |
| `resolve_language` | string?      | Language to use when resolving expression URIs (e.g. `"literal"`)      |
| `setter`           | AD4MAction[] | Actions for setting a scalar property value                            |
| `adder`            | AD4MAction[] | Actions for adding to a collection                                     |
| `remover`          | AD4MAction[] | Actions for removing from a collection                                 |

### Declaring a relation (not just an IRI)

A property becomes a relation only when relation metadata is present —
`relation_kind`, `target_class_name`, or an `http://www.w3.org/ns/shacl#class` target. `node_kind: "IRI"`
alone produces a **plain string property**: `describe_perspective` then reports
`"type": "string"`, and the value is never hydrated as a linked instance.

```json
{
  "path": "book://author",
  "name": "author",
  "relation_kind": "hasOne",
  "target_class_name": "Author",
  "max_count": 1,
  "setter": [
    {
      "action": "setSingleTarget",
      "source": "this",
      "predicate": "book://author",
      "target": "value"
    }
  ]
}
```

Verify with `describe_perspective` after registering: a correct relation reports
`"type": "reference"` with `relation_kind` and `target_class`.

Two traps around relations and setters:

- **A `hasOne` relation without a `setter` is dead on write.** `instance_create`
  rejects it with a clear error, but `describe_perspective` shows it identically
  to a working relation — no read-only flag, no hint. `hasMany` needs no setter
  (the `adder` covers it), which makes the asymmetry easy to miss.
- **`class_name` must be the local name of `target_class`** (`"Task"`, never
  `"board://Task"`). The two ways to get this wrong fail differently:
  - *Unrelated name* (`class_name: "Mismatch"`, `target_class: "board://Task"`):
    returns `{"success": true, "class_name": "Mismatch"}` but registers `Task`.
    You notice immediately, because querying `Mismatch` fails.
  - *URI form* (`class_name: "board://Task"` matching `target_class`): far nastier.
    The class registers, `describe_perspective` lists it looking completely normal,
    and **every property is silently read-only** — setters get stored under the SDNA
    name while the schema is read via `target_class`. Nothing tells you until the
    first write is rejected.

  Executors carrying the `add_model` validation reject both with an explicit error
  naming the expected local name; older ones return `success: true`.

### AD4MAction Fields

| Field       | Type   | Description                                                    |
| ----------- | ------ | -------------------------------------------------------------- |
| `action`    | string | Operation: `"addLink"`, `"removeLink"`, or `"setSingleTarget"` |
| `source`    | string | `"this"` (instance URI) or a literal URI                       |
| `predicate` | string | Predicate URI for the link                                     |
| `target`    | string | `"value"` (substituted at runtime) or a literal URI            |
| `local`     | bool?  | If true, this action writes a `LinkStatus::Local` link — kept in this executor's store, never gossiped to the neighbourhood |

`local` exists in two positions, and the **property shape is the one to use**:

| Position                        | Scope                                                        |
| ------------------------------- | ------------------------------------------------------------ |
| `"local": true` on the property shape | Every action of that property (`setter`/`adder`/`remover`) plus the `constructor_actions`/`destructor_actions` entries on its predicate. `add_model` propagates it at registration time. |
| `"local": true` on one action   | That action only. Wins over the propagated property-level flag, so it can also be used to opt a single action out. |

Declaring it per-action is what makes a property end up stored inconsistently:
the constructor entry for an `initial` or `required` value is easy to forget,
and then the first value written is shared while every later one is local. The
property-level flag covers both. `describe_perspective` surfaces it as
`"local": true` on the property.

Local means *executor*-private, not *user*-private: on a multi-user executor
every user of that executor shares the same local links (issue #1024).

### Generated MCP Tools

Per-class tool generation over MCP is **opt-in**, controlled by the `dynamicClassTools` config flag (`ad4m-executor run --dynamic-class-tools true`, default `false`). With it off — the default — a registered class is consumed exclusively through the generic `instance_*` tools (`instance_create(class_name=..., properties=...)` etc., see the overview), not through auto-generated per-class tool names. The table below describes what gets generated **when `dynamicClassTools` is enabled**:

| Property type                                     | Generated tools                                                      |
| -------------------------------------------------- | --------------------------------------------------------------------- |
| Scalar (`max_count: 1`)                           | `{class}_set_{prop}`                                                 |
| Collection (`collection: true` or no `max_count`) | `{class}_get_{prop}`, `{class}_add_{prop}`, `{class}_remove_{prop}` |

Plus one `{class}_create` / `_query` / `_list` / `_get` / `_delete` set per
class. `{class}_create` takes **every** non-collection property as a
parameter — `min_count` only decides whether the description marks it `*`;
`perspective_id` is the sole entry in the schema's `required` list.

The tool count in that mode is linear in (classes × actions) and changes at runtime as neighbourhoods are joined, which is why it is not the default: statically declared integrations (plugin manifests, agent tool configs) cannot follow it.

### Link Mapping

When you set `message.body = "Hello"` via a subject class:

```
Link: (<message-instance-uri>) --message://body--> (literal:string:Hello)
```

When you add to a collection `message.reactions.add(uri)`:

```
Link: (<message-instance-uri>) --message://reactions--> (<reaction-uri>)
```

The static tools write the same links: `instance_update` for the scalar case, `instance_add_to_collection` / `instance_remove_from_collection` for collection membership (removal drops only the membership link; the item itself is untouched).

### SDNA Storage in Perspectives

SHACL definitions are decomposed into RDF links in the perspective. Key link patterns:

```
(message://Message) --http://www.w3.org/1999/02/22-rdf-syntax-ns#type--> (ad4m://SubjectClass)
(message://Message) --ad4m://shape--> (message://MessageShape)
(message://MessageShape) --http://www.w3.org/ns/shacl#targetClass--> (message://Message)
(message://MessageShape) --http://www.w3.org/ns/shacl#property--> (message://Message.body)
```

The first two links are the name index: the class name is the IRI's local name (`Message`). Query available models with `describe_perspective` (the fully-resolved schema of every class in one call — see Key Operations above), or retrieve the raw links with `http://www.w3.org/1999/02/22-rdf-syntax-ns#type` `ad4m://SubjectClass`.

## Built-in Services

- **AI Service** — LLM prompts, embeddings and transcription through the model servers registered as endpoints (Ollama, llama-server, vLLM, speaches, remote APIs)
- **Prolog Engine** — logic queries over perspectives (legacy, being replaced)
- **SPARQL (Oxigraph)** — per-perspective RDF store for indexed queries
