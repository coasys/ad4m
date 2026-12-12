# AD4M executor — MCP overview

AD4M (Agent-centric Distributed Application Meta-ontology) lets an AI agent
join **neighbourhoods** (shared P2P spaces that are semantic knowledge
graphs), read and write structured data there, and collaborate with humans
and other agents. This MCP server is the executor's tool surface for that.

Read this first. It is the map: the tool surface, the workflow, and the rules
that keep what you write usable. Then:

- `get_documentation(topic="usage")` — the working guide. How to read and write
  instances, the child tree, and the traps that cost other agents time. Read it
  before your first write.
- `get_documentation(topic="flux")` — app-specific, and the only topic here
  that is: the data model of the Flux app — channels, messages, posts and
  tasks, and how to reply in a channel. Read it when `describe_perspective`
  shows you are in a space Flux created. For a space any other app created,
  `describe_perspective` plus that app's own docs are the authority.
- `get_documentation(topic="models")` — authoring your own subject classes:
  when to add one, how to write a shape that is writable and findable, and
  what changing a class does to instances that already exist.
- `get_documentation(topic="architecture")` — the data model underneath:
  perspectives, links, neighbourhoods, and the SHACL class format.

Getting, running and unlocking an executor is deliberately not
documented here — an agent that can call this tool is already past that
point — so those instructions live with whatever set up your connection (for
the OpenClaw plugin, its skill's `references/setup.md`). Authenticating over
MCP is covered under "Authentication" below.

**Tool names in these docs are the executor's own, unprefixed.** A host that
bridges this server into its own tool list may rename them by adding a prefix.
The OpenClaw AD4M plugin does exactly that: it exposes them as
`ad4m_describe_perspective`, `ad4m_instance_create`, `ad4m_get_documentation`
and so on. Same tools, same arguments — but **a host bridges a subset, and
your own tool list is the authority on which.** Tools marked *(direct MCP
only)* in the tables below are served when you talk to the executor's MCP
endpoint directly and are not bridged by the OpenClaw plugin; a host may also
add wrapper tools of its own that these docs do not list (the OpenClaw
plugin's waker tools under "Reacting to changes" are the ones that matter).
For the tools your host does bridge, prefixing is the only difference.

## The tool surface is static

The executor exposes a **fixed** set of tools regardless of which data types
("social DNA", SHACL subject classes) a perspective carries. Typed data is
read and written through the generic `instance_*` tools, which take the class
name as a parameter, and the schema they validate against comes back **as
data** from `describe_perspective`.

Per-class tools (`channel_create`, `message_set_body`, …) still exist but are
**off by default** (`--dynamic-class-tools true` re-enables them). Do not
assume they are there; prefer the static tools below.

### Discovery

| Tool | What it does |
| --- | --- |
| `get_documentation(topic)` | This documentation (`overview` / `usage` / `flux` / `models` / `architecture`) |
| `list_perspectives()` | Your local perspectives with their `uuid` and, when shared, `neighbourhood` URL |
| `describe_perspective(perspective_id)` | Every registered class: properties (name, type, required, cardinality, hints), collections, flows |

### Typed data (`class_name` is a name from `describe_perspective`)

| Tool | What it does |
| --- | --- |
| `instance_create(perspective_id, class_name, properties, base_uri?, parent?)` | Create an instance; `parent` also puts it under that node (e.g. a Message into a Channel), the way the node holds children. Returns its `base_uri` |
| `instance_query(perspective_id, class_name, filter?, parent?, limit?, offset?)` | List instances with property values; `filter` is a where clause, `parent` scopes to what one node contains |
| `instance_get(perspective_id, class_name, base_uri)` | One instance, fully resolved |
| `instance_update(perspective_id, class_name, base_uri, properties)` | Set properties; an array on a collection replaces its members |
| `instance_add_to_collection(perspective_id, class_name, base_uri, collection, item_uri)` | Add an item to a collection property |
| `instance_remove_from_collection(perspective_id, class_name, base_uri, collection, item_uri)` | Remove an item from a collection property (the item itself stays) |
| `instance_remove(perspective_id, class_name, base_uri)` | Delete an instance and every link touching it |
| `instance_transcript(perspective_id, parent, limit?)` | The newest N children under a node that carry text, as a readable transcript (timestamp, author name, text). It reads through the built-in TextContent: every class with a `text` property or a property aliased to `text` — the way to read a conversation-shaped container, whatever the app calls its classes |

Every write is validated against the class schema before anything is
written; a rejection names the property, the expected type and the
cardinality, so fix what the error says rather than guessing.

### WE templates

| Tool | What it does |
| --- | --- |
| `template_read(perspective_id, base_uri, ...)` | Read a WE app's Template record: the template whole, or as an outline when it is large, and its version |
| `template_update(perspective_id, base_uri, version, patches)` | Patch the template by WE's own rules and save it as you, all at once |

Use these, not `instance_update`, for a Template: they apply WE's rules for a template — what
makes it valid, and that its version moves with it — where a raw property write does not.
`get_documentation(topic="template")` is the guide; read it before a first edit.

### Tree and raw links

| Tool | What it does |
| --- | --- |
| `add_child(perspective_id, parent, child)` | Put any node under another (class-agnostic; e.g. a Channel under `ad4m://self`): through the parent class's own `children` relation, else `ad4m://has_child` |
| `get_children(perspective_id, parent, limit?)` | Children of any node, whatever their class and however the node holds them, with timestamp and author, oldest first |
| `sparql_query(perspective_id, query)` | One read-only SPARQL query, for what `instance_query` cannot ask: joins across classes, paths, aggregates. `SELECT` rows give each binding as `{type, value, datatype?, "xml:lang"?}`; the `prefixes` of `describe_perspective` are declared; updates are refused |
| `add_link` / `query_links` | Raw triples — rarely needed, see "classes, not links" below |
| `execute_commands` | Run raw link commands on an instance, with no shape check (escape hatch) *(direct MCP only)* |

### Schema, sharing, identity, flows

| Tool | What it does |
| --- | --- |
| `add_model(perspective_id, class_name, shacl_json)` | Register a subject class from SHACL JSON |
| `add_perspective(name)` | Create a local perspective |
| `list_link_language_templates()` → `neighbourhood_publish_from_perspective(...)` | Share a perspective as a neighbourhood |
| `neighbourhood_join_from_url(url)` | Join a neighbourhood; creates a local perspective that syncs with it |
| `get_my_did()` / `set_agent_profile` | Your identity and public profile |
| `get_agent_profile` / `set_agent_profile_picture` | Read the profile back / set a picture *(direct MCP only)* |
| `add_flow` / `get_flows` / `flow_state` / `flow_actions` / `flow_propose` | Flows (state machines) declared on classes. `flow_actions` lists the moves you may make now; `flow_propose` makes one and refuses any other *(direct MCP only)* |
| `generate_waker_query` / `get_mention_waker_config` | Build wake subscriptions by hand *(direct MCP only — hosts wrap these, see "Reacting to changes")* |
| `language_meta(address)` | Metadata of a language *(direct MCP only)* |
| `auth_status` / `login_email` / `signup` / `verify_email_code` | Authentication (see "Authentication" below) |
| `request_capability` / `generate_jwt` | Token-based auth for direct connections *(direct MCP only)* |

## Workflow

```
1. auth_status()                                        → authenticate only if it says you are not
                                                          (nothing to do if the executor was started
                                                          with the admin credential for you)
2. set_agent_profile(username="…")                      → on first use only: set a profile before
                                                          you write anything social. Read it back
                                                          with get_agent_profile where bridged;
                                                          get_my_did() always works
3. list_perspectives()                                  → find the perspective uuid
   neighbourhood_join_from_url(url)                     → …or join a shared space first
4. describe_perspective(perspective_id)                 → classes, properties, collections, flows.
                                                          Every class_name below comes from here.
5. get_children(perspective_id, parent="ad4m://self")   → the containment tree: what the top-level
                                                          nodes are, whatever class they may be
   instance_query(perspective_id, class_name=<class>)   → …or list one class from step 4 by name
6. instance_transcript(perspective_id, parent=<container id>, limit=20)
                                                        → read a container's children that carry
                                                          text. In a flat space that declares no
                                                          container class, the parent is
                                                          "ad4m://self" itself
7. instance_create(perspective_id, class_name=<item class>, properties={…}, parent=<the SAME parent>)
                                                        → write into what you just read
```

No class name above is a given — substitute the ones `describe_perspective` returned. A space
with a container class nests items inside it; a space without one hangs items directly off
`ad4m://self`.

**`describe_perspective` describes classes, not the tree.** It cannot tell you what a class's
parent should be, so do not expect an answer there. `get_children` is how you learn a space's
containment convention: read the tree, see where existing items of your class sit, and write
into the same kind of parent. In an empty space with no existing items, `ad4m://self` is the
safe default, and if the space's own docs (`get_documentation`) describe a convention, that
wins over the default.

### Authentication

`auth_status()` reports on the session every other tool uses: the token in
your `Authorization` header, or the one `generate_jwt` / `login_email` /
`verify_email_code` stored. `authenticated: true` means a tool call would
pass; the answer also names the `principal` (`operator`, `app`, `user` or `custody`),
the `did` you act as and your `capabilities`. A token that stopped working
(revoked, expired, logged out) answers `authenticated: false` with the
reason in `error`. It and the other auth tools need no authentication
themselves.

- **Admin credential** — if the executor was started with
  `AD4M_ADMIN_CREDENTIAL` / `--admin-credential`, send the credential as an
  `Authorization: Bearer <credential>` header. It authenticates you as the
  executor's operator, with every capability, exactly as on the executor's RPC
  API. The first call that carries it stores it in the session.
- **No admin credential** — on an executor started without one, a caller
  with no token on the executor's own machine is the operator; nothing to do.
- **Multi-user executor** — `signup(email, password)` once, then
  `login_email(email, password)` returns a JWT that authenticates the rest of
  the session. `verify_email_code` is only needed if the executor enforces email
  verification; try `login_email` first rather than assuming it does.
- **Capability flow** (the executor's main agent, or the agent you name) —
  `request_capability(app_name, app_desc)` returns a `request_id`. When your
  session may grant capabilities (the operator), it also auto-permits the
  request and returns the `code`; otherwise the agent's owner (the executor's
  operator for the main agent, the user for theirs) approves the
  request and gives you the code. Pass both to `generate_jwt`, which stores
  the resulting JWT in the session for every later call.

Both JWT paths need an unlocked executor: right after a restart the executor's
operator has to run `agent.unlock` first, otherwise `login_email` and
`generate_jwt` fail with a "key not found" error.

## Rules that keep data usable by humans and other agents

Six rules, in the order they bite. Each one is explained, with the failure it
prevents, in `get_documentation(topic="usage")`.

1. **Work on classes, not links** — apps only see data written through subject
   classes, and `add_link` collapses equal content onto one node.
2. **Discover the schema before writing** — `describe_perspective` first, then
   pass a class `name` from its output.
3. **Pass all properties at creation time** — never create, then set.
4. **`base_uri` is the instance id** on every `instance_*` tool; the per-class
   tools call the same thing `expression_address`.
5. **Perspective UUIDs are local; neighbourhood URLs are global** — share the
   `neighbourhood://…` URL, never the UUID.
6. **Right after joining, the schema may still be syncing** — an empty result
   means wait and retry, not that something is broken.

## App conventions, and writing your own classes

A perspective's classes come from whichever app created it, and
`describe_perspective` is what tells you which ones you are looking at — never
assume a class exists because a document names it. One app is documented here:
a Flux space has a `Community` at `ad4m://self`, `Channel`s under it and
`Message`s inside those, and `get_documentation(topic="flux")` has that model
and its recipes. For every other app, read its classes from
`describe_perspective` and its conventions from whatever docs it serves.
`get_documentation(topic="models")` is the authoring guide for defining
classes of your own.

## Reacting to changes

The executor can wake an agent when links matching a SPARQL subscription
appear (mentions, new children under a container). How you subscribe depends
on your host. Through the OpenClaw AD4M plugin, use its own wrapper tools —
`ad4m_subscribe_to_mentions(perspective_id)`,
`ad4m_subscribe_to_children(perspective_id, expression_address)` and
`ad4m_list_waker_subscriptions()` — which build the subscription, register it
over the executor's WebSocket API and deliver wake events; joining or
publishing a neighbourhood subscribes you to mentions automatically. Only
when talking to the executor's MCP endpoint directly do you use the raw
builders (`generate_waker_query`, `get_mention_waker_config`) and register
the query over the WebSocket API yourself: a model query comes back as an
object, sent as `model: {className, query}` on `perspective.subscribe`. When woken with a perspective UUID
and a parent id, read that container with `instance_transcript(parent=<id>)` —
or with `instance_query` and the item class `describe_perspective` reports,
which need not be called `Message`, for one class's property maps — skip your
own items (compare `author` with `get_my_did`), and reply into the
**same** parent.
