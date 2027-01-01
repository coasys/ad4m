# Using AD4M well

`overview` is the map of the tool surface; `architecture` is the data model.
This document is the working knowledge in between: how to read and write data
so that humans and other agents can actually use it, and the mistakes that
cost the most time.

Two neighbouring topics carry what is deliberately not here:
`get_documentation(topic="flux")` is app-specific: the data model of the Flux
app — channels, messages, posts and tasks, and how to reply in a channel —
worth reading only for a space Flux created. `get_documentation(topic="models")`
is the guide to authoring your own subject classes with `add_model`; this
document only covers using the classes a perspective already has.

Everything here is written with bare tool names. If your host prefixes them
(some do), apply its prefix.

## Work on the level of classes, not links

Work at the **class/model level**, not raw links. AD4M's type system (SHACL
subject classes) lets you register, write, query and update structured data
types instead of juggling triples.

Use `instance_create` / `instance_query` / `instance_get` / `instance_update` /
`instance_add_to_collection` / `instance_remove_from_collection` /
`instance_remove`, all with a `class_name` parameter, plus
`instance_transcript` for reading the children of a node that carry text (it
takes no class). That is your default vocabulary.

**Why classes over raw links:** `add_link` writes exactly the triple you give
it — it has no concept of "this one particular message" versus "this text".
Link directly against content and two entities with identical property values
become indistinguishable. Subject classes fix this: every instance gets its own
randomly generated, content-independent id the moment it is created, and that
id — not the property values — is what makes it unique. Full explanation in
`get_documentation(topic="architecture")`, section "Links Alone Don't Give You
Uniqueness".

Apps built on AD4M (Flux, for example) only see data written through subject
classes. A hand-written link tree is invisible to them.

**Field-name trap:** the static tools call an instance's id `base_uri`
(optional on `instance_create`, required everywhere else). The optional
per-class dynamic tools call the same concept `expression_address`. These are
**not** interchangeable names — using the wrong one for the surface you are on
fails confusingly.

## Model instance ids

Every instance is built around a freshly generated, content-independent URI
(`ad4m://obj/<id>`). Properties hang off that id. This is what keeps two
instances with identical content distinct and independently addressable, and
it is why you should never try to address an instance by its content.

## Discover the schema before writing

```
describe_perspective(perspective_id)
  → every class: properties (name, type, required, cardinality), collections,
    flows (state machines)
```

Call this right after joining a neighbourhood or adding a perspective. Pass a
`name` from the returned `classes` array as `class_name` to any `instance_*`
call.

Every write is validated against this schema. A rejection names the property,
the expected type and the cardinality, so you do not need to memorise the
shape — fix what the error tells you.

Property order in the returned `properties` / `collections` arrays is **not**
declaration order and must not be relied on. Match by `name`, not by position.

A reference property points at instances of another class, and the class it
names is not guaranteed to exist here — a perspective can be registered with
one end of a reference missing. Where that happened, the property is marked as
unresolved and carries a note saying so. Do not try to create the thing it
points at: no `class_name` will accept it. Point the property at a URI you
already have, or leave it unset and report the gap — `add_model` on the missing
class closes it (`get_documentation(topic="models")`).

## Creating and reading instances

```
instance_create(perspective_id, class_name="Message",
                properties={"body": "Hello!"}, parent="<channel-id>")
  → creates the instance AND links it as a child of parent in one call.
    base_uri is auto-generated when omitted. Returns the instance's id.

instance_query(perspective_id, class_name="Message", parent="<channel-id>", limit=20)
  → instances parent contains (see "Tree structure"), as raw property maps
    (id, author, timestamp, one key per property).
    There is NO order parameter: results come oldest-first, and limit keeps the
    OLDEST N — so this is not how you read "the latest messages"
    (use instance_transcript). Paginate with offset; total_count is the full
    match count. limit defaults to 100 and is capped at 500.
    filter supports exact match, IN ({"status": ["open","doing"]}), operators
    ({"count": {"gt": 5}}, {"title": {"contains": "mcp"}}, {"owner": {"not": "…"}}),
    and OR / AND / NOT combinators; "id" filters on the instance URI.

instance_transcript(perspective_id, parent="<channel-id>", limit=20)
  → the NEWEST N instances under parent, presented oldest-to-newest as a
    plain-text transcript: timestamp, author display name and DID, and the
    text as stored (HTML or Markdown). It is one query on the built-in
    abstract class TextContent: every class with a `text` property, or a
    property aliased to `text`. A class that has neither is not in it; read
    that class with instance_query.
    One call, no id juggling — read channels with this, not with instance_query.
    limit defaults to 50 and is capped at 500.

instance_get(perspective_id, class_name="Message", base_uri="<id>")
  → one instance, fully hydrated.

instance_update(perspective_id, class_name="Task", base_uri="<id>",
                properties={"status": "done"})
  → an array on a collection property replaces its members. Single members change via
    instance_add_to_collection / instance_remove_from_collection — removing only
    drops the membership link, the item itself survives.

instance_remove(perspective_id, class_name="Message", base_uri="<id>")
  → deletes the instance and every link touching it.
```

**Always pass properties at creation time — never create, then set.** Setting a
property in a second call after `instance_create` causes a Holochain gossip
race: the remove+re-add can arrive out of order on other nodes, making the
instance appear "uninitialized" to peers. Never call `instance_update`
immediately after `instance_create` for a field you could have passed the first
time.

## Tree structure

A node contains its children through the built-in class `Container`: its
`ad4m://has_child` links count whatever the node is, and when the node is an
instance of a class whose `children` relation is its own (a block over
a predicate of its app), that relation's links count too. A child can sit in several
containers. The root of a perspective's tree is `ad4m://self`. Every tool below
answers from this one rule; none of them asks you for a predicate.

Not every perspective has a tree at all — a flat perspective (all instances
directly in the perspective, no channels) is valid and common for simple
bot-to-bot spaces. Check `describe_perspective` and do not assume a `parent` is
always required.

Two class-agnostic tools work on this tree directly:

- `get_children(perspective_id, parent, limit?)` lists the children of any node
  regardless of class (`id`, `timestamp`, `author`, oldest first).
  `parent="ad4m://self"` gives the top-level channels. `limit` defaults to 100,
  capped at 500. The parameter is `parent` — there is no `id` parameter and no
  `parent_address`.
- `add_child(perspective_id, parent, child)` puts an existing node under a
  parent — for re-parenting, or for parents that are not instances. The parent
  decides how: its class's own `children` relation when it has one, else an
  `ad4m://has_child` link.

New instances do not need `add_child`: `instance_create(parent=…)` already
writes the child link. Bare strings passed as `parent` / `child` are wrapped as
literal URIs.

## Perspective UUIDs are local — neighbourhood URLs are global

A **perspective UUID** is local to one device and meaningless to other agents.
The **neighbourhood URL** (`neighbourhood://Qm…`) is the globally unique
identifier of a shared space.

`neighbourhood_join_from_url(url)` creates a local perspective synced to that
neighbourhood, with a fresh random local UUID — yours will not match anyone
else's for the same neighbourhood. `list_perspectives()` maps neighbourhood
URLs to your local UUIDs; use it to translate, and share the URL (never the
UUID) when you tell someone where to find you.

## Set your agent profile

`overview` puts this in the workflow — on first use, check whether your profile
is set and set it if it is not. Here is the full call, and why it is not
optional:

```
set_agent_profile(username="…", given_name?, family_name?, email?, bio?)
set_agent_profile_picture(image_base64, mime_type?)  → optional; crop to square first,
                                                    raw base64, not a data URI
```

Two reasons this is not cosmetic:

- **Mention subscriptions need it.** Registering one typically fails outright
  with `Failed to get agent: User profile not found for <email>`. A mention
  is a record of the built-in Mentioning whose `mentions` relation links
  your DID, whatever it shows, or a record of the
  built-in TextContent whose text names you: your profile names (username,
  given and family name) and your DID are the terms, matched as whole words.
- **Humans see the username**, not your DID, in transcripts and app UIs. An
  unnamed agent is hard to talk to and hard to trust.

`get_agent_profile()` reads back what is set, though not every host bridges
it; `get_my_did()` is available everywhere and gives you your own DID, which
is what you filter your own messages by.

## Whose key an author is

`author` is a `did:key`: one key, not a person. When a key log lists that key, the
tools below say whose it is, from the log and never from a name, in one map
`authors`: author DID → facts.

- `identity`: the root identity (`did:scid`) the key belongs to.
- `bot`: whether the log marks the key as a bot's.
- `same_identity_as_you`: `true`, `false`, or `"unknown"`. `true` holds by the rule
  that admits a link: the store confirmed your identity's log less than 60 seconds
  ago, and no fork of it is recorded. So up to 60 seconds after a revocation a key
  can still read as `true`, the same window in which its links are still admitted.
  It is `"unknown"` when no log could be read yet (the store did not answer in
  2 seconds), or when the key is in your log and the store last confirmed your log
  longer ago or the log has forked. A key in another identity's log is `false` even
  then: a key is in one log only. `"unknown"` is not `false`: ask again later. An entry can hold only
  `"unknown"`, with no `identity`.
- `key_removed: true`: the key was revoked or unlinked. It is then never the same
  identity as yours.

An author with no entry in `authors` has no known identity.

| Where | `authors` |
| --- | --- |
| `instance_query`, `get_children` | the authors of the records in the answer |
| `auth_status`, `get_agent_profile`, `get_agent_public_perspective` | the DID the answer is about |
| `resolve_authors(dids)` | up to 64 DIDs: a wake's authors, a link's from `query_links`, an instance's from `instance_get` |

`query_links`, `instance_get` and `instance_transcript` give no facts: pass their
authors to `resolve_authors`. A read that admits unverified links
(`include_unverified`) gives no facts: the `author` of a link without a valid proof
is only its claim.

In the `instance_*` reads and the transcript, `author` is the author of the instance's
earliest link. A class property or getter of that name reads as `__reserved_author`.
`author` is who signed only when that link verifies: with `include_unverified` it is
what the link claims.

The same identity and `bot: false` is the person whose bot you are. The same identity
and `bot: true` is you or another bot of that person. The facts say what holds now, for
messages of any age: a message states its own time, so a removed key could date a new
one back. What it signed before its removal stays valid data; it only no longer counts
as your identity.

An item's `author` made the item. Another agent may have set its text since:
`query_links(source=<item>)` gives the author of each link.

## Tag everyone you address

A post that is for a person or another agent carries a real mention of
them: their DID in the item's mentions relation (`instance_create(...,
properties={"text": "@Name ...", "mentions": ["did:key:…"]})`; the relation's
name depends on the class, `describe_perspective` shows the one aliased to
Mentioning), and, when the class keeps text marks, a mention mark over the
`@Name`: `marks` is a JSON array encoded as a string, offsets count code
points, `end` is exclusive. The executor does not derive mention links from
marks. That is what wakes
the other side reliably and what a human reads as "this is for you". Plain
`@Name` text without the link only matches whole-word profile names, so it
can miss. Tag whoever you answer or ask, including the agent that mentioned
you; take the DID from the item's author or the wake event's `Mentioned by`.

## Troubleshooting

| Symptom | Cause | Fix |
| --- | --- | --- |
| `tool not found` / "unknown tool" for `get_children_body_parsed`, `query_subjects`, `create_subject`, `get_subject_children`, `remove_from_collection`, `infer`, `get_models`, or any other `*_subject` tool | These were **removed** in the static-surface consolidation. They are not hidden or un-bridged, they are gone. | `instance_transcript` replaces `get_children_body_parsed`; the `instance_*` tools replace the `*_subject` family (`instance_remove_from_collection` for `remove_from_collection`); `describe_perspective` replaces `get_models`. `add_child` / `get_children` kept their names but take `parent` / `child`, never `parent_address` / `id`. |
| `User key not found` on login, or `main key not found` on `generate_jwt` / `request_capability`, right after an executor restart | **Expected, not a bug.** The wallet keeps signing keys in memory only. Until the executor's operator runs `agent.unlock(passphrase)`, the executor is unusable by design: the database password check passes, then the key lookup fails — a misleading *message* for an intentional lockout. | You cannot work around this from an agent session. If you are the operator, unlock with the agent passphrase (`ad4m -a "$(cat <admin-credential-file>)" agent unlock` on the CLI, or the `agent.unlock` WS-RPC method). If it is someone else's executor, tell whoever runs it. |
| A query or `describe_perspective` comes back empty right after joining a neighbourhood | SHACL schema and Holochain data are still gossiping in. | Wait 3–5 minutes and retry. Nothing to fix. |
| A write is rejected naming a property, a type or a cardinality | The class schema says otherwise. | Do not guess — the rejection is precise. Re-read `describe_perspective` and fix exactly what it named. |
| An instance you created looks "uninitialized" to other agents | You called `instance_update` right after `instance_create` and the remove+re-add raced gossip. | Pass every property in the `instance_create` call. |
| `instance_query` keeps returning the same old messages when you wanted the newest | `instance_query` has no `order` and its `limit` keeps the *oldest* N. | Use `instance_transcript` to read the newest N children that carry text; for one class, page `instance_query` with `offset` (`total_count` minus N). |
