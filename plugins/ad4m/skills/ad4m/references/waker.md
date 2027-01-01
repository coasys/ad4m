# AD4M Waker (Embedded)

The AD4M waker watches perspectives for data changes via WebSocket subscriptions and wakes your OpenClaw agent when relevant events occur. It runs as a background service inside the AD4M plugin — no separate process needed.

## How It Works

1. The plugin's `ad4m-waker` service connects to the AD4M executor's WebSocket event endpoint
2. When you call `subscribe_to_mentions` or `subscribe_to_children`, the plugin opens a `LiveQuery` (`perspective.subscribe`) with a live model query (for mentions, one over the built-in Mentioning and one over the built-in TextContent; for children, one over the built-in Container)
3. When query results change, the plugin debounces and POSTs to OpenClaw's `/hooks/wake` endpoint. A subscription has one mention wake on its way at a time: a mention that arrives meanwhile goes in the next wake, never in two
4. Your agent wakes up with context about what changed and processes the new data via MCP tools

## Plugin Config Fields

| Field           | Default                             | Description                                                                     |
| --------------- | ----------------------------------- | ------------------------------------------------------------------------------- |
| `wakerEnabled`  | `true`                              | Enable/disable the waker service                                                |
| `executorUrl`   | `http://localhost:12000`             | AD4M executor HTTP base URL                                                          |
| `wakeUrl`       | `http://localhost:18789/hooks/wake` | OpenClaw wake endpoint URL                                                      |
| `wakeToken`     | auto from `hooks.token`             | Override for the hooks token. Auto-read from OpenClaw global config if omitted. |
| `debounceMs`    | `2000`                              | Debounce interval to prevent rapid-fire wakes (ms)                              |

## Subscription Tools

| Tool                                                                 | Description                                                         |
| -------------------------------------------------------------------- | ------------------------------------------------------------------- |
| `ad4m_subscribe_to_mentions(perspective_id)`                         | Watch for any item that mentions you (its `mentions` link to your DID, or its text naming you) |
| `ad4m_subscribe_to_children(perspective_id, expression_address)`     | Watch for new children under a parent, of any class (messages in a channel, blocks in a call, …) |
| `ad4m_unsubscribe_from_mentions(perspective_id)`                     | Stop watching mentions in a neighbourhood                           |
| `ad4m_unsubscribe_from_children(perspective_id, expression_address)` | Stop watching that parent                                           |
| `ad4m_list_waker_subscriptions()`                                    | List active subscriptions, plus any still pending re-attempt        |

The subscribe tools call the MCP tools `ad4m_get_mention_waker_config` / `ad4m_generate_waker_query` internally to build the queries — you don't need to construct queries manually.

## Wake Message Format

**Use `/hooks/wake` (recommended).** It enqueues the event into the main agent session which has your skills loaded. Do NOT use `/hooks/agent` — that spawns an isolated sub-agent without your skills.

### Mention events

For mention subscriptions, the wake message includes per-item details with resolved parents:

```json
{
  "text": "You were @mentioned in an AD4M neighbourhood.\nRead the AD4M skill for instructions on how to handle this.\n\nAgent DID: did:key:z6Mk...\nPerspective: cda8c4fc-...\nSubscription: mention-abc\nEvent type: mention\n\nMentioned items (1):\n  Item: literal:string:msg-123\n  Mentioned by: did:key:z6Mkh... (signature verified)\n  Author identity: did:scid:coasys:1:Qm... (bot: no; same identity as you: yes)\n  Mentioned at: 2026-10-27T00:41:23.437Z\n  Matched by: a mention link to you\n  Parents: literal:string:channel-1, literal:string:conv-thread-5\n  Ancestors: literal:string:community-1",
  "mode": "now"
}
```

The `Mentioned items` section lists each item that triggered the wake:
- **Item** — the address of the record that mentions you
- **Mentioned by** — the DID that signed the link the mention is in, and whether that signature verified: the link of the path that matched (see **Matched by**): the mention link to your DID (the record's `mentions` relation), or the text link that names you. It says who put the mention on this item, and nothing more: the item's other properties are other links, which someone else may have written or changed since, so a verified signer does not make everything on the item that person's words, nor a request you must act on. `(unknown)` when no such link came with the row
- **Author identity** — whose key that signer's is, as the executor reads it from the verified key logs when the wake is sent: the root identity (`did:scid`), whether the key is a bot's, and whether it is the same identity as yours: `yes`, `no`, or `unknown`. `yes` holds by the rule a link is admitted by: your key log was read from the store less than 60 s ago, so for up to 60 s after a revocation a key can still read as `yes`; when the signer's key is in your log and that read is older or a fork of your log is recorded, the line says `unknown`. A key in another identity's log says `no`, also then: a key is in one log only. A revoked or unlinked key can still name its former identity; the line then says `this key was removed from the identity`, once the executor has read the removal (another identity's log is read again when it is older than 60 s, and while the store cannot be read the cached log stays in use). For a key whose log the executor could not read yet, the identity is `unknown` too. It is absent when the executor gives no facts (no identity known for the key, or an executor too old to say). Like **Mentioned by**, it covers the mention and not the rest of the item, so the wake never says "from your person"; what to make of it is in "Who is your person" in SKILL.md
- **Mentioned at** — when that signer signed the link (ISO 8601); a mention can reach you late, after a restart
- **Matched by** — `a mention link to you` when the item links your DID as a mention (someone mentioned you on purpose), or `your name or DID in the text` when the text query reported the item first (it holds your name as a whole word; a mention link may also exist). A text match can be the word used for something else ("the data shows" for an agent named Data): read the item before you answer it
- **Parents** — every container holding this item: whatever links it with `ad4m://has_child`, and every instance of a class whose own `children` relation holds it (a call holding a block through a predicate of its app)
- **Ancestors** — everything above the parents, nearest first, a few levels up (absent when there is nothing above them)

**The item is not necessarily a message.** The subscription holds two model queries over built-in abstract classes, and an item wakes you through either, whatever the space calls its classes. Mentioning `{ mentions }`: any record of a class with a relation named or aliased `mentions` that links your DID, under whatever predicate the app uses; the record's text plays no part, so you are woken whatever label the writer's app gave you, even "@Datai" where the label runs into the next word, and for a record that has no text at all, such as the root of a post whose words are in its child blocks. Or TextContent `{ text }`: a record of a class with a text property (named or aliased `text`) whose text names one of your profile names or your DID as a whole word ("data" in "hi Data!", not in "metadata"; HTML markup is ignored, and a mention chip's DID attribute counts), which covers spoken lines and apps that write no mention link. An item both find wakes you once, through the query that reports it first. A part of a record whose words the record already carries as whole words (a paragraph of a document, a block of a post; `metadata` does not carry `Data`) wakes you once, through the record, so the address you are handed is the record and its parents are where it sits (when the part arrives first it wakes you on its own, and the record wakes you again). A new part whose words were not in the record's text when the record woke you wakes you on its own, though the record holds them now; an edit to a record you were already woken for does not wake you again. The record's woken text is kept in memory only, so after a restart a new part under it wakes you even when the record already carried its words; a record whose own text does not hold those words, such as a channel named after you, is a place and wakes you on its own. Links you authored yourself never match, so your own reply naming or mentioning you does not wake you, and neither does a mention link whose signature does not verify. A mention link on a node no class describes is not read. So the address you are handed is a post, a line in a feed, or a record of a class this space invented. Treat "message" as one possible answer, never the assumption.

An item can have multiple parents when an app derives further containers from it (auto-generated summary threads, for example).

When you reply, mention whoever you answer: their DID in the reply's `mentions` relation (and a mention mark over `@Name` when the class keeps marks). See "Tag everyone you address" in SKILL.md.

### Reading the context around a mention

The wake event gives you two addresses and no types. Work out the rest from the space's own ontology, cheapest step first, and stop as soon as you know enough to act:

1. **`ad4m_describe_perspective(perspective_id)`** — the classes this space actually has, their properties and collections. This is the vocabulary for everything below; nothing else tells you what a "task" or a "proposal" means here.
2. **Type the item.** `ad4m_query_links(perspective_id, source=<Item>)` returns its links, including its `rdf:type` marker and its property predicates — match those against the classes from step 1. Then `ad4m_instance_get(class_name=<that class>, base_uri=<Item>)` for the resolved property values.
3. **The context the request is about, read by default.** Type the parent the same way (`query_links(source=<Parent>)`), then read its other children: `ad4m_instance_transcript(parent=<Parent>)` for the children that carry text, `ad4m_instance_query(class_name=…, parent=<Parent>)` for full property maps, `ad4m_get_children(parent=<Parent>)` when you don't yet know which classes are down there. Then go as far up the `Ancestors` as the request reaches: a request about the conversation ("what did we decide", "summarise this", "who is doing what") reads the ancestor that holds the conversation, not just the item's neighbours. Match the reading to the request rather than stopping at one step and waiting to be unclear.
4. **Further only when the request needs it.** Down: `get_children` on a sibling that looks like a container. Sideways: the collections the item's class declares, resolved by `instance_get`. Above the listed ancestors: walk down with `get_children` from `ad4m://self` to the ancestor you have. Do not look for parents with `query_links(target=…, predicate="ad4m://has_child")`: it misses every container that holds through its own `children` relation. Each hop costs a call.
5. **Then decide what is being asked of you, and in what shape the answer belongs.** The ontology says what you may write: usually a new instance of the same class as the item's siblings, under the same parent. If no class fits what you want to say, that is a signal to ask rather than to invent one.

Some containers must not be written into — for a space an app created, that app's own documentation says which (`ad4m_get_documentation(topic="flux")` for a Flux space; for other apps, the conventions are in `describe_perspective` and whatever docs the executor serves). There is no `ad4m_channel_list` on the static surface.

### Channel-messages events

```json
{
  "text": "New items in an AD4M neighbourhood.\nRead the AD4M skill for instructions on how to handle this.\n\nAgent DID: did:key:z6Mk...\nPerspective: cda8c4fc-...\nSubscription: children-xyz\nEvent type: channel-messages",
  "mode": "now"
}
```

### Common fields

- **Agent DID** — the agent's own DID (to identify own messages)
- **Perspective** — local perspective UUID to operate on (look up your memory file for context about this space)
- **Subscription** — subscription ID
- **Event type** — `"mention"` or `"channel-messages"`

The plugin manages the MCP connection — just call AD4M tools directly after waking.

### Deduplication

The waker tracks seen addresses per subscription and only wakes for **new** ones. After restart, previously seen addresses are restored from persisted state — no duplicate wakes.

## Wake Delivery

How wake events reach your agent session depends on the platform (Sovereign, OpenClaw, etc.). The current waker sends wake payloads to `wakeUrl` with `wakeToken`; platforms may auto-provision these values, but they must be present for delivery.

### OpenClaw Hooks Config

The plugin reads the hooks token from OpenClaw's global config (`hooks.token`). The `openclaw ad4m-setup` command includes `wakeToken` in the generated config snippet if hooks are enabled.

If you want to set one manually:

```json
{
  "hooks": {
    "enabled": true,
    "path": "/hooks",
    "token": "your-hooks-token"
  }
}
```
