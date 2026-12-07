# bots/ — agents that act for a person under the person's grant

A bot is a managed agent (a `users` row and a wallet key) whose key its owner's key log
lists with the bot mark (`KeyLife::Bot`: the actions it may ever take, and until when). The
owner's grant (`db/bots.rs`) says where and what it may do now.

| File | What |
|---|---|
| `mod.rs` | The registry (in memory, loaded by `init` at startup, written through), `reach` (what a method does for a grant), `decide_grant` / `decide_key` / `decide_reason`, `admit` (run by `api::ws_handler::admit_guarded` before the guard), `MCP_REASON`, `BOT_MCP_TOOLS` |
| `log.rs` | The activity log: writes, joins and refusals with the reason; 10,000 per bot, 30 days, hourly sweep. Revoking keeps it |
| `service.rs` | `bot.createAgent`, `bot.setGrant`, `bot.grant`, `bot.list`, `bot.log` and their types (registered in `api/bots_ws.rs`) |
| `tests.rs` | The decision's unit tests, `bot.createAgent`, `bot.setGrant` and the HTTP refusal. The walk over every method is in `api/tests/method_matrix_tests.rs`, the MCP tools in `api/tests/method_matrix_mcp_tests.rs` |

Rules:

- **Every surface that reaches past the handler map needs its own admission and its own
  test.** The handler map and MCP's perspective helpers run `admit_guarded`; the HTTP
  extractor (`api/auth.rs`) refuses a bot outright; MCP also limits a bot to
  `BOT_MCP_TOOLS`.
- **Order of a bot's call:** revoked (`bot-revoked`), outside every grant (`bot-grant`), its
  own session (passes), paused (`bot-paused`), grant expired (`bot-expired`), action not in
  the grant (`not-in-can`), space not in the grant (`bot-grant`), then the owner's log
  (`bot-unbound`, `bot-revoked`, `bot-expired`, `not-in-can`, 503 when unreadable), then a
  write or join without `meta.reason` (400 `reason-required`). Messages start with the code.
- **How fresh the owner's log is:** a read, an event and a view take the cached log up to
  `BOT_KEY_MAX_AGE` (`bot_key`). A write or a join reads the store on each call
  (`bot_key_now`), so a revocation published there refuses the next one; when the store does
  not answer, only a read of it under `BOT_WRITE_GRACE` old counts.
- **Who changes a grant:** every caller but the operator sees only the bots of the identity
  of the agent it acts as (404 otherwise), a managed session included. `widens` is the one
  definition of a wider grant (a new space or action, a later or removed expiry, paused to
  active): it needs the operator or a user's login (`LiveGrant::is_login`), never an app's
  token (403 `login-required`). So does revoking, which is final. Narrowing and pausing
  take any such caller.
- **What acts in a space:** a `Guard::Owns { owner: Perspective }` method whose capability
  reads, subscribes, creates or updates (the perspective's UUID, or its neighbourhood URL,
  must be in the grant), and `neighbourhood.join` (its URL). Methods that change or run work on
  a perspective (`PERSPECTIVE_ADMIN`) and every other guarded method are outside.
- **A bot reads an expression only through a space:** `perspective.getLinkedExpression
  { uuid, url }` (`api/expressions_ws.rs`), a read in that perspective that answers when a
  link of it that counts (`proof.valid`) names `url` as its source or target, checked on each
  call. `expression.get`, `getMany`, `getRaw` and `interactions` name no space, so they are
  outside every grant.
- **A new method** is outside every grant unless its guard is `Owns { Perspective }`. Adding a
  method a bot should call means adding it to `reach` and to the matrix walk's lists.
- **An event is a read.** `events.watch` passes the grant (`admit_watch`), and each event of
  a perspective a bot's socket gets passes `delivery` again, as the grant and the owner's log
  are then: paused, expired, narrowed or a key scope without `read` withholds it. A withheld
  live-query update (an event that carries a connection) also ends the bot's live queries on
  that perspective on that connection, with a `subscription-ended` control event to it
  (`{subscriptionIds, perspectiveUuid, reason}`; the withheld result is never sent); other
  withheld events are only dropped. `subscription-ended` itself skips `delivery`. Revoking the bot or its key ends the stream. Any grant
  change (`bot.setGrant`, a widening or a resume too) and a key-scope expiry end the bot's
  live queries on the affected perspectives promptly through the same event, so no query work
  of the old grant or an expired key keeps running
  (`end_agent_subscriptions`; the key-expiry path is the key session re-check). The SDK's
  `LiveQuery` stops on `subscription-ended`, reports `{state: 'ended', reason}` and
  resubscribes only when its owner calls `resubscribe` — no automatic polling. Revoking the
  key in the owner's log also ends the bot's sessions
  (`identity::key_login::end_revoked_bot`, on the verdict change and on the re-check): a
  bot's token is not key-bound, so `Grants::revoke_key` does not reach it. Only the owner's
  log speaks for the bot's key: a verdict change names the identity whose log changed, and
  one from another identity whose log lists the same key ends nothing (the key may still be
  valid in the owner's). The re-check reads the key in the owner's log only.
- **A bot's links anchor in its owner's log** (`identity::signer_identity` falls back to the
  bot row's `owner`); the owners' logs are pinned at startup and on `bot.createAgent`. A
  valid link by a bot key carries the owner as `person` and the bot mark `byBot: true`
  (`CheckedLink::by_bot`, stored as the reifier's `ad4m://ontology/byBot`), so a reader can
  tell the person's own links from their bot's. In a flow's authority checks a bot never
  acts as its owner: its links count under the bot's own `did:key` only.
- **Who records:** `dispatch` and MCP's perspective helpers (`record: true`), and
  `admit_watch` (a refused `events.watch`).
  `HandlerMap::admit` (a check without the call, as MCP's pre-check) records nothing, nor does
  MCP's refusal of a tool outside `BOT_MCP_TOOLS`. An allowed read or own-session call gets no
  entry. A refusal by the bot check is logged at once; an admitted write or join gets one entry
  (`log::Pending`): the attempt writes `started` before the call runs — a call that cannot
  write its attempt is refused `503 log-unavailable` and never runs — and the same row
  settles with the answer: `allowed`, `failed:<status>` when the method's guard or handler
  answered an error, or `interrupted` when the dispatch was dropped or unwound before it
  answered (`Pending`'s `Drop`; indeterminate — part of the work may have applied, not
  rolled back). Every entry names its space by the neighbourhood URL when the perspective
  has one (`as_logged`), the name a join of it is logged under; a perspective's UUID only
  for one without a neighbourhood.
- **Who enforces what.** The grant (spaces, `can`, expiry, pause, revocation) is the hosting
  executor's: it is not signed by the owner's master key, and only the executor that runs the
  bot enforces it (a trusted-host restriction). What every other reader verifies is what the
  owner's key log says about the bot key: the bot mark, its `can` and its `expires`. A reader
  judges a bot's link `invalid:notInScope` when the scope in force at the link's anchor lacks
  `write` (`identity::verdict::judge`), `invalid:expired` past `expires`. Per-space, portable
  delegation (owner-signed, bound to stable space ids, checked by every reader) belongs to
  `neighbourhood.addBot`/`removeBot` (slice 3). The log's scope is the ceiling of the grant:
  `bot.setGrant` refuses a `can` outside it when the log is readable.
- **Known limit:** a grant scopes by space and action only. It names no class, predicate or
  subject: a bot that may write in a space may write any link there, so a bot with `write`
  can link an address it knows and then read it with `perspective.getLinkedExpression`.
  The activity log records the answer of a call, and a write is not a transaction: one that
  fails part way can leave applied links under a `failed` entry. An unlink of a bot key (not
  a revoke) leaves a link anchored below it `valid`, also one signed later.
- `bot.createAgent` claims through `ClaimService::claim_for_agent`, the path a hosted
  tenant's claim will reuse. It runs beside `--custody-channel` and without multi-user mode
  (`config::may_add_managed_user`).
- **At most `MAX_BOTS_PER_OWNER` bots per owner and `MAX_BOTS_PER_EXECUTOR` in all**
  (403 `bot-limit`), revoked ones not counted; a bot being made holds its place (`Place`).
- **A bot that is not made leaves nothing** (`PartialBot`): a refused claim, a device offer
  or a later error removes the bot row, the user and the key, also when the call is
  cancelled. A shared wallet cannot delete a key, so there the key stays, with no user. The
  offer string names no kind: a device offer is claimed (spent) before it is refused.
