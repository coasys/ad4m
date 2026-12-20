# direct_messages/ — agent guide

Direct messages between agents (`runtime.sendFriendMessage`, `runtime.inbox`,
`runtime.setStatus`, `runtime.friendStatus`, the `direct-message` event). The
language is `bootstrap-languages/direct-message-language`; its page in
`mental-models/languages/other-kinds/direct-message-language.md` says how it
seals and stores messages.

| File | Role |
|---|---|
| `mod.rs` | `inbox_language` (template the seed's `directMessageLanguage` on a DID, load it), `own_inbox` (also names it in the profile), `send`, `inbox`, `set_status`, `friend_status`, `befriend` (ready a new friend's inbox), `received` (signals from an inbox) |
| `message.rs` | The `ad4m://message` link: build it, read the message back, check its signature, read each message once |
| `tests.rs` | Message links and the signal route; no language runtime |

## Facts

- Every call into an inbox runs as the calling agent (`ctx.acts_as()`), so a
  managed user's calls reach the language as that user, on its own Holochain
  cell. The language refuses to read an inbox or set a status for anyone but
  the recipient; this module does not check it again.
- An inbox's address depends only on the template and the DID, so a sender
  templates the recipient's inbox itself. Nothing is fetched from the
  recipient's profile, and a profile cannot point a sender elsewhere.
- `send` leaves the message in the inbox, then signals it in the background if
  the recipient is online. `inbox` reads each message once (by signature).
- A sealed box authenticates no one: a message whose signature fails is
  dropped, from `inbox` and from the event alike.
- Inbox signals belong to no perspective. `js_core/languages_extension.rs`
  hands them here first; `received` answers `true` only for a local
  recipient's own inbox (`OWN_INBOXES`, else the recipient's profile).
- The outbox has no owner column: only the main agent's sends are kept there.
