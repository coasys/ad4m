# Direct Message Language

One agent's inbox, as a Language template. Applying the template with
`recipient_did` gives that agent a Language, and a Holochain network, of its
own. It follows the DM inbox pattern of
[`docs-src/ad4m-social-conventions.md`](../../docs-src/ad4m-social-conventions.md):

| Capability | Who | What it does |
|---|---|---|
| `perspective-commit` | a sender | leaves message links in the inbox, where they wait while the recipient is offline |
| `telepresence` | a sender | signals message links to the recipient while it is online; reads its status |
| `telepresence.setOnlineStatus` | the recipient | sets its status |
| `perspective-sync` | the recipient | reads its inbox |

A message is one link, `<recipient DID> ad4m://message <literal:json:...>`,
whose target is the message as its sender signed it (a
`PerspectiveExpression`). The sender's language seals each link to the
recipient's DID before it leaves (`src/messages.ts`, `src/seal.ts`), so the
network holds only ciphertext; only the recipient's executor, in a call as
the recipient, opens it.

The recipient's Holochain agent cannot be part of the template (each language
and each local user get their own key once the language exists), so the
recipient registers its agent at run time, signed with its DID key, and the
DNA's validation checks that signature. Nothing in the network is ever
updated or deleted: no one can take back what was sent to the recipient.

## Build

`pnpm build` builds the DNA (`hc-dna/build.sh`), packs it into
`build/happ.js` and bundles everything into `build/bundle.js`.

## Tests

- `pnpm test`: the message and sealing helpers, under Node.
- `cd hc-dna && cargo test -p direct_message_tests --test integration`: the
  DNA's contract with Holochain sweettest (build the DNA first).
