# Space admission by vouches

A space (a neighbourhood) can admit a newcomer only if the newcomer shows k relationship
credentials (VRC, see `did-scid-coasys-1.md`) of one context from k distinct current members.
This note says where admission can be enforced today, what each place can and cannot stop, and
what the executor builds.

## What admission means here

A joiner who holds the neighbourhood URL can often read the neighbourhood. The join call
(`neighbourhood.joinFromUrl`) is local: the executor reads the expression the URL names,
installs the link language and syncs. No member takes part and the perspective keeps no member
list. So admission cannot, in general, stop a joiner from reading.

Admission therefore means this: **the executors of the members refuse the links of a joiner who
has not been admitted.** The newcomer's links do not enter any member's store and so no member
sees them. Where a room ACL exists (see below) it can also stop the reading.

## Where admission can be enforced

| Place | Can stop | Cannot stop |
|---|---|---|
| The link language | The language decides what it commits and returns. A language that checks a member list can refuse writes and reads. | A language is code a space owner publishes. The core has no member list to give it, so each language must bring its own. Not built here. |
| The room admin of a server-link room | Reading and writing, when `AUTO_ADMIT` is off: only admitted DIDs can open the room. | Needs a link server run with admission on. A space on another link language gets nothing. The test link server has `AUTO_ADMIT=true`. Not built here. |
| Each member executor's sync (`diff_from_link_language`) | Links of a non-member reach no member's store, so nothing a member's apps read comes from them. Works on every link language. | A joiner reads what the link language returns to it. A refused joiner can still write to the link language: members drop the links on receipt. |
| The join call | Nothing: the call is local. A check there stops only an honest client. | Everything. |

**Built: the member executor's sync.** It works on any link language, needs no server change,
and is where the member list is already known (each member derives it from the links it holds).
It is the only place that is both enforceable by the members alone and independent of the
language.

## The rule

An `AdmissionRule` is `{ "kind": "open" }` or
`{ "kind": "vouches", "minCount": k, "context": "<context>", "membersOnly": true }`. It is one
link of the space's perspective: source `admission://rule`, predicate `admission://rule`, target
`literal:json:<rule>`. Only the creator (the author of the neighbourhood expression) sets it, with
`neighbourhood.setAdmissionRule`. The latest rule link by the creator wins; a rule link by anyone
else is dropped. `neighbourhood.admissionRule` reads it.

A `vouches` rule needs `minCount >= 1`, a non-empty context, `membersOnly: true` and an executor
with an identity (a person, `did:scid`).

## Members

Membership is by person, not by device key. The creator is the first member. An **admission link**
`admission://members -[admission://admitted]-> <did:scid>` makes the person it names a member, if
the author of that link is already a member. Members derive the member set from the links they
hold and receive, to a fixpoint.

Under a `vouches` rule with `membersOnly`, a member drops every incoming link whose author's person
is not a member. A link that is not judged valid, or has no person, is dropped. Rule links of the
creator are kept. With an `open` rule or no rule nothing is filtered.

## How a newcomer is admitted

1. The newcomer's app reads its VRCs from the identity's private record (`vouch::credentials` of
   the identity client) and calls `neighbourhood.requestAdmission` with them as `vrcs`. The
   executor keeps no VRC. It picks those whose context equals the rule's, and the members it can
   reach (online members first). An `open` rule needs no VRC: the app passes an empty list.
2. For each candidate member it sends a **signal** through the link language. The signal holds one
   link, `admission://signal -[admission://request]-> literal:json:<sealed box>`. The box is sealed
   to the member's `did:key` and holds `{v, nonce, url, vrcs}`.
3. The member's executor takes the signal before it reaches an app, opens the box, and checks the
   URL names this space and that it is a member. It then counts the vouches
   (`IdentityService::count_vouches`): a VRC counts when the newcomer is one end, the context is
   equal, the other end is a current member, `check_vrc` passes against both key logs, and no
   earlier VRC of the same voucher counted.
4. If at least k count, the member writes the admission link for the newcomer, shares it, and
   replies with a sealed `admission://reply` signal `{v, nonce, admitted, reason}`. Otherwise the
   reply says `<n> of <k> vouches counted (<vrc id>: <reason>; ...)`.
5. The newcomer tries the next member after a refusal or after 30 seconds without a reply.

A VRC has no expiry. It ends when a key of one end is revoked from a time before the credential
was issued; `check_vrc` then fails with `key-revoked-since`. A member who only holds the logs it
holds judges a revoke it has not seen as not having happened.

## How VRCs travel

**Sealed, in a signal, to one member. Never as a link.** A VRC link in the neighbourhood would
copy the vouch graph to every member and to the link language and its relay. A signal is not
stored by the link language, and a sealed box lets only the named member read it (the link server
does not encrypt signals). The signal's own signature binds the presenter to the VRC's newcomer end.
Admission links name only the admitted person, not the vouchers.

## What this does not stop

- A joiner can read, as above.
- A link from a member that arrives before the admission link of that member is dropped for good. A
  version for production needs links that are held and judged again when the member list changes.
- Members trust the admission link of the admitter. They cannot check the VRCs, which they never
  saw. The admitter checks every VRC itself: it does not trust the app that passed them. A zero-knowledge proof placed in the admission link would let each member check it.
- The open-rule period must make admission links first: the members that join under an open rule
  call `requestAdmission` so that a member list exists before the rule changes to `vouches`.
- A member that is not an identity (no person) is dropped in a `vouches` space.
- Old rule links stay in the perspective. The latest wins.
- The commit of a refused newcomer's link has no confirmation. The integration test writes a
  member link after the refused link, waits until all members hold it, then checks that none holds
  the refused link. That is strong evidence, not proof, of non-delivery.

## Test

`tests/js/tests/space-admission.test.ts`, run with `pnpm run test-main-space-admission` in
`tests/js` (CI runs it inside `test-main-identity`). Unit tests: `identity::vouches` and
`perspectives::admission` in the executor crate.
