# Neighbourhood admission

A neighbourhood can carry an **admission rule**. Under a `vouches` rule, the member executors keep only the links of members, and a newcomer becomes a member when one member sees k relationship credentials of the rule's context from k distinct members.

**Why:** The join call is local and the link language carries no member list, so nothing at join time can keep a URL holder out. Each member executor already judges every incoming link, so that is where a rule can bind every member the same way, on any link language. A holder of the URL can still read what the link language returns; admission decides whose links the members keep.

**Parent:** [Neighbourhoods](README.md)

<details><summary>How it works</summary>

1. The rule is one link of the perspective (`admission://rule`, target `literal:json:<rule>`). Only a link by the creator (the author of the neighbourhood expression) counts; the latest wins. `neighbourhood.setAdmissionRule` is for the creator only.
2. A **member** is a person (`did:scid`): the creator, or a person named by an admission link (`admission://members -[admission://admitted]-> <did:scid>`) whose author is already a member. Each executor derives the set from the links it holds and receives.
3. Under a `vouches` rule with `membersOnly`, `diff_from_link_language` drops every incoming link whose author's person is not a member, and every link that is not judged valid or has no person. With an `open` rule, or none, it drops nothing.
4. A newcomer's app reads its credentials from the identity's private record and passes them to `neighbourhood.requestAdmission` (`vrcs`); the executor keeps none. Its executor sends, to each candidate member in turn, a signal that holds a sealed box of those credentials that have the rule's context. The credentials do not enter any link store.
5. The member's executor opens the box and counts the vouches: the newcomer is one end, the context is equal, the other end is a current member, `check_vrc` passes against both key logs, and one voucher counts once. At k or more it writes the admission link and replies with a sealed signal; otherwise the reply names the count and the reason for each refusal.

A credential has no expiry; a revoked key of one end ends it ([Relationship credentials](../../agents/identity/person-identity/relationship-credentials.md)). Members trust the admission link of the admitter: they never see the credentials.

</details>

<details><summary>Where in the code</summary>

- [perspectives/admission.rs](../../../rust-executor/src/perspectives/admission.rs): `AdmissionRule`, member derivation, `retain_members`, `request_admission`, `handle_admission_signal`.
- [identity/vouches.rs](../../../rust-executor/src/identity/vouches.rs): `count_vouches`.
- [perspectives/perspective_instance.rs](../../../rust-executor/src/perspectives/perspective_instance.rs): `diff_from_link_language`.
- [perspectives/mod.rs](../../../rust-executor/src/perspectives/mod.rs): `publish_telepresence_signal` (takes admission signals before any client sees them).
- [api/neighbourhoods_ws.rs](../../../rust-executor/src/api/neighbourhoods_ws.rs): `neighbourhood.setAdmissionRule`, `admissionRule`, `requestAdmission`.
- [core/src/neighbourhood/AdmissionRule.ts](../../../core/src/neighbourhood/AdmissionRule.ts): the client types.
- [docs-src/identity/space-admission.md](../../../docs-src/identity/space-admission.md): the design note.

</details>
