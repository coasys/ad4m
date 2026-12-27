/**
 * Who may join a neighbourhood, and the answer of a member to a newcomer who asks.
 *
 * `{ kind: "open" }`: every link counts. `{ kind: "vouches", minCount, context, membersOnly: true }`:
 * a newcomer shows `minCount` relationship credentials (VRC) of `context` from that many distinct
 * members, and members refuse the links of anyone who has not. The creator sets the rule
 * (`neighbourhood.setAdmissionRule`); the rule is a link of the neighbourhood, so every member
 * executor reads the same one. A joiner who holds the neighbourhood's URL can still read it:
 * admission decides whose links the members keep. See `docs-src/identity/space-admission.md`.
 */
export type { AdmissionRule } from "../generated/api/AdmissionRule"
export type { AdmissionOutcome } from "../generated/api/AdmissionOutcome"
