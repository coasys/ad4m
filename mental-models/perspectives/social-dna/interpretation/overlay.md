# Interpretation overlay

An **interpretation overlay** (`InterpretationOverlay`) is a second instance on the same base as an instance the LLM wrote. It records how the instance was written (`kind`: create or update) and which interpretation run wrote it. It holds the LLM's value for each affected property as a parallel `ad4m://interp/inferred/<predicate>` link. Each base has exactly one overlay, updated in place across runs.

**Why:** LLM output must not silently overwrite what a person wrote. The overlay is the evidence that the LLM owns a value: the engine overwrites a value only when the overlay shows the LLM set it and nobody changed it since. The parallel `inferred/` links keep the real property links clean, so readers that do not know about overlays see a plain instance. The link author's DID says who ran the pass, so the run stores no agent field.

**Parent:** [Interpretation](README.md)

<details><summary>How it works</summary>

Update routing (the "human divergence gate", `gate.rs`), per proposed value:

| Situation | Action |
|---|---|
| real property unset | write it, record `inferred/<p>` |
| overlay exists, real value = last `inferred/<p>` | overwrite, and update `inferred/<p>` |
| overlay exists, real value ≠ `inferred/<p>` (a person changed it) | keep the real value, stage the proposal in `inferred/<p>` |
| no overlay (human or seed data) | never overwrite; create an overlay with the proposal as a suggestion |

Resolution (`perspective.acceptInterpretation`, `rejectInterpretation`, per instance or per property):

- **Accept**: the LLM value becomes the real value and the overlay is deleted. With no overlay, later runs treat the base as human-owned.
- **Reject**: drop the suggestion. Rejecting a create removes the suggested instance; rejecting an update drops the overlay and keeps the real value.

The **adoption rule** of a class decides who resolves its overlays. It is the `ad4m://adoption` link on the class's node shape (the `adoption` field of the shape), with target `literal:string:auto` or `literal:string:never`; anything else, or no link, is `ask`. Whoever may edit the perspective's social DNA sets it. Only a link that counts (a confirmed signature) on the class's current shape node is read, the newest one winning, for the pass and for the registry's shape alike. Registering a shape with no `adoption` leaves the stored rule alone (the rule is the space's, not the app's), and a shape moved to a new node URI takes the rule in force along to it (no rule in force, ask: a stale link on the new node goes); `auto` or `never` replaces it, an explicit `ask` removes the link. `ask` leaves the overlay for a person. `auto` closes the overlay of each instance the pass creates at once and writes `base ad4m://interp/adopted <run>`, because closing deletes the overlay's own `run` link. The adoption is one batch from one read of the base: every `inferred/<p>` link and the `kind`/`run` shell are removed and the `adopted` link added in one commit, so a failure leaves the whole suggestion in place. The adoption is for the run that created the record: an overlay whose `run` link names another run (a later pass staged the base again) is refused and stays a suggestion. The commit holds the overlay links as that read found them, a staged `inferred/<p>` at a predicate the read did not have included: if a write changed one since, nothing is written and the suggestion stays. Unlike a person's accept, it does not copy the inferred values onto the real predicates: the values the class setters wrote stay as written (a collection stays separate members, a property saved through a language keeps its expression URL); a failed adoption is logged and leaves the record an `ask` overlay, and the pass goes on; an update is not adopted, since the gate must still protect a person's edit. `never` keeps the class out of the pass (see [Interpretation](README.md)). The rule is separate from the DNA's `ad4m://auto_accept`, which nothing reads.

`perspective.interpretationOverlays` lists open overlays. With a raw `scope` (`{ id, predicate }`) it lists only the overlays on the records the links `<id> <predicate> ?` point to; the store does that join, so the other overlays are not read. Without a scope it lists all of them.

</details>

<details><summary>Where in the code</summary>

- [interpretation/overlay/](../../../../rust-executor/src/perspectives/interpretation/overlay): [mod.rs](../../../../rust-executor/src/perspectives/interpretation/overlay/mod.rs) (`apply_with_overlay`, predicate vocabulary), [gate.rs](../../../../rust-executor/src/perspectives/interpretation/overlay/gate.rs), [write.rs](../../../../rust-executor/src/perspectives/interpretation/overlay/write.rs), [accept.rs](../../../../rust-executor/src/perspectives/interpretation/overlay/accept.rs), [classes.rs](../../../../rust-executor/src/perspectives/interpretation/overlay/classes.rs).
- [hardwired_sdna/interpretation_overlay.json](../../../../rust-executor/src/perspectives/hardwired_sdna/interpretation_overlay.json), [interpretation_run.json](../../../../rust-executor/src/perspectives/hardwired_sdna/interpretation_run.json).

</details>
