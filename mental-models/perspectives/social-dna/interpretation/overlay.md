# Interpretation overlay

An **interpretation overlay** (`InterpretationOverlay`) is a second instance on the same base as an instance the LLM wrote. It records how the instance was written (`kind`: create or update) and which interpretation run wrote it. A third kind, `remove`, sits on an existing record the LLM suggests deleting; it carries the record's `class` and the model's `reason` and no `inferred/` links. It holds the LLM's value for each affected property as a parallel `ad4m://interp/inferred/<predicate>` link. Each base has exactly one overlay, updated in place across runs.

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
- **Remove**: staging writes only the overlay (a base that already has an overlay is left alone). Accepting deletes the record and its links the way `instance_remove` does, then drops the overlay. Rejecting keeps the record and drops the overlay.

`perspective.interpretationOverlays` lists open overlays. With a raw `scope` (`{ id, predicate }`) it lists only the overlays on the records the links `<id> <predicate> ?` point to; the store does that join, so the other overlays are not read. Without a scope it lists all of them.

</details>

<details><summary>Where in the code</summary>

- [interpretation/overlay/](../../../../rust-executor/src/perspectives/interpretation/overlay): [mod.rs](../../../../rust-executor/src/perspectives/interpretation/overlay/mod.rs) (`apply_with_overlay`, predicate vocabulary), [gate.rs](../../../../rust-executor/src/perspectives/interpretation/overlay/gate.rs), [write.rs](../../../../rust-executor/src/perspectives/interpretation/overlay/write.rs), [accept.rs](../../../../rust-executor/src/perspectives/interpretation/overlay/accept.rs), [classes.rs](../../../../rust-executor/src/perspectives/interpretation/overlay/classes.rs).
- [hardwired_sdna/interpretation_overlay.json](../../../../rust-executor/src/perspectives/hardwired_sdna/interpretation_overlay.json), [interpretation_run.json](../../../../rust-executor/src/perspectives/hardwired_sdna/interpretation_run.json).
- Design: [docs/interpretation-provenance-design.md](../../../../docs/interpretation-provenance-design.md).

</details>
