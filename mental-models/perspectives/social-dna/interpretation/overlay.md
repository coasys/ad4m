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

**Auto-accept** is the same accept, pressed by the class rather than a person. A class declares `auto_accept` on its shape — `always`, `when_placed` or `never`, stored as one `ad4m://auto_accept` link on the shape node and read back as `ModelShape::auto_accept` ([Subject classes](../subject-classes.md)); absent is `never`. After `apply_with_overlay` and before the flow passes, so a flow's `requires` reads accepted values as real, `auto_accept_pass` calls `accept_interpretation` for each touched base that still carries an overlay and whose classes all allow it: `always` allows every item, `when_placed` an item whose declared parent relation — a forward `hasOne` — points at another item as a real link or a still-staged `inferred/<p>` value. A `Create`/`Update` op names the item's class; an `AddLinks` source is classified by its links, and every class in the set must allow. Two more guards keep an otherwise eligible item pending: every overlay link on the base must be authored by the pass's own DID — a pass never resolves another agent's suggestion — and accepting must change no real value, so each staged `inferred/<p>` must equal its real `<p>` (a staged relation needs no real counterpart; a staged scalar whose real value is gone blocks, because a person deleted the field). Items whose classes declare no parent relations go first, then the rest in touched-base order; a parent ruled `never` is skipped and does not hold back its children.

Each accepted base gets one record: `<base> ad4m://interp/auto_accepted literal:string:<run_id>`, shared and signed by the pass's agent, kept single-valued by `replace_link` (`overlay/auto_accept.rs`). It is a record only. It is not under `inferred/` and is neither `kind` nor `run`, so `is_overlay_link`, `overlay_links_query` and `prune_overlay_shell_if_empty` do not see it: the base does not count as a pending overlay, and `perspective.interpretationOverlays` does not list it. No code reads it back to decide anything (only tests do). In particular it gives no later run authority over the accepted values: after the accept they are real values like a person's, and a later run can only stage a new overlay on them, which a person or a new auto-accept pass resolves.

The `when_placed` rule needs the model to give items a parent, so the prompt shows where existing items sit ([Interpretation](README.md)): its `outline` tree and the per-row `parents` map.

`perspective.interpretationOverlays` lists open overlays. With a raw `scope` (`{ id, predicate }`) it lists only the overlays on the records the links `<id> <predicate> ?` point to; the store does that join, so the other overlays are not read. Without a scope it lists all of them.

</details>

<details><summary>Where in the code</summary>

- [interpretation/overlay/](../../../../rust-executor/src/perspectives/interpretation/overlay): [mod.rs](../../../../rust-executor/src/perspectives/interpretation/overlay/mod.rs) (`apply_with_overlay`, predicate vocabulary), [gate.rs](../../../../rust-executor/src/perspectives/interpretation/overlay/gate.rs), [write.rs](../../../../rust-executor/src/perspectives/interpretation/overlay/write.rs), [accept.rs](../../../../rust-executor/src/perspectives/interpretation/overlay/accept.rs) (`accept_interpretation`, `reject_interpretation`, `list_overlays`), [auto_accept.rs](../../../../rust-executor/src/perspectives/interpretation/overlay/auto_accept.rs) (`auto_accept_pass`, `op_classes_of`), [classes.rs](../../../../rust-executor/src/perspectives/interpretation/overlay/classes.rs).
- [hardwired_sdna/interpretation_overlay.json](../../../../rust-executor/src/perspectives/hardwired_sdna/interpretation_overlay.json), [interpretation_run.json](../../../../rust-executor/src/perspectives/hardwired_sdna/interpretation_run.json).

</details>
