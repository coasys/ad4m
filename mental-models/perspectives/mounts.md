# Mounts

A **mount entry** is a signed Shared link that binds a **purpose** to any language, including expression-only languages such as file storage. A language exporting both `mountShapes` and `mountSnapshot` also brings subject classes and a local **mirror**.

**Why:** The neighbourhood shares the language choice and shapes through its link language. The mounted language carries its own records, so the mirror does not duplicate that sync path.

**Parent:** [Perspectives](README.md)

<details><summary>How it works</summary>

```text
owner -> Shared entry (+ shapes) -> neighbourhood members
                                        |
                                  mounts_in_force
                                        |
                                    reconcile
                                        |
                                installed language
                                  /           \
                           purpose use     both exports
                                                |
                                           Local mirror
```

1. An owner mounts a language in a purpose. The entry and any shapes are signed by that owner in one diff. `purpose:<name>` in `resolveLanguage` chooses its language for property writes; SDK models send these values through the executor's instance writes. If the selected language is unavailable or its expression writer fails, the write fails without storing the input as a property link. Stored expression URLs select the language for reads. `entry_counts` admits only Shared entries with a verified proof.
2. `mounts_in_force` is the only decision point for which entry is in force. It replays entries by timestamp and hash, ignores entries too far in the future, and keeps a class with the first purpose holding it. An entry with no language empties the purpose.
3. Reconcile deactivates obsolete mounts before activating replacements under the language trust rule. Activation rechecks the entry revision around mirror writes. Pending approval is tied to the entry revision and is re-evaluated after approval, independent installation or a new entry. Without both exports, the binding is Active with no mirror ledger; resync, deltas and unmount do no mirror work. `perspective.mounts` lists every mount in one list with the classes its entry claims; `perspective.mount` derives those from the language's shapes, so a binding-only mount lists none. Activation does not check a claim against the language. `shapesBehind` reports a difference between the observed language version and the entry's version; an owner adopts new shapes by mounting again.
4. Records carry their language-provided author and time into unsigned Local links. The private store mark identifies the mirror. [Model queries](querying/model-queries.md) show it; signed-only flow evidence excludes it. Updates compare properties and effective provenance.
5. A mount has a single owner. A second local owner's join is refused while the perspective has a mount binding in force, local mount work, or marked mirror data; a perspective with several owners cannot mount a language. Reads run as the owner; writes run as the caller. The owner check precedes template builds and source installation. Template data is public metadata; per-user credentials belong in local language settings.

</details>

<details><summary>Where in the code</summary>

- [mount_entry.rs](../../rust-executor/src/perspectives/perspective_instance/mount_entry.rs): `SharedMount`, purposes and `mounts_in_force`.
- [mount_authority.rs](../../rust-executor/src/perspectives/perspective_instance/mount_authority.rs): owner and entry checks.
- [mounts.rs](../../rust-executor/src/perspectives/perspective_instance/mounts.rs), [mount_lifecycle.rs](../../rust-executor/src/perspectives/perspective_instance/mount_lifecycle.rs): reconcile, snapshots, deltas and revision checks.
- [mount_links.rs](../../rust-executor/src/perspectives/perspective_instance/mount_links.rs), [mount_types.rs](../../rust-executor/src/languages/mount_types.rs): mirror provenance and records.

</details>
