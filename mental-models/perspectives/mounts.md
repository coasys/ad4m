# Mounts

A **mount entry** is a signed Shared link that binds a **purpose** to a language and its subject classes. Each executor reads the language's records into a local **mirror**. The web executor has no language runtime and no mount engine: its `perspective.mount`, `perspective.unmount` and `perspective.syncMount` answer 501, while `perspective.mounts` answers what the store holds.

**Why:** The neighbourhood shares the language choice and shapes through its link language. The mounted language carries its own records, so the mirror does not duplicate that sync path.

**Interim:** the local mirror is an interim design ([#2208](https://github.com/coasys/ad4m/issues/2208)). A perspective is meant to be fully synced, but the mirror gives each member its own view, and members whose executor cannot run the language see none of it. Revisit with the semantic-trees redesign; do not build on the local mirror as the final model.

**Parent:** [Perspectives](README.md)

<details><summary>How it works</summary>

```text
owner -> Shared entry + shapes -> neighbourhood members
                  |                       |
             mounts_in_force         mounts_in_force
                  |                       |
              reconcile               reconcile
                  |                       |
            language records        language records
                  |                       |
             Local mirror            Local mirror
```

1. An owner mounts a language in a purpose. The entry and shapes are signed by that owner in one diff. `entry_counts` admits only Shared entries with a verified proof.
2. `mounts_in_force` is the only decision point for which entry is in force. It replays entries by timestamp and hash, ignores entries too far in the future, and keeps a class with the first purpose holding it. An entry with no language empties the purpose.
3. Reconcile deactivates obsolete mounts before activating replacements under the language trust rule. Activation rechecks the entry revision around mirror writes. `shapesBehind` reports a difference between the observed language version and the entry's version; an owner adopts new shapes by mounting again.
4. Records carry their language-provided author and time into unsigned Local links. The private store mark identifies the mirror. [Model queries](querying/model-queries.md) show it; signed-only flow evidence excludes it. Updates compare properties and effective provenance. Mirror writes advance the store generation and wake readers. Deltas received during activation queue under the apply lock and drain in sequence order after the first snapshot; a delta reaching that lock after activation applies immediately. The queue holds at most 256 deltas; overflow requests a fresh snapshot after activation.
5. A mount has a single owner. A second local owner's join is refused while the perspective has a mount binding in force, local mount work, or marked mirror data; a perspective with several owners cannot mount a language. Mount and unmount changes, including cleanup retries after an entry is gone, require an owner. Reads run as the owner, with one read per language in flight until it settles, even after timeout or caller cancellation; another read is refused with a warning. The read wait is bounded to 75 seconds. Writes use `perspective.mutate` as the caller. Template data is public metadata; per-user credentials belong in local language settings.
6. Unmount writes an empty entry for the purpose. It is refused while the entry in force is dated in the future (an entry may be up to five minutes ahead); retry after that time. An unmount in the same millisecond as the entry in force waits one millisecond, since a tie goes to the greater hash. If an entry dated after it arrives during the write, the unmount reports that it did not take effect and that the purpose's shapes were removed; register them again. Mirrored records are expanded with the shape of the class IRI their purpose claims, never a class matched by bare name.
7. An interaction command needs a purpose in force that holds its language and claims its class (see [subject classes](social-dna/subject-classes.md)). Mount the language first, then register interaction-backed shapes.

</details>

<details><summary>Where in the code</summary>

- [mount_entry.rs](../../rust-executor/src/perspectives/perspective_instance/mount_entry.rs): `SharedMount`, purposes and `mounts_in_force`.
- [mount_authority.rs](../../rust-executor/src/perspectives/perspective_instance/mount_authority.rs): owner and entry checks.
- [mounts.rs](../../rust-executor/src/perspectives/perspective_instance/mounts.rs), [mount_lifecycle.rs](../../rust-executor/src/perspectives/perspective_instance/mount_lifecycle.rs): reconcile, snapshots, deltas and revision checks.
- [mount_links.rs](../../rust-executor/src/perspectives/perspective_instance/mount_links.rs), [mount_types.rs](../../rust-executor/src/languages/mount_types.rs): mirror provenance and records.

</details>
