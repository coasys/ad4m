//! The log rule (design §2.3): which mount entry is in force.

use super::*;
use chrono::TimeZone;

fn at(seconds: i64) -> DateTime<Utc> {
    Utc.timestamp_opt(1_800_000_000 + seconds, 0).unwrap()
}

fn entry(purpose: &str, language: Option<&str>, classes: &[&str], t: i64, hash: &str) -> EntryLink {
    EntryLink {
        entry: SharedMount {
            v: MOUNT_ENTRY_VERSION,
            purpose: purpose.to_string(),
            language: language.map(str::to_string),
            template: None,
            shapes_version: Some("1".to_string()),
            classes: classes.iter().map(|c| c.to_string()).collect(),
        },
        author: "did:key:z6MkMember".to_string(),
        timestamp: at(t),
        hash: hash.to_string(),
    }
}

fn lang_of(purposes: &BTreeMap<String, PurposeInForce>, purpose: &str) -> Option<String> {
    purposes
        .get(purpose)
        .and_then(|r| r.language().map(str::to_string))
}

#[test]
fn the_newest_entry_of_a_purpose_is_in_force() {
    let purposes = mounts_in_force(
        vec![
            entry("files", Some("QmOld"), &[], 0, "a"),
            entry("files", Some("QmNew"), &[], 10, "b"),
            entry("files", Some("QmMid"), &[], 5, "c"),
        ],
        at(100),
    );
    assert_eq!(lang_of(&purposes, "files").as_deref(), Some("QmNew"));
}

#[test]
fn a_tie_goes_to_the_greater_hash() {
    let purposes = mounts_in_force(
        vec![
            entry("files", Some("QmA"), &[], 10, "aaa"),
            entry("files", Some("QmB"), &[], 10, "bbb"),
        ],
        at(100),
    );
    assert_eq!(lang_of(&purposes, "files").as_deref(), Some("QmB"));
}

#[test]
fn a_future_dated_entry_counts_once_its_time_comes() {
    let entries = vec![
        entry("files", Some("QmNow"), &[], 0, "a"),
        entry("files", Some("QmLater"), &[], 3600, "b"),
    ];
    let now = mounts_in_force(entries.clone(), at(0));
    assert_eq!(lang_of(&now, "files").as_deref(), Some("QmNow"));
    // Within the slack: counts.
    let near = mounts_in_force(entries.clone(), at(3600 - 299));
    assert_eq!(lang_of(&near, "files").as_deref(), Some("QmLater"));
    let later = mounts_in_force(entries, at(3600));
    assert_eq!(lang_of(&later, "files").as_deref(), Some("QmLater"));
}

#[test]
fn a_null_language_empties_the_purpose() {
    let purposes = mounts_in_force(
        vec![
            entry("files", Some("QmA"), &["a://X"], 0, "a"),
            entry("files", None, &[], 10, "b"),
        ],
        at(100),
    );
    assert_eq!(lang_of(&purposes, "files"), None);
    assert!(purposes["files"].classes().is_empty());
}

#[test]
fn a_null_language_claims_no_classes_even_if_its_entry_lists_them() {
    let purposes = mounts_in_force(
        vec![
            entry("files", Some("QmFiles"), &["a://X"], 0, "a"),
            entry("files", None, &["a://X"], 1, "b"),
            entry("notes", Some("QmNotes"), &["a://X"], 2, "c"),
        ],
        at(100),
    );
    assert_eq!(lang_of(&purposes, "files"), None);
    assert!(purposes["files"].classes().is_empty());
    assert_eq!(lang_of(&purposes, "notes").as_deref(), Some("QmNotes"));
    assert_eq!(purposes["notes"].classes(), &["a://X".to_string()]);
    assert!(purposes["notes"].refused.is_empty());
}

#[test]
fn an_unknown_entry_version_is_ignored() {
    let mut future = SharedMount::mount("files", "QmA", None, vec![]);
    future.v = 2;
    let link = future.to_link().unwrap();
    assert_eq!(SharedMount::from_link(&link), None);

    let known = SharedMount::mount("files", "QmA", Some("3".into()), vec!["a://X".into()]);
    assert_eq!(
        SharedMount::from_link(&known.to_link().unwrap()),
        Some(known)
    );
}

#[test]
fn a_mount_entry_requires_both_the_dna_source_and_mount_predicate() {
    let mount = SharedMount::mount("files", "QmFiles", None, vec![]);
    let link = mount.to_link().unwrap();
    assert_eq!(SharedMount::from_link(&link), Some(mount));

    let mut wrong_source = link.clone();
    wrong_source.source = "ad4m://other".into();
    assert_eq!(SharedMount::from_link(&wrong_source), None);

    for predicate in [Some("ad4m://other".into()), None] {
        let mut wrong_predicate = link.clone();
        wrong_predicate.predicate = predicate;
        assert_eq!(SharedMount::from_link(&wrong_predicate), None);
    }
}

#[test]
fn a_class_conflict_keeps_the_older_purpose_and_the_newer_falls_back() {
    let purposes = mounts_in_force(
        vec![
            entry("tasks", Some("QmTasks"), &["a://Goal"], 0, "a"),
            entry("notes", Some("QmNotes1"), &["a://Note"], 1, "b"),
            // Newer entry of `notes` takes `a://Goal`, which `tasks` holds.
            entry("notes", Some("QmNotes2"), &["a://Note", "a://Goal"], 5, "c"),
        ],
        at(100),
    );
    assert_eq!(lang_of(&purposes, "tasks").as_deref(), Some("QmTasks"));
    assert_eq!(lang_of(&purposes, "notes").as_deref(), Some("QmNotes1"));
    assert_eq!(purposes["notes"].refused.len(), 1);
    assert_eq!(
        purposes["notes"].refused[0].1,
        EntryRefusal::ClassConflict {
            class: "a://Goal".into(),
            held_by: "tasks".into()
        }
    );
}

#[test]
fn a_conflicting_purpose_with_no_older_entry_is_empty() {
    let purposes = mounts_in_force(
        vec![
            entry("tasks", Some("QmTasks"), &["a://Goal"], 0, "a"),
            entry("other", Some("QmOther"), &["a://Goal"], 5, "b"),
        ],
        at(100),
    );
    assert_eq!(lang_of(&purposes, "other"), None);
    assert_eq!(purposes["other"].refused.len(), 1);
}

/// Every node computes the same answer from the same links: the order in
/// which entries arrive does not matter.
#[test]
fn any_order_of_arrival_gives_the_same_result() {
    let entries = vec![
        entry("tasks", Some("QmTasks"), &["a://Goal"], 0, "a"),
        entry("notes", Some("QmNotes1"), &["a://Note"], 1, "b"),
        entry("notes", Some("QmNotes2"), &["a://Goal"], 5, "c"),
        entry("files", Some("QmF"), &[], 5, "d"),
        entry("files", None, &[], 5, "e"),
        entry("tasks", Some("QmTasks2"), &["a://Goal"], 7, "f"),
    ];
    let expected = mounts_in_force(entries.clone(), at(100));
    let mut indices: Vec<usize> = (0..entries.len()).collect();
    let mut count = 0;
    permute(&mut indices, 0, &mut |order| {
        let shuffled = order.iter().map(|&i| entries[i].clone()).collect();
        assert_eq!(
            mounts_in_force(shuffled, at(100)),
            expected,
            "order {order:?}"
        );
        count += 1;
    });
    assert_eq!(count, 720);
}

fn permute(items: &mut Vec<usize>, k: usize, f: &mut impl FnMut(&[usize])) {
    if k == items.len() {
        f(items);
        return;
    }
    for i in k..items.len() {
        items.swap(k, i);
        permute(items, k + 1, f);
        items.swap(k, i);
    }
}

/// Rule 5 replays the log: the purpose that holds a class keeps it through
/// its own later entries, and a newer purpose that wanted it in between
/// stays refused. Once the holder empties, a later entry may take it.
#[test]
fn the_holder_of_a_class_keeps_it_through_its_own_updates() {
    let entries = vec![
        entry("tasks", Some("QmTasks"), &["a://Goal"], 0, "a"),
        entry("notes", Some("QmNotes"), &["a://Goal"], 5, "b"),
        entry("tasks", Some("QmTasks2"), &["a://Goal"], 7, "c"),
    ];
    let purposes = mounts_in_force(entries.clone(), at(100));
    assert_eq!(lang_of(&purposes, "tasks").as_deref(), Some("QmTasks2"));
    assert_eq!(lang_of(&purposes, "notes"), None);

    let mut released = entries;
    released.push(entry("tasks", None, &[], 8, "d"));
    released.push(entry("notes", Some("QmNotes3"), &["a://Goal"], 9, "e"));
    let purposes = mounts_in_force(released, at(100));
    assert_eq!(lang_of(&purposes, "tasks"), None);
    assert_eq!(lang_of(&purposes, "notes").as_deref(), Some("QmNotes3"));
    assert!(purposes["notes"].refused.is_empty());
}
