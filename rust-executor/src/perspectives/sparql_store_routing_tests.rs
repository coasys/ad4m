//! Write routing by status: a `Shared` link goes to the shared store, a `Local` link to the
//! private store of the agent that stores it (the handle's viewer), and a removal acts in the
//! store that holds the link.

use super::*;
use crate::agent::signatures::TestSigner;

fn link(signer: &TestSigner, target: &str, status: LinkStatus) -> LinkExpression {
    let signed = signer.sign(
        Link {
            source: "ad4m://routing/s".to_string(),
            predicate: Some("ad4m://routing/p".to_string()),
            target: target.to_string(),
        }
        .normalize(),
    );
    LinkExpression {
        author: signed.author,
        timestamp: signed.timestamp,
        data: signed.data,
        proof: signed.proof,
        status: Some(status),
    }
}

fn targets(store: &SparqlStore) -> Vec<String> {
    let mut targets: Vec<String> = store
        .get_all_links(&EvalStop::none())
        .unwrap()
        .into_iter()
        .map(|l| l.data.target)
        .collect();
    targets.sort();
    targets
}

/// A Local link is in the writer's private store alone: not in the shared store, not in
/// another agent's view; the private store opens on the first Local write.
#[test]
fn a_local_write_lands_in_the_writers_private_store_only() {
    let store = SparqlStore::new(None).unwrap();
    let (alice, bob) = (TestSigner::generate(), TestSigner::generate());
    assert!(
        store.private_agents().is_empty(),
        "no private store before a Local write"
    );

    let local = link(&alice, "local", LinkStatus::Local);
    let shared = link(&alice, "shared", LinkStatus::Shared);
    let alices = store.view_for(&alice.did);
    alices.add_link(&local).unwrap();
    alices.add_link(&shared).unwrap();

    assert_eq!(store.private_agents(), vec![local.author.clone()]);
    assert_eq!(
        targets(&store.shared_only()),
        ["shared"],
        "the shared store holds no Local link"
    );
    assert_eq!(targets(&store.view_for(&local.author)), ["local", "shared"]);
    assert_eq!(
        targets(&store.view_for(&bob.did)),
        ["shared"],
        "another agent reads the shared links alone"
    );
    assert_eq!(
        targets(&store.view_private_of(&local.author).unwrap()),
        ["local"],
        "the private store holds the Local link alone"
    );
}

/// A reload routes as a write does: a Local link goes to a private store, never the shared one,
/// and the private stores lose the links the reload does not carry.
#[test]
fn a_reload_keeps_local_links_out_of_the_shared_store() {
    let store = SparqlStore::new(None).unwrap();
    let alice = TestSigner::generate();
    let old = link(&alice, "old", LinkStatus::Local);
    store.view_for(&alice.did).add_link(&old).unwrap();

    let local = link(&alice, "local", LinkStatus::Local);
    let shared = link(&alice, "shared", LinkStatus::Shared);
    store.reload(vec![local, shared]).unwrap();

    assert_eq!(targets(&store.shared_only()), ["shared"]);
    let privates: Vec<String> = store
        .private_agents()
        .iter()
        .flat_map(|did| targets(&store.view_private_of(did).unwrap()))
        .collect();
    assert_eq!(privates, ["local"]);
}

/// A removal acts in the store that holds the link; the same statement stored in the other
/// store, and links of other statuses, stay.
#[test]
fn a_removal_acts_in_the_store_that_holds_the_link() {
    let store = SparqlStore::new(None).unwrap();
    let alice = TestSigner::generate();
    let local = link(&alice, "local", LinkStatus::Local);
    let shared = link(&alice, "shared", LinkStatus::Shared);
    let alices = store.view_for(&alice.did);
    alices.add_link(&local).unwrap();
    alices.add_link(&shared).unwrap();

    alices.remove_link(&local).unwrap();
    assert_eq!(targets(&store.view_for(&local.author)), ["shared"]);
    assert!(targets(&store.view_private_of(&local.author).unwrap()).is_empty());

    alices.remove_link(&shared).unwrap();
    assert!(targets(&store.view_for(&local.author)).is_empty());
}

/// Another agent's view cannot remove a Local link of the agent that stored it.
#[test]
fn a_removal_by_another_viewer_leaves_a_local_link_alone() {
    let store = SparqlStore::new(None).unwrap();
    let (alice, bob) = (TestSigner::generate(), TestSigner::generate());
    let local = link(&alice, "local", LinkStatus::Local);
    store.view_for(&alice.did).add_link(&local).unwrap();

    store.view_for(&bob.did).remove_link(&local).unwrap();
    assert_eq!(targets(&store.view_for(&local.author)), ["local"]);
}

/// A diff splits by status: removals and additions of a Local link go to the writer's store,
/// the Shared ones to the shared store.
#[test]
fn a_diff_is_split_by_status() {
    let store = SparqlStore::new(None).unwrap();
    let alice = TestSigner::generate();
    let (old_local, old_shared) = (
        link(&alice, "old-local", LinkStatus::Local),
        link(&alice, "old-shared", LinkStatus::Shared),
    );
    let alices = store.view_for(&alice.did);
    alices.add_link(&old_local).unwrap();
    alices.add_link(&old_shared).unwrap();

    let (new_local, new_shared) = (
        link(&alice, "new-local", LinkStatus::Local),
        link(&alice, "new-shared", LinkStatus::Shared),
    );
    alices
        .apply_diff(
            &[old_local.clone(), old_shared],
            &[new_local.clone(), new_shared],
            &|_| true,
        )
        .unwrap();

    assert_eq!(targets(&store.shared_only()), ["new-shared"]);
    assert_eq!(
        targets(&store.view_private_of(&old_local.author).unwrap()),
        ["new-local"]
    );
}

/// The agent that stores a Local link owns it, whoever signed it: it reads it back, removes it
/// and replaces it. The signer reads and changes nothing, and the shared store holds none of it.
#[test]
fn a_local_link_belongs_to_the_agent_that_stores_it() {
    let store = SparqlStore::new(None).unwrap();
    let (alice, signer) = (TestSigner::generate(), TestSigner::generate());
    let alices = store.view_for(&alice.did);
    let signed = link(&signer, "signed-elsewhere", LinkStatus::Local);

    alices.add_link_supplied(&signed).unwrap();
    assert_eq!(store.private_agents(), vec![alice.did.clone()]);
    assert_eq!(targets(&alices), ["signed-elsewhere"]);
    assert!(targets(&store.view_for(&signer.did)).is_empty());
    assert!(targets(&store.shared_only()).is_empty());

    store.view_for(&signer.did).remove_link(&signed).unwrap();
    assert_eq!(targets(&alices), ["signed-elsewhere"]);
    alices.remove_link(&signed).unwrap();
    assert!(targets(&alices).is_empty());

    let replacement = link(&signer, "replacement", LinkStatus::Local);
    alices
        .apply_diff(&[], std::slice::from_ref(&signed), &|_| false)
        .unwrap();
    alices
        .apply_diff(&[signed], &[replacement], &|_| false)
        .unwrap();
    assert_eq!(targets(&alices), ["replacement"]);
    assert_eq!(store.private_agents(), vec![alice.did]);
}

/// The export file that holds `links` with their statuses.
fn file_of(links: &[LinkExpression]) -> tempfile::NamedTempFile {
    super::tests::export_file(
        links
            .iter()
            .map(|l| (l.clone(), l.status.clone().unwrap()).into())
            .collect(),
    )
}

/// An import loads its Local links as it loads the Shared ones: the whole file is one write of
/// the store, however many Local links it holds. Every Local link goes to the owner the import
/// names, whoever signed it: the signers read the shared link alone.
#[test]
fn an_import_of_local_links_is_one_write_to_the_named_owner() {
    let store = SparqlStore::new(None).unwrap();
    let owner = TestSigner::generate();
    let signers = [TestSigner::generate(), TestSigner::generate()];
    let mut links: Vec<LinkExpression> = (0..20)
        .map(|n| link(&signers[n % 2], &format!("local-{n:02}"), LinkStatus::Local))
        .collect();
    links.push(link(&signers[0], "shared", LinkStatus::Shared));

    let before = store.write_generation();
    let stats = store
        .view_for(&owner.did)
        .import_links_file(file_of(&links).path(), &ImportSigners::default())
        .unwrap();

    assert_eq!(stats.imported, 21);
    assert_eq!(
        store.write_generation() - before,
        1,
        "the import is one write, not one per Local link"
    );
    assert_eq!(store.private_agents(), vec![owner.did.clone()]);
    assert_eq!(targets(&store.shared_only()), ["shared"]);
    assert_eq!(
        targets(&store.view_private_of(&owner.did).unwrap()).len(),
        20
    );
    for signer in &signers {
        assert_eq!(targets(&store.view_for(&signer.did)), ["shared"]);
    }
}

/// A file does not say who stored its Local links: an import that names no owner refuses a
/// file that holds one, and commits nothing. A file of Shared links needs no owner.
#[test]
fn an_import_without_an_owner_refuses_a_local_link() {
    let store = SparqlStore::new(None).unwrap();
    let alice = TestSigner::generate();
    let file = file_of(&[
        link(&alice, "shared", LinkStatus::Shared),
        link(&alice, "local", LinkStatus::Local),
    ]);
    let refusal = store
        .import_links_file(file.path(), &ImportSigners::default())
        .unwrap_err();
    assert!(refusal.is::<ImportRefused>(), "{refusal}");
    assert!(refusal.to_string().contains("names no owner"), "{refusal}");
    assert!(targets(&store.shared_only()).is_empty());
    assert!(store.private_agents().is_empty());

    let shared = file_of(&[link(&alice, "shared", LinkStatus::Shared)]);
    let stats = store
        .import_links_file(shared.path(), &ImportSigners::default())
        .unwrap();
    assert_eq!(stats.imported, 1);
}

/// A Local link its owner's store already holds is refused, as a Shared link the shared store
/// holds is; another agent can store the same statement.
#[test]
fn an_import_skips_a_local_link_its_owner_already_holds() {
    let store = SparqlStore::new(None).unwrap();
    let (alice, bob) = (TestSigner::generate(), TestSigner::generate());
    let alices = store.view_for(&alice.did);
    let file = file_of(&[link(&alice, "local", LinkStatus::Local)]);
    alices
        .import_links_file(file.path(), &ImportSigners::default())
        .unwrap();

    assert_eq!(
        alices
            .import_links_file(file.path(), &ImportSigners::default())
            .unwrap()
            .skipped,
        1
    );
    let stats = store
        .view_for(&bob.did)
        .import_links_file(file.path(), &ImportSigners::default())
        .unwrap();
    assert_eq!(stats.imported, 1);
}

/// A refused file commits nothing, to a private store either.
#[test]
fn a_refused_import_leaves_the_private_store_unchanged() {
    let store = SparqlStore::new(None).unwrap();
    let alice = TestSigner::generate();
    let alices = store.view_for(&alice.did);
    let twice = link(&alice, "twice", LinkStatus::Local);
    let file = file_of(&[
        link(&alice, "once", LinkStatus::Local),
        twice.clone(),
        twice,
    ]);

    alices
        .import_links_file(file.path(), &ImportSigners::default())
        .unwrap_err();

    assert!(targets(&alices).is_empty());
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn rekey_preserves_a_write_from_a_previously_acquired_handle() {
    let dir = tempfile::tempdir().unwrap();
    let store = SparqlStore::new(dir.path().to_str()).unwrap();
    let signer = TestSigner::generate();
    let local = link(&signer, "pending", LinkStatus::Local);
    let stale = store.view_for("old");
    let pending = store.private_for_write("old").unwrap();
    std::thread::scope(|scope| {
        let (resume, wait) = std::sync::mpsc::channel();
        let writer = scope.spawn(move || {
            wait.recv().unwrap();
            pending.add_link(&local).unwrap();
        });
        // The writer has a handle but has not taken its writer lock yet.
        let result = store.move_private("old", "new");
        resume.send(()).unwrap();
        writer.join().unwrap();
        assert!(result.unwrap_err().to_string().contains("busy"));
    });
    let incoming = store.view_for("new");
    let late = link(&signer, "incoming", LinkStatus::Local);
    assert!(incoming.add_link(&late).is_err());
    assert!(store.private.get("new").is_none());
    store.move_private("old", "new").unwrap();
    assert!(stale
        .add_link(&link(&signer, "late", LinkStatus::Local))
        .is_err());
    incoming.add_link(&late).unwrap();
    drop(incoming);
    drop(stale);
    drop(store);
    let reopened = SparqlStore::new(dir.path().to_str()).unwrap();
    assert!(reopened.private.get("old").is_none());
    assert_eq!(
        targets(&reopened.view_for("new")),
        vec!["incoming", "pending"]
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn new_main_cannot_open_a_private_store_ahead_of_the_move() {
    let store = SparqlStore::new(None).unwrap();
    let reservation = crate::identity::rekey::reserve_for_test("new-main");
    assert!(store.private_for_write("new-main").is_err());
    store.private_for_write("other").unwrap();
    drop(reservation);
    store.private_for_write("new-main").unwrap();
}
