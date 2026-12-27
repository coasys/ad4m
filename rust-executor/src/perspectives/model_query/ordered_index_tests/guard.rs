//! The guard of a read of the index covers the reader's dataset: the shared store and the
//! private store of the viewer. A write to it during the read makes the index read again, up to
//! [`MAX_INDEX_READS`] times, and then the query runs on the plain path; a write to the private
//! store of another agent leaves the read as it was.

use super::*;
use crate::perspectives::sparql_store::ordered::{INDEX_READS, MAX_INDEX_READS};

fn local(mut link: LinkExpression) -> LinkExpression {
    link.status = Some(crate::types::LinkStatus::Local);
    link
}

fn newest_8() -> ModelQueryInput {
    query(json!({"limit": 8, "order": {"timestamp": "DESC"}}))
}

/// Five shared members, and a private store each for `mine` (one member) and `other` (one).
fn world_with_two_private_stores() -> (World, TestSigner, TestSigner) {
    let world = World::empty();
    let (shared, mine, other) = (
        TestSigner::generate(),
        TestSigner::generate(),
        TestSigner::generate(),
    );
    for i in 0..5 {
        world.add(&flag_link(&shared, &format!("si://m/{i}"), T0 + i));
    }
    world.index();
    world.add(&local(flag_link(&mine, "si://p/mine", T0 + 7)));
    world.add(&local(flag_link(&other, "si://p/other", T0 + 8)));
    (world, mine, other)
}

/// The page `viewer` gets on the plain path.
async fn plain_page(world: &World, viewer: &SparqlStore, q: &ModelQueryInput) -> Vec<String> {
    INDEX_OFF.store(true, Ordering::SeqCst);
    let page = world.run(viewer, q).await;
    INDEX_OFF.store(false, Ordering::SeqCst);
    ids(&page)
}

/// Run the newest 8 for `viewer` with `hook` firing after the query of the first read. Returns
/// the page, the pages the index gave, and the times the index was read.
async fn run_with_write(
    world: &World,
    viewer: &SparqlStore,
    hook: Hook,
) -> (Vec<String>, usize, usize) {
    *BEFORE_READS.lock().unwrap() = None;
    *AFTER_READS.lock().unwrap() = Some(hook);
    let (pages, reads) = (pages_served(), INDEX_READS.load(Ordering::SeqCst));
    let page = world.run(viewer, &newest_8()).await;
    *AFTER_READS.lock().unwrap() = None;
    (
        ids(&page),
        pages_served() - pages,
        INDEX_READS.load(Ordering::SeqCst) - reads,
    )
}

/// A write to the private store of another agent during the read cannot be seen by it: the first
/// read of the index stands, and the page is the plain path's.
#[tokio::test]
async fn a_write_to_another_agents_private_store_leaves_the_read_on_the_index() {
    let (world, mine, other) = world_with_two_private_stores();
    let viewer = world.indexed.view_for(&mine.did);
    let late = local(flag_link(&other, "si://p/other-late", T0 + 20));
    let shared = world.indexed.clone();
    let (page, served, reads) = run_with_write(
        &world,
        &viewer,
        Box::new(move |_| {
            shared.view_for(&late.author).add_link(&late).unwrap();
        }),
    )
    .await;
    assert_eq!((served, reads), (1, 1), "one read of the index served");
    assert_eq!(page, plain_page(&world, &viewer, &newest_8()).await);
    assert!(
        !page.contains(&"si://p/other-late".to_string()),
        "the member of the other agent is not in the page"
    );
}

/// A write to the reader's own private store during the read moves the generation of its
/// dataset: the index is read again, and the second read has the member.
#[tokio::test]
async fn a_write_to_the_readers_own_private_store_reads_the_index_again() {
    let (world, mine, _) = world_with_two_private_stores();
    let viewer = world.indexed.view_for(&mine.did);
    let late = local(flag_link(&mine, "si://p/mine-late", T0 + 20));
    let shared = world.indexed.clone();
    let (page, served, reads) = run_with_write(
        &world,
        &viewer,
        Box::new(move |_| {
            shared.view_for(&late.author).add_link(&late).unwrap();
        }),
    )
    .await;
    assert_eq!((served, reads), (1, 2), "the index was read again");
    assert_eq!(page[0], "si://p/mine-late");
    assert_eq!(page, plain_page(&world, &viewer, &newest_8()).await);
}

/// A write to the shared store during the read moves the generation of every dataset: that of a
/// viewer with a private store, and that of one with none.
#[tokio::test]
async fn a_write_to_the_shared_store_reads_the_index_again_for_every_viewer() {
    let (world, mine, other) = world_with_two_private_stores();
    let outsider = TestSigner::generate();
    for (k, (who, viewer)) in [
        ("mine", world.indexed.view_for(&mine.did)),
        ("other", world.indexed.view_for(&other.did)),
        ("outsider", world.indexed.view_for(&outsider.did)),
    ]
    .into_iter()
    .enumerate()
    {
        let id = format!("si://m/late-{who}");
        let late = flag_link(&TestSigner::generate(), &id, T0 + 30 + k as u64);
        let shared = world.indexed.clone();
        let (page, served, reads) = run_with_write(
            &world,
            &viewer,
            Box::new(move |_| shared.add_link(&late).unwrap()),
        )
        .await;
        assert_eq!((served, reads), (1, 2), "{who}: the index was read again");
        assert_eq!(page[0], id, "{who}");
        assert_eq!(
            page,
            plain_page(&world, &viewer, &newest_8()).await,
            "{who}"
        );
    }
}

/// A hook that writes a new shared member after the query of a read, and sets itself again for
/// the next read.
fn write_on_every_try(store: SparqlStore, signer: Arc<TestSigner>, n: u64) -> Hook {
    Box::new(move |_| {
        store
            .add_link(&flag_link(&signer, &format!("si://w/{n}"), T0 + 100 + n))
            .unwrap();
        *AFTER_READS.lock().unwrap() = Some(write_on_every_try(store, signer, n + 1));
    })
}

/// A write during every try: the index is read `MAX_INDEX_READS` times and no more, and the
/// plain path gives the answer, which holds the last member written.
#[tokio::test]
async fn a_write_during_every_try_ends_on_the_plain_path() {
    let (world, mine, _) = world_with_two_private_stores();
    let viewer = world.indexed.view_for(&mine.did);
    let (page, served, reads) = run_with_write(
        &world,
        &viewer,
        write_on_every_try(world.indexed.clone(), Arc::new(TestSigner::generate()), 0),
    )
    .await;
    assert_eq!(reads, MAX_INDEX_READS, "the limit holds");
    assert_eq!(served, 0, "the plain path answered");
    assert_eq!(page[0], format!("si://w/{}", MAX_INDEX_READS - 1));
    assert_eq!(page, plain_page(&world, &viewer, &newest_8()).await);
}
