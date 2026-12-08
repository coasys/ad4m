//! What an append costs the heap on a large held log: the batch steps on one copy of the held
//! fold (`Chain::appended`), so an append of 32 events allocates about one fold, whether it is
//! taken or fails at its last event, never one or two per event. Measured with a counting
//! allocator (every byte allocated, freed or not) on a long log of rotations.
//!
//! One test in this binary: the allocator counts every thread.

mod common;

use std::alloc::{GlobalAlloc, Layout, System};
use std::sync::atomic::{AtomicUsize, Ordering};

use ad4m_identity_core::Event;
use axum::http::StatusCode;
use identity_store::held::held_bytes_of;
use identity_store::log::MAX_EVENTS;
use identity_store::Settings;

use common::agent::Person;
use common::TestStore;

struct Counting;

/// Every byte allocated since the start, freed or not.
static ALLOCATED: AtomicUsize = AtomicUsize::new(0);

unsafe impl GlobalAlloc for Counting {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        ALLOCATED.fetch_add(layout.size(), Ordering::SeqCst);
        unsafe { System.alloc(layout) }
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        unsafe { System.dealloc(ptr, layout) }
    }

    unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
        ALLOCATED.fetch_add(new_size.saturating_sub(layout.size()), Ordering::SeqCst);
        unsafe { System.realloc(ptr, layout, new_size) }
    }
}

#[global_allocator]
static ALLOCATOR: Counting = Counting;

/// What an append may allocate besides its one copy of the fold: the request, its 32 small
/// events, the transaction and the answer.
const OVERHEAD: usize = 1 << 20;

/// `n` rotations onto each next master, pushed onto `person`'s own copy.
fn rotations(person: &mut Person, n: usize) -> Vec<Event> {
    (0..n)
        .map(|_| {
            let event = person.rotate(&[]);
            person.push(event.clone());
            event
        })
        .collect()
}

#[tokio::test]
async fn an_append_on_a_held_log_copies_its_fold_once_whether_taken_or_refused_late() {
    let t = TestStore::with_settings(Settings {
        pow_bits: 8,
        log_fold_bytes: 8 << 20,
        ..Settings::default()
    });
    let mut alice = Person::new("alice");
    t.publish(&alice).await;
    // A fold of some megabytes, held.
    for _ in 0..250 {
        let events = rotations(&mut alice, MAX_EVENTS);
        let refs: Vec<_> = events.iter().collect();
        let reply = t.append(&alice.scid(), &refs).await;
        assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    }
    assert!(t.store.held.holds(&alice.scid()));
    let fold = held_bytes_of(&alice.chain);
    assert!(fold > 2 << 20, "{fold}");

    // 31 rotations, then an event without a proof: refused at its last event.
    let mut batch = rotations(&mut alice, MAX_EVENTS - 1);
    let mut unsigned = alice.revoke(&["d1"]);
    unsigned.proof.clear();
    batch.push(unsigned);
    let refs: Vec<_> = batch.iter().collect();
    let folds = t.store.held.folds();
    let start = ALLOCATED.load(Ordering::SeqCst);
    let reply = t.append(&alice.scid(), &refs).await;
    let refused = ALLOCATED.load(Ordering::SeqCst) - start;
    assert_eq!(reply.status, StatusCode::BAD_REQUEST, "{}", reply.body);
    assert_eq!(reply.body["error"], "MissingProof", "{}", reply.body);
    eprintln!("a fold of {fold} B; a batch of 32 refused at its last event allocated {refused} B");
    assert!(
        refused <= fold + OVERHEAD,
        "{refused} B for a fold of {fold} B"
    );

    // The 31 rotations alone: taken, for the same one copy.
    let refs: Vec<_> = batch[..MAX_EVENTS - 1].iter().collect();
    let start = ALLOCATED.load(Ordering::SeqCst);
    let reply = t.append(&alice.scid(), &refs).await;
    let taken = ALLOCATED.load(Ordering::SeqCst) - start;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    eprintln!("a batch of 31 taken allocated {taken} B");
    assert!(taken <= fold + OVERHEAD, "{taken} B for a fold of {fold} B");
    assert_eq!(t.store.held.folds(), folds);
}
