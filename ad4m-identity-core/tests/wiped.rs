//! Secrets that live on the heap only inside the core leave no copy in freed memory. An
//! allocator of this test binary reads every block a call frees (or moves) for the bytes that
//! must not be there.
#![cfg(all(feature = "build", not(target_arch = "wasm32")))]

mod common;

use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::Cell;

use ad4m_identity_core::link::decode_secret;
use ad4m_identity_core::record::{open_record, seal_record, sign_receipt};
use common::*;

thread_local! {
    /// What the current call must not leave in a freed block.
    static NEEDLE: Cell<Option<&'static [u8]>> = const { Cell::new(None) };
    static FOUND: Cell<bool> = const { Cell::new(false) };
}

struct Reading;

// SAFETY: every block comes from and returns to `System` with its own layout. It is zeroed when
// allocated, so reading all of it in `dealloc` reads initialised bytes only. The default
// `realloc` goes through `alloc` and `dealloc`, so a moved block is read too.
unsafe impl GlobalAlloc for Reading {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        System.alloc_zeroed(layout)
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        if let Ok(Some(needle)) = NEEDLE.try_with(Cell::get) {
            let block = std::slice::from_raw_parts(ptr, layout.size());
            if block.windows(needle.len()).any(|w| w == needle) {
                FOUND.set(true);
            }
        }
        System.dealloc(ptr, layout)
    }
}

#[global_allocator]
static ALLOCATOR: Reading = Reading;

/// What `call` answers, and whether a block it freed held `needle`.
fn freed_with<T>(needle: &[u8], call: impl FnOnce() -> T) -> (T, bool) {
    let needle: &'static [u8] = needle.to_vec().leak();
    FOUND.set(false);
    NEEDLE.set(Some(needle));
    let out = call();
    NEEDLE.set(None);
    (out, FOUND.get())
}

#[test]
fn the_allocator_sees_a_plain_copy() {
    let ((), found) = freed_with(b"left behind", || {
        drop(std::hint::black_box(b"left behind".to_vec()))
    });
    assert!(found);
}

#[test]
fn decoding_a_secret_leaves_no_heap_copy() {
    let secret = [0xa7u8; 32];
    let text = bs58::encode(secret).into_string();
    let (decoded, found) = freed_with(&secret, || decode_secret(&text));
    assert_eq!(*decoded.unwrap(), secret);
    assert!(!found, "a freed block holds the secret");
}

#[test]
fn opening_a_record_leaves_no_copy_of_its_plaintext() {
    let log = devices_log();
    let store = sk("the identity store");
    let mut record = record_fixture();
    record.devices.get_mut("d1").unwrap().name = "a name only here".into();
    let sealed = seal_record(
        &log.chain,
        1,
        &record,
        None,
        &dev(1),
        &mut TestRng::new("wiped"),
    )
    .unwrap();
    let receipt = sign_receipt(
        log.chain.id(),
        &sealed,
        log.chain.head().seq,
        LINK_NOW,
        &store,
    )
    .unwrap();
    let stores = [mk(&store)];
    // The member as the JSON text holds it: the opened record's own strings do not match.
    let (opened, found) = freed_with(br#""name":"a name only here""#, || {
        open_record(
            &sealed,
            &receipt,
            &log.chain,
            &stores,
            0,
            "d1",
            &enc_secret(1),
        )
    });
    assert_eq!(opened, Ok(record));
    assert!(!found, "a freed block holds the record's plaintext");
}
