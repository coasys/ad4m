//! Secrets that live on the heap only inside the core leave no copy in freed memory. An
//! allocator of this test binary reads every block a call frees (or moves) for the bytes that
//! must not be there.
#![cfg(all(feature = "build", not(target_arch = "wasm32")))]

mod common;

use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::Cell;

use ad4m_identity_core::inbox::{
    check_payload, payload_signing_bytes, seal, sign_payload, Accept, InboxBody, InboxPayload,
};
use ad4m_identity_core::link::decode_secret;
use ad4m_identity_core::record::{open_record, seal_record, sign_receipt};
use ad4m_identity_core::x25519_multikey_of;
use common::*;

thread_local! {
    /// What the current call must not leave in a freed block.
    static NEEDLE: Cell<Option<&'static [u8]>> = const { Cell::new(None) };
    static FOUND: Cell<bool> = const { Cell::new(false) };
}

struct Reading;

/// Makes every byte of the block at `ptr` an initialised byte of some value.
///
/// `alloc` zeroes a block, but a typed write after it can make bytes uninitialised again (the
/// padding of a struct, spare room of an enum), and a `&[u8]` over such a byte is undefined
/// behaviour. An `asm!` block without `nomem` or `readonly` may read and write what an FFI call
/// given `ptr` may, so the compiler must assume that it wrote every byte of the block and keeps
/// no byte as uninitialised. The block is empty, so each byte holds what the memory holds.
unsafe fn freeze(ptr: *mut u8) {
    std::arch::asm!("/* {0} */", in(reg) ptr, options(nostack, preserves_flags));
}

// SAFETY: every block comes from and returns to `System` with its own layout. `dealloc` freezes
// the block before it reads all of it. Zeroed allocation keeps bytes never written from holding
// what an earlier block left there. The default `realloc` goes through `alloc` and `dealloc`, so
// a moved block is read too.
unsafe impl GlobalAlloc for Reading {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        System.alloc_zeroed(layout)
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        if let Ok(Some(needle)) = NEEDLE.try_with(Cell::get) {
            freeze(ptr);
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

/// The `master` payload of `log`'s current master, and its secret as the JSON text holds it.
fn secret_payload(log: &Log) -> (InboxPayload, String) {
    let payload = master_payload(log, 1, log.n);
    let InboxBody::Master { secret, .. } = &payload.body else {
        panic!("a master body");
    };
    let secret = secret.as_str().to_string();
    (payload, secret)
}

/// A time past 2^53 - 1: the value has no canonical form.
const UNSAFE_TIME: u64 = u64::MAX;

#[test]
fn signing_a_master_payload_leaves_no_copy_of_the_secret() {
    let log = devices_log();
    let (p, secret) = secret_payload(&log);
    let body = p.body.clone();
    let (signed, found) = freed_with(secret.as_bytes(), || {
        sign_payload(p.to.clone(), body, p.sent_at, p.by.clone(), &master(log.n))
    });
    assert_eq!(signed.unwrap(), p);
    assert!(!found, "a freed block holds the master secret");
}

#[test]
fn refusing_to_sign_a_master_payload_leaves_no_copy_of_the_secret() {
    let log = devices_log();
    let (p, secret) = secret_payload(&log);
    // `sentAt` sorts after `body`: the secret comes before the refused number in the text.
    let (refused, found) = freed_with(secret.as_bytes(), || {
        payload_signing_bytes(&p.to, &p.body, UNSAFE_TIME, &p.by)
    });
    assert!(refused.is_err());
    assert!(!found, "a freed block holds the master secret");
}

#[test]
fn sealing_and_checking_a_master_payload_leave_no_copy_of_the_secret() {
    let log = devices_log();
    let (mut p, secret) = secret_payload(&log);
    let to_enc = x25519_multikey_of(&enc_secret(1));
    let address = joined(&log, 1);
    let mut rng = TestRng::new("wiped");

    let (sealed, found) = freed_with(secret.as_bytes(), || {
        seal(&to_enc, &address, None, &p, &mut rng)
    });
    assert!(sealed.is_ok());
    assert!(!found, "seal: a freed block holds the master secret");

    let (checked, found) = freed_with(secret.as_bytes(), || {
        check_payload(&p, &p.to, &log.chain, LINK_NOW)
    });
    assert_eq!(checked, Ok(Accept::KeepMaster { index: log.n }));
    assert!(
        !found,
        "check_payload: a freed block holds the master secret"
    );

    p.sent_at = UNSAFE_TIME;
    let (refused, found) = freed_with(secret.as_bytes(), || {
        seal(&to_enc, &address, None, &p, &mut rng)
    });
    assert!(refused.is_err());
    assert!(
        !found,
        "refused seal: a freed block holds the master secret"
    );
}

#[test]
fn sealing_a_record_leaves_no_copy_of_its_plaintext() {
    let log = devices_log();
    let mut record = record_fixture();
    record.devices.get_mut("d1").unwrap().name = "a name only here".into();
    let mut rng = TestRng::new("wiped");
    let mut seal = |record: &_| {
        freed_with(b"a name only here", || {
            seal_record(&log.chain, 1, record, None, &dev(1), &mut rng)
        })
    };

    let (sealed, found) = seal(&record);
    assert!(sealed.is_ok());
    assert!(!found, "a freed block holds the record's plaintext");

    // `wordsCheckedAt` sorts after `devices`: the name comes before the refused number.
    record.words_checked_at = Some(UNSAFE_TIME);
    let (refused, found) = seal(&record);
    assert!(refused.is_err());
    assert!(
        !found,
        "refused: a freed block holds the record's plaintext"
    );
}
