//! What an export costs in memory while it is read and encoded (`src/hosting/export.rs`
//! `ExportBuild`, `src/hosting/transfer.rs` `encode` and `EXPORT_WORKING_BYTES`): the peak live
//! heap of the real build and encode path, measured with a counting allocator, against the
//! working set the host reserves for one export. The limit is scaled down from
//! `MAX_EXPORT_BYTES` to 16 MiB; the working set follows the same rule. Run with `--nocapture`
//! to see the numbers.
//!
//! One test in this binary: the allocator counts every thread.

use std::alloc::{GlobalAlloc, Layout, System};
use std::sync::atomic::{AtomicIsize, Ordering};

use base64::engine::general_purpose::STANDARD;
use base64::Engine;
use rust_executor::hosting::export::ExportBuild;
use rust_executor::hosting::transfer::{
    encode, CHUNK_BYTES, EXPORT_WORKING_BYTES, MAX_EXPORT_BYTES,
};
use rust_executor::types::{
    DecoratedLinkExpression, ExpressionProof, Link, LinkExpression, LinkStatus,
};
use sha2::{Digest, Sha256};

struct Counting;

static LIVE: AtomicIsize = AtomicIsize::new(0);
static PEAK: AtomicIsize = AtomicIsize::new(0);

fn grew(by: isize) {
    let now = LIVE.fetch_add(by, Ordering::SeqCst) + by;
    PEAK.fetch_max(now, Ordering::SeqCst);
}

unsafe impl GlobalAlloc for Counting {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        grew(layout.size() as isize);
        unsafe { System.alloc(layout) }
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        LIVE.fetch_sub(layout.size() as isize, Ordering::SeqCst);
        unsafe { System.dealloc(ptr, layout) }
    }

    unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
        // A move holds the old block beside the new one: count the new block first.
        grew(new_size as isize);
        let moved = unsafe { System.realloc(ptr, layout, new_size) };
        LIVE.fetch_sub(layout.size() as isize, Ordering::SeqCst);
        moved
    }
}

#[global_allocator]
static ALLOCATOR: Counting = Counting;

/// Link `n` as the store yields it: its author, key, target and signature are base64 hash
/// text, the text that gzip shrinks least, so the gzip output is near its largest.
fn link(n: u64) -> DecoratedLinkExpression {
    let hash = |label: &str| STANDARD.encode(Sha256::digest(format!("{label} {n}").as_bytes()));
    DecoratedLinkExpression::from((
        LinkExpression {
            author: format!("did:key:z{}", hash("author")),
            timestamp: format!("2026-01-02T03:{:02}:{:02}.000Z", (n / 60) % 60, n % 60),
            data: Link {
                source: "ad4m://self".into(),
                predicate: Some("sioc://likes".into()),
                target: format!("literal://string:{}{}", hash("a"), hash("b")),
            },
            proof: ExpressionProof {
                key: format!("did:key:z{}#key", hash("author")),
                signature: format!("{}{}", hash("s"), hash("t")),
                anchor: Some(n),
            },
            status: Some(LinkStatus::Shared),
        },
        LinkStatus::Shared,
    ))
}

#[test]
fn an_export_at_its_limit_stays_within_its_working_set() {
    const {
        assert!(EXPORT_WORKING_BYTES == 2 * MAX_EXPORT_BYTES + 2 * CHUNK_BYTES as u64);
    }
    let max: u64 = 16 << 20;
    let working = 2 * max + 2 * CHUNK_BYTES as u64;

    let base = LIVE.load(Ordering::SeqCst);
    PEAK.store(base, Ordering::SeqCst);
    // The read: links one at a time, 1,000 to a perspective, until the build refuses one.
    let mut build = ExportBuild::new(max);
    let mut n = 0u64;
    'read: for p in 0.. {
        if build
            .perspective(&format!("perspective-{p}"), Some("notes".into()), None)
            .is_err()
        {
            break;
        }
        for _ in 0..1000 {
            let one = link(n);
            n += 1;
            if build.link(&one).is_err() {
                break 'read;
            }
        }
    }
    let file = build.finish(
        "did:key:zExecutor",
        None,
        "did:key:zDevice",
        "2026-01-02T00:00:00Z".into(),
    );
    let read_peak = (PEAK.load(Ordering::SeqCst) - base) as u64;
    let json = serde_json::to_vec(&file).unwrap().len() as u64;
    // That measuring copy is not part of the path: the count goes on from after it.
    PEAK.store(LIVE.load(Ordering::SeqCst), Ordering::SeqCst);
    let gzip = encode(&file, max).unwrap();
    drop(file);
    let peak = ((PEAK.load(Ordering::SeqCst) - base) as u64).max(read_peak);
    let kept = (LIVE.load(Ordering::SeqCst) - base) as u64;

    println!(
        "links {n}, JSON {json} B, records {read_peak} B of {max} B charged, peak {peak} B, working set {working} B ({:.2} of it), kept {kept} B, charged {} B",
        peak as f64 / working as f64,
        gzip.held()
    );
    assert!(json <= max, "the file's JSON is within the limit");
    // The records' real heap stays within what the build charged for them (one link in hand).
    assert!(
        read_peak <= max + CHUNK_BYTES as u64,
        "records {read_peak}, limit {max}"
    );
    assert!(
        peak <= working,
        "peak {peak} passes the working set {working}"
    );
    // The kept file is charged at the heap it holds (plus its list of pieces).
    assert!(kept >= gzip.held());
    assert!(
        kept - gzip.held() <= 4096,
        "kept {kept}, charged {}",
        gzip.held()
    );
}
