//! Keys, hashes and timestamps of the scope index.

use super::*;

const T_LATE_NS: u64 = 1_790_000_000_000_000_000;

#[test]
fn entry_keys_group_by_scope_and_sort_by_time_then_name() {
    let a = Scope::Class { class: "A".into() }.id();
    let b = Scope::Class { class: "B".into() }.id();
    let (lo, hi) = if a < b { (a, b) } else { (b, a) };
    let k1 = entry_key(lo, 5, "b");
    let k2 = entry_key(lo, 5, "c");
    let k3 = entry_key(lo, 6, "a");
    let k4 = entry_key(hi, 0, "a");
    assert!(
        k1 < k2 && k2 < k3 && k3 < k4,
        "a scope's entries are contiguous: time ascending, ties by name"
    );
    assert!(k1.starts_with(&entry_prefix(lo)) && k3 < prefix_end(&entry_prefix(lo)));
    assert!(k4 >= prefix_end(&entry_prefix(lo)));
    assert_eq!(entry_key(lo, 0, "").len(), 25);
    assert_eq!(record_key(&member_hash("m"), &class_hash("A")).len(), 33);
    assert_eq!(count_key(lo).len(), 17);
}

#[test]
fn prefix_end_is_the_next_prefix() {
    assert_eq!(prefix_end(&[1, 2, 3]), vec![1, 2, 4]);
    assert_eq!(prefix_end(&[1, 0xff]), vec![2]);
    assert_eq!(prefix_end(&[0xff, 0xff]), Vec::<u8>::new());
}

#[test]
fn scope_hashes_keep_their_parts_apart() {
    let under = |c: &str, p: &str, r: &str| {
        Scope::Under {
            class: c.into(),
            parent: p.into(),
            relation: r.into(),
        }
        .id()
    };
    let links = |s: &str, p: &str| {
        Scope::Links {
            source: s.into(),
            predicate: p.into(),
        }
        .id()
    };
    assert_ne!(under("ab", "c", "d"), under("a", "bc", "d"));
    assert_ne!(under("a", "b", "cd"), under("a", "bc", "d"));
    assert_ne!(links("ab", "c"), links("a", "bc"));
    assert_ne!(
        Scope::Class { class: "x".into() }.id(),
        under("x", "", ""),
        "a class scope is not an Under scope"
    );
    assert_ne!(
        links("x", ""),
        Scope::Class { class: "x".into() }.id(),
        "a link scope is not a class scope"
    );
    let class = Scope::Class { class: "x".into() };
    assert_ne!(class.id(), class.noncanonical_id());
    assert_eq!(
        class.noncanonical_id(),
        Scope::Under {
            class: "x".into(),
            parent: "p".into(),
            relation: "r".into()
        }
        .noncanonical_id(),
        "a class and its Under scopes count their non-canonical members together"
    );
    assert_eq!(under("a", "b", "c"), under("a", "b", "c"));
}

#[test]
fn times_are_exact_to_the_nanosecond() {
    assert_eq!(
        parse_time_ns("2026-09-23T12:00:00.123Z"),
        Some(1_790_164_800_123_000_000)
    );
    assert_eq!(
        parse_time_ns("2026-09-23T12:00:00.123456789Z"),
        Some(1_790_164_800_123_456_789)
    );
    // Another RFC 3339 form of one instant gives the same time.
    assert_eq!(
        parse_time_ns("2026-09-23T14:00:00.000+02:00"),
        parse_time_ns("2026-09-23T12:00:00Z")
    );
    assert_eq!(parse_time_ns("1970-01-01T00:00:00Z"), Some(0));
}

#[test]
fn times_that_are_no_instant_have_no_key() {
    assert_eq!(parse_time_ns("yesterday"), None);
    assert_eq!(
        parse_time_ns("2016-12-31T23:59:60.900Z"),
        None,
        "a leap second is left to SPARQL"
    );
    assert_eq!(parse_time_ns(""), None);
    assert_eq!(parse_time_ns("1969-12-31T23:59:59.000Z"), None);
    assert_eq!(
        parse_time_ns("3000-01-01T00:00:00.000Z"),
        None,
        "past the year 2262 the nanoseconds do not fit"
    );
}

#[test]
fn time_keys_sort_as_their_times() {
    let times = [
        0u64,
        1,
        999_999,
        1_000_000,
        T_LATE_NS,
        T_LATE_NS + 1,
        u64::MAX,
    ];
    let id = Scope::Class { class: "A".into() }.id();
    let keys: Vec<Vec<u8>> = times.iter().map(|t| entry_key(id, *t, "m")).collect();
    for pair in keys.windows(2) {
        assert!(pair[0] < pair[1], "big-endian keys sort as the times do");
    }
}
