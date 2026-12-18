//! The web executor's link rows (`Ad4mDb::apply_link_rows`, `Ad4mDb::get_link_rows`).

use super::*;
use crate::types::{ExpressionProof, Link, LinkExpression, LinkStatus};

fn link() -> LinkExpression {
    LinkExpression {
        data: Link {
            source: "ad4m://source".to_string(),
            target: "ad4m://target".to_string(),
            predicate: Some("ad4m://predicate".to_string()),
        },
        proof: ExpressionProof {
            signature: "signature".to_string(),
            key: "key".to_string(),
            anchor: None,
        },
        author: "did:test:key".to_string(),
        timestamp: chrono::Utc::now().to_rfc3339(),
        status: Some(LinkStatus::Shared),
    }
}

/// A link row keeps the verdict it was written with — `<stored>@<verifier version>` —
/// so the web executor's rebuild can tell a verdict this judge wrote from a missing or
/// stale one and judge only those again.
///
/// Turns red on: `insert_link_row` not writing `verdict` (reads back `None`) or
/// `get_link_rows` not selecting it.
#[test]
fn a_link_row_reads_back_the_verdict_it_was_written_with() {
    let db = Ad4mDb::new(":memory:").unwrap();
    let link = link();
    let write = |verdict: Option<&str>| LinkRow {
        link: link.clone(),
        target_key: link.data.target.clone(),
        own: true,
        verdict: verdict.map(str::to_string),
    };
    db.apply_link_rows("p1", &[], &[write(Some("valid@1"))])
        .unwrap();
    assert_eq!(
        db.get_link_rows("p1").unwrap()[0].verdict.as_deref(),
        Some("valid@1")
    );
    // A row rewritten without a verdict keeps none (not the stale one).
    db.apply_link_rows("p1", &[], &[write(None)]).unwrap();
    assert_eq!(db.get_link_rows("p1").unwrap()[0].verdict, None);
}
