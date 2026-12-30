use super::*;
use crate::agent::signatures::TestSigner;
use crate::types::{Link, LinkStatus};

const TYPE: &str = "ad4m://type";
const MESSAGE: &str = "flux://message";
const HAS: &str = "ad4m://has_child";
const BODY: &str = "flux://body";

struct Fixture {
    store: SparqlStore,
    signer: TestSigner,
}

impl Fixture {
    fn new() -> Self {
        let store = SparqlStore::new(None).unwrap();
        Fixture {
            store,
            signer: TestSigner::generate(),
        }
    }

    fn link(&self, source: &str, predicate: &str, target: &str, local: bool) -> LinkExpression {
        let signed = self.signer.sign(
            Link {
                source: source.to_string(),
                predicate: Some(predicate.to_string()),
                target: target.to_string(),
            }
            .normalize(),
        );
        LinkExpression {
            author: signed.author,
            timestamp: signed.timestamp,
            data: signed.data,
            proof: signed.proof,
            status: Some(if local {
                LinkStatus::Local
            } else {
                LinkStatus::Shared
            }),
        }
    }

    /// Commit a link and say whether `reads` wakes for it, as the author sees the store.
    fn wakes_as(&self, reads: &ReadSet, link: LinkExpression) -> bool {
        self.store.add_link(&link).unwrap();
        let view = self.store.view_for(&self.signer.did);
        Written::new(&link, &self.store)
            .quads
            .iter()
            .any(|quad| reads.matches(quad, &view))
    }

    fn wakes(&self, reads: &ReadSet, source: &str, predicate: &str, target: &str) -> bool {
        self.wakes_as(reads, self.link(source, predicate, target, false))
    }

    /// A message `id` in `channel`.
    fn message(&self, channel: &str, id: &str) {
        for (s, p, o) in [(channel, HAS, id), (id, TYPE, MESSAGE), (id, BODY, "x:hi")] {
            self.store.add_link(&self.link(s, p, o, false)).unwrap();
        }
    }
}

fn reads(query: &str) -> ReadSet {
    read_set(&[query])
}

fn is_open(set: &ReadSet) -> bool {
    set.iter().any(|p| *p == ReadPattern::open())
}

#[test]
fn a_reifier_pattern_reads_its_link() {
    let f = Fixture::new();
    let set = reads(&format!(
        "SELECT ?m ?a ?t WHERE {{ ?r <{RDF_REIFIES}> <<( <x:a> <{HAS}> ?m )>> ; \
         <ad4m://ontology/author> ?a ; <ad4m://ontology/timestamp> ?t . }}"
    ));
    assert!(!is_open(&set), "{set:?}");
    assert!(f.wakes(&set, "x:a", HAS, "x:m1"));
    assert!(!f.wakes(&set, "x:b", HAS, "x:m2"));
    assert!(!f.wakes(&set, "x:a", BODY, "x:hi"));
}

#[test]
fn facts_about_a_link_no_pattern_names_read_everything() {
    for query in [
        "SELECT ?r WHERE { ?r <ad4m://ontology/author> <did:key:z> }",
        "SELECT ?p ?o WHERE { <link:abc> ?p ?o }",
        "SELECT ?r ?t WHERE { ?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> ?t }",
    ] {
        assert!(is_open(&reads(query)), "{query}");
    }
}

/// A variable predicate also reads the facts on reifiers. An object that is an IRI matches
/// the author fact that a write carries; an object that may be a literal reads every write.
#[test]
fn a_variable_predicate_reads_the_facts_about_a_link() {
    let f = Fixture::new();
    let by_author = reads(&format!("SELECT ?r WHERE {{ ?r ?p <{}> }}", f.signer.did));
    assert!(!is_open(&by_author), "{by_author:?}");
    assert!(f.wakes(&by_author, "x:a", BODY, "x:other"));
    let by_stranger = reads("SELECT ?r WHERE { ?r ?p <did:key:zStranger> }");
    assert!(!f.wakes(&by_stranger, "x:a", BODY, "x:other"));
    for query in [
        "SELECT ?r WHERE { ?r ?p \"shared\" }",
        "SELECT ?r WHERE { VALUES ?o { \"valid\" } ?r ?p ?o }",
    ] {
        assert!(is_open(&reads(query)), "{query}");
    }
    // A subject that the query fixes is no reifier.
    assert!(!is_open(&reads("SELECT ?p WHERE { <x:a> ?p \"hi\" }")));
}

#[test]
fn a_write_in_another_channel_does_not_wake_a_channel_query() {
    let f = Fixture::new();
    f.message("x:a", "x:m1");
    f.message("x:b", "x:m2");
    let set = reads(&format!(
        "SELECT ?m ?body ?author WHERE {{ <x:a> <{HAS}> ?m . ?m <{BODY}> ?body . \
         ?r <{RDF_REIFIES}> <<( ?m <{BODY}> ?body )>> ; <ad4m://ontology/author> ?author . }}"
    ));
    assert!(!f.wakes(&set, "x:m2", BODY, "x:in-b"));
    assert!(f.wakes(&set, "x:m1", BODY, "x:in-a"));
    assert!(!f.wakes(&set, "x:b", HAS, "x:m3"));
    assert!(f.wakes(&set, "x:a", HAS, "x:m4"));
}

/// A class's membership test reads its flag link where it lies: in the default graph, or in the
/// view graph of a `linkStatus: local` read, which a shared and a `Local` write both reach.
#[test]
fn a_membership_test_reads_the_flag_link_of_the_class() {
    let f = Fixture::new();
    for graph in [None, Some(VIEW_LINKS_GRAPH)] {
        let flag = format!("?s <{TYPE}> <{MESSAGE}>");
        let pattern = match graph {
            Some(g) => format!("GRAPH <{g}> {{ {flag} }}"),
            None => flag,
        };
        let set = reads(&format!("SELECT ?s WHERE {{ {pattern} }}"));
        assert!(!is_open(&set), "{set:?}");
        assert!(f.wakes(&set, "x:m1", TYPE, MESSAGE), "{graph:?}");
        assert!(
            f.wakes_as(&set, f.link("x:m2", TYPE, MESSAGE, true)),
            "{graph:?}"
        );
        assert!(!f.wakes(&set, "x:m1", TYPE, "flux://channel"), "{graph:?}");
        assert!(!f.wakes(&set, "x:m1", BODY, "x:hi"), "{graph:?}");
    }
    let one = reads(&format!("ASK {{ <x:m1> <{TYPE}> <{MESSAGE}> }}"));
    assert!(f.wakes(&one, "x:m1", TYPE, MESSAGE));
    assert!(!f.wakes(&one, "x:m2", TYPE, MESSAGE));
}

/// The members of a class in one channel, the membership test in the view graph: a write on a
/// member of another channel does not wake the query, one on a member of this channel does.
#[test]
fn typed_members_of_a_channel_wake_for_that_channel_alone() {
    let f = Fixture::new();
    f.message("x:a", "x:m1");
    f.message("x:b", "x:m2");
    let set = reads(&format!(
        "SELECT ?m ?body WHERE {{ <x:a> <{HAS}> ?m . \
         GRAPH <{VIEW_LINKS_GRAPH}> {{ ?m <{TYPE}> <{MESSAGE}> }} ?m <{BODY}> ?body }}"
    ));
    assert!(!is_open(&set), "{set:?}");
    assert!(!f.wakes(&set, "x:m2", BODY, "x:in-b"));
    assert!(!f.wakes(&set, "x:m2", TYPE, MESSAGE));
    assert!(!f.wakes(&set, "x:m1", TYPE, "flux://Other"));
    assert!(f.wakes(&set, "x:m1", BODY, "x:in-a"));
    assert!(f.wakes(&set, "x:m1", TYPE, MESSAGE));
}

#[test]
fn the_local_graph_reads_local_links_alone() {
    let f = Fixture::new();
    let set = reads(&format!(
        "SELECT ?s WHERE {{ GRAPH <{LOCAL_LINKS_GRAPH}> {{ ?s <{HAS}> ?o }} }}"
    ));
    assert!(!is_open(&set), "{set:?}");
    assert!(!f.wakes(&set, "x:a", HAS, "x:shared"));
    assert!(f.wakes_as(&set, f.link("x:a", HAS, "x:local", true)));
}

#[test]
fn an_open_read_set_wakes_on_every_write() {
    let f = Fixture::new();
    for query in [
        "SELECT * WHERE { ?s ?p ?o }",
        "DESCRIBE <x:a>",
        "SELECT * WHERE { GRAPH ?g { ?s <x:p> ?o } }",
        "SELECT * WHERE { SERVICE <http://other/sparql> { ?s <x:p> ?o } }",
        "this is not sparql",
    ] {
        let set = reads(query);
        assert!(f.wakes(&set, "x:any", "x:thing", "x:at-all"), "{query}");
    }
}

#[test]
fn a_recording_handle_notes_the_queries_run_through_its_views() {
    let f = Fixture::new();
    let (handle, record) = f.store.recording();
    let stop = crate::perspectives::sparql_store::EvalStop::none();
    let view = handle.view_for(&f.signer.did);
    view.query(&stop, "SELECT ?o WHERE { <x:a> <x:p> ?o }")
        .unwrap();
    view.query(&stop, "SELECT ?o WHERE { <x:a> <x:p> ?o }")
        .unwrap();
    f.store
        .query(&stop, "SELECT ?o WHERE { <x:b> <x:p> ?o }")
        .unwrap();
    assert_eq!(record.queries(), ["SELECT ?o WHERE { <x:a> <x:p> ?o }"]);
}

/// A guard asks the store as it is after the write. The links of a record guard
/// each other, so the removal of all of them at once must still be seen: a
/// pattern is guarded only by patterns before it, never in a circle.
#[test]
fn removing_all_links_of_a_row_in_one_write_wakes_its_query() {
    for query in [
        format!("SELECT * WHERE {{ <x:a> <{HAS}> ?m . ?m <{BODY}> ?b }}"),
        format!("SELECT * WHERE {{ ?m <{TYPE}> <{MESSAGE}> . <x:a> <{HAS}> ?m . ?m <{BODY}> ?b }}"),
        format!(
            "SELECT * WHERE {{ <x:a> <{HAS}> ?m . \
             GRAPH <{VIEW_LINKS_GRAPH}> {{ ?m <{TYPE}> <{MESSAGE}> }} ?m <{BODY}> ?b }}"
        ),
    ] {
        let f = Fixture::new();
        let row: Vec<LinkExpression> = [
            ("x:a", HAS, "x:m1"),
            ("x:m1", TYPE, MESSAGE),
            ("x:m1", BODY, "x:hi"),
        ]
        .iter()
        .map(|(s, p, o)| f.link(s, p, o, false))
        .collect();
        for link in &row {
            f.store.add_link(link).unwrap();
        }
        let set = reads(&query);
        assert!(!is_open(&set), "{set:?}");
        f.store.apply_diff(&row, &[], &|_| true).unwrap();
        let view = f.store.view_for(&f.signer.did);
        assert!(
            row.iter()
                .flat_map(|link| Written::new(link, &f.store).quads)
                .any(|quad| set.matches(&quad, &view)),
            "{query}\n{set:?}"
        );
    }
}
