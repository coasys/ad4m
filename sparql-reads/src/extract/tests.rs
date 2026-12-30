use super::*;
use crate::{Facts, ReadPattern, ReadSet};
use oxrdf::Quad;

const PREFIX: &str = "PREFIX : <urn:t#> ";

fn query(q: &str) -> Query {
    spargebra::SparqlParser::new()
        .parse_query(&format!("{PREFIX}{q}"))
        .unwrap()
}

fn n(local: &str) -> NamedNode {
    NamedNode::new(format!("urn:t#{local}")).unwrap()
}

fn scope(pairs: &[(&str, &str)]) -> Vec<(Variable, Term)> {
    pairs
        .iter()
        .map(|(v, t)| (Variable::new(*v).unwrap(), Term::from(n(t))))
        .collect()
}

/// The resolved patterns of `q`, in a fixed order.
fn resolved(q: &str, s: &[(&str, &str)]) -> Vec<ReadPattern> {
    let mut v: Vec<ReadPattern> = extract(&query(q))
        .templates
        .iter()
        .map(|t| t.resolve(&scope(s)))
        .collect();
    v.sort_by_key(|p| format!("{p:?}"));
    v
}

/// The same without the guards.
fn shapes(q: &str, s: &[(&str, &str)]) -> Vec<ReadPattern> {
    resolved(q, s)
        .into_iter()
        .map(|p| ReadPattern {
            guards: Vec::new(),
            ..p
        })
        .collect()
}

fn pat(s: Option<&str>, p: Option<&str>) -> ReadPattern {
    ReadPattern {
        s: s.map(|s| n(s).into()),
        p: p.map(n),
        g: Some(GraphName::DefaultGraph),
        ..Default::default()
    }
}

/// A dataset of default-graph triples, answering the guards.
#[derive(Default)]
struct Data(Vec<(&'static str, &'static str, &'static str)>);

impl Facts for Data {
    fn neighbours(
        &self,
        term: &Term,
        predicate: &NamedNode,
        outgoing: bool,
        graph: &GraphName,
    ) -> Option<Vec<Term>> {
        if !graph.is_default_graph() {
            return None;
        }
        Some(
            self.0
                .iter()
                .filter(|(s, p, o)| {
                    n(p) == *predicate && Term::from(n(if outgoing { s } else { o })) == *term
                })
                .map(|(s, _, o)| Term::from(n(if outgoing { o } else { s })))
                .collect(),
        )
    }
}

fn wakes(q: &str, data: &Data, written: (&str, &str, &str)) -> bool {
    let mut set = ReadSet::default();
    for t in extract(&query(q)).templates {
        set.insert(t.resolve(&[]));
    }
    let (s, p, o) = written;
    set.matches(&Quad::new(n(s), n(p), n(o), GraphName::DefaultGraph), data)
}

#[test]
fn scope_pins_the_subject() {
    let got = resolved("SELECT ?d WHERE { ?t :done ?d }", &[("t", "t1")]);
    assert_eq!(got, vec![pat(Some("t1"), Some("done"))]);
    let got = resolved("SELECT ?d WHERE { ?t :done ?d }", &[]);
    assert_eq!(got, vec![pat(None, Some("done"))]);
}

#[test]
fn optional_right_pins_only_what_the_left_binds() {
    let q = "SELECT ?a ?b WHERE { ?t :a ?a OPTIONAL { ?t :b ?b } }";
    let got = resolved(q, &[("t", "t1")]);
    assert_eq!(
        got,
        vec![pat(Some("t1"), Some("a")), pat(Some("t1"), Some("b"))]
    );
    // The left side does not bind `?u`. The right side must read every `:b`
    // triple: a `:b` of another subject would extend a left solution.
    let q = "SELECT ?a ?b WHERE { ?t :a ?a OPTIONAL { ?u :b ?b } }";
    let got = resolved(q, &[("u", "t1")]);
    assert_eq!(got, vec![pat(None, Some("a")), pat(None, Some("b"))]);
}

#[test]
fn exists_and_minus_are_covered() {
    let q = "SELECT ?t WHERE { ?t :a ?x FILTER NOT EXISTS { ?t :gone ?g } }";
    let got = resolved(q, &[("t", "t1")]);
    assert_eq!(
        got,
        vec![pat(Some("t1"), Some("a")), pat(Some("t1"), Some("gone"))]
    );
    let q = "SELECT ?t WHERE { ?t :a ?x MINUS { ?t :hidden ?h } }";
    let got = resolved(q, &[("t", "t1")]);
    assert_eq!(
        got,
        vec![pat(Some("t1"), Some("a")), pat(Some("t1"), Some("hidden"))]
    );
}

#[test]
fn subselect_and_group_unpin_hidden_variables() {
    // The inner `?t` is not the `?t` of the scope, because the sub-select does
    // not project it.
    let q = "SELECT ?c WHERE { { SELECT (COUNT(*) AS ?c) WHERE { ?t :done ?d } } }";
    let got = resolved(q, &[("t", "t1")]);
    assert_eq!(got, vec![pat(None, Some("done"))]);
    // A group variable stays pinned.
    let q = "SELECT ?t (COUNT(?d) AS ?c) WHERE { ?t :done ?d } GROUP BY ?t";
    let got = resolved(q, &[("t", "t1")]);
    assert_eq!(got, vec![pat(Some("t1"), Some("done"))]);
}

#[test]
fn paths_name_their_predicates() {
    let got = shapes("SELECT ?x WHERE { ?t :a/:b* ?x }", &[("t", "t1")]);
    // The parser splits `:a/:b*` into a triple pattern (pinned) and a path
    // (any subject).
    assert_eq!(got, vec![pat(None, Some("b")), pat(Some("t1"), Some("a"))]);
    let got = resolved("SELECT ?x WHERE { ?t !:a ?x }", &[]);
    assert_eq!(got, vec![ReadPattern::open()]);
}

#[test]
fn a_path_of_length_zero_between_two_free_variables_reads_everything() {
    let got = resolved("SELECT * WHERE { ?s :p* ?o }", &[]);
    assert_eq!(got, vec![ReadPattern::open()]);
    // From a constant, only the predicate changes the answer.
    let got = resolved("SELECT * WHERE { :a :p* ?o }", &[]);
    assert_eq!(got, vec![pat(None, Some("p"))]);
}

#[test]
fn graph_clause_sets_the_graph() {
    let got = resolved("SELECT ?x WHERE { GRAPH :g { :s :p ?x } }", &[]);
    assert_eq!(got[0].g, Some(GraphName::NamedNode(n("g"))));
}

/// Returns `true` when the pattern takes every triple of its graph.
fn any_triple(p: &ReadPattern) -> bool {
    p.s.is_none() && p.p.is_none() && p.o.is_none() && p.guards.is_empty()
}

#[test]
fn what_can_read_anything_is_open() {
    for q in [
        "SELECT ?x WHERE { GRAPH ?g { :s :p ?x } }",
        "DESCRIBE :s",
        "SELECT * WHERE { SERVICE <urn:remote> { ?s :p ?o } }",
        "SELECT * FROM <urn:g> WHERE { :s :p ?o }",
        "SELECT * WHERE { ?s ?p ?o }",
    ] {
        let got = resolved(q, &[]);
        assert!(got.iter().any(any_triple), "{q}: {got:?}");
    }
    for q in [
        "SELECT * WHERE { :s ?p ?o }",
        "SELECT * WHERE { ?s ?p :o }",
        "SELECT * WHERE { VALUES ?s { :a } ?s ?p ?o }",
        "SELECT * WHERE { :c :has ?s . ?s ?p ?o }",
    ] {
        let got = resolved(q, &[]);
        assert!(!got.iter().any(any_triple), "{q}: {got:?}");
    }
}

#[test]
fn matching_checks_every_position() {
    let quad = Quad::new(n("s"), n("p"), n("o"), GraphName::DefaultGraph);
    let any = ReadPattern::open();
    assert!(any.matches(&quad));
    assert!(pat(Some("s"), Some("p")).matches(&quad));
    assert!(!pat(Some("x"), Some("p")).matches(&quad));
    assert!(!pat(Some("s"), Some("q")).matches(&quad));
    let other_graph = ReadPattern {
        g: Some(GraphName::NamedNode(n("g"))),
        ..any.clone()
    };
    assert!(!other_graph.matches(&quad));
    let by_object = ReadPattern {
        o: Some(n("o2").into()),
        ..any
    };
    assert!(!by_object.matches(&quad));
}

/// Two channels with one message each.
fn channels() -> Data {
    Data(vec![
        ("a", "has", "m1"),
        ("b", "has", "m2"),
        ("m1", "body", "x"),
        ("m2", "body", "x"),
        ("m1", "reaction", "r1"),
        ("m2", "reaction", "r2"),
    ])
}

#[test]
fn a_query_of_one_channel_does_not_read_another_channel() {
    for q in [
        "SELECT * WHERE { :a :has ?m . ?m :body ?b }",
        "SELECT * WHERE { ?m a :Message . :a :has ?m . ?m :body ?b }",
        "SELECT * WHERE { :a :has ?m OPTIONAL { ?m :body ?b } }",
        "SELECT * WHERE { :a :has ?m FILTER NOT EXISTS { ?m :body ?hidden } }",
        "SELECT * WHERE { { :a :has ?m } UNION { :a :pinned ?m } ?m :body ?b }",
        "SELECT * WHERE { { SELECT ?m WHERE { :a :has ?m } LIMIT 10 } ?m :body ?b }",
        "SELECT * WHERE { VALUES ?c { :a } ?c :has ?m . ?m :body ?b }",
        "SELECT * WHERE { VALUES ?c { :a } LATERAL { SELECT ?c ?m WHERE { ?c :has ?m . ?m :body ?b } LIMIT 5 } }",
        "SELECT * WHERE { :a :has ?m . ?m ?p ?o }",
    ] {
        assert!(wakes(q, &channels(), ("m1", "body", "y")), "A: {q}");
        assert!(!wakes(q, &channels(), ("m2", "body", "y")), "B: {q}");
        assert!(!wakes(q, &channels(), ("b", "has", "m3")), "B has: {q}");
    }
}

#[test]
fn a_guard_follows_a_chain_of_links() {
    let q = "SELECT * WHERE { :a :has ?m . ?m :reaction ?r . ?r :emoji ?e }";
    assert!(wakes(q, &channels(), ("r1", "emoji", "ok")));
    assert!(!wakes(q, &channels(), ("r2", "emoji", "ok")));
}

#[test]
fn removing_what_a_guard_needs_matches_the_pattern_that_gave_it() {
    // After the write `m1` is gone from the channel, so the guard on its body
    // fails. The removed link itself must still match.
    let q = "SELECT * WHERE { ?m a :Message . :a :has ?m . ?m :body ?b }";
    let after = Data::default();
    assert!(!wakes(q, &after, ("m1", "body", "x")));
    assert!(wakes(q, &after, ("a", "has", "m1")));
    // Two patterns that tie each other's variable down: one of them stays
    // unguarded, so removing both links at once still matches.
    let q = "SELECT * WHERE { ?x :p ?y . ?x :kind :k . ?y :of :o }";
    assert!(
        wakes(q, &Data::default(), ("x1", "kind", "k"))
            || wakes(q, &Data::default(), ("y1", "of", "o"))
    );
}

#[test]
fn a_sub_select_with_a_limit_takes_no_guard_from_outside() {
    // Which `?m` the sub-select picks depends on every message.
    let q =
        "SELECT * WHERE { :a :has ?m . { SELECT ?m WHERE { ?m :rank ?r } ORDER BY ?r LIMIT 1 } }";
    assert!(wakes(q, &channels(), ("m2", "rank", "r")));
}

#[test]
fn a_sub_select_reads_under_the_guards_of_the_group_it_joins() {
    // Only the rows of channel `a` survive the join, so the sub-select cannot
    // change the answer through `m2`.
    for q in [
        "SELECT * WHERE { :a :has ?m . { SELECT ?m ?r WHERE { ?m :reaction ?r } } }",
        "SELECT * WHERE { { SELECT ?m ?r WHERE { ?m :reaction ?r } } :a :has ?m }",
        "SELECT * WHERE { :a :has ?m . OPTIONAL { SELECT ?m (COUNT(?r) AS ?c) WHERE { ?m :reaction ?r } GROUP BY ?m } }",
    ] {
        assert!(wakes(q, &channels(), ("m1", "reaction", "r3")), "A: {q}");
        assert!(!wakes(q, &channels(), ("m2", "reaction", "r3")), "B: {q}");
    }
    // A sub-select that does not project `?m` counts every reaction.
    let q =
        "SELECT * WHERE { :a :has ?m . { SELECT (COUNT(?r) AS ?c) WHERE { ?m :reaction ?r } } }";
    assert!(wakes(q, &channels(), ("m2", "reaction", "r3")));
}

#[test]
fn a_union_of_types_guards_what_comes_after_it() {
    let data = Data(vec![("p1", "kind", "post"), ("c1", "kind", "comment")]);
    for q in [
        "SELECT * WHERE { { ?s :kind :post } UNION { ?s :kind :note } ?s :body ?b }",
        "SELECT * WHERE { { SELECT ?s WHERE { { ?s :kind :post } UNION { ?s :kind :note } } GROUP BY ?s } LATERAL { { ?s :body ?b } UNION { ?s :title ?b } } }",
    ] {
        assert!(wakes(q, &data, ("p1", "body", "x")), "{q}");
        assert!(!wakes(q, &data, ("c1", "body", "x")), "{q}");
        // The type link itself is read without a guard.
        assert!(wakes(q, &Data::default(), ("p2", "kind", "note")), "{q}");
    }
}

#[test]
fn a_union_branch_without_a_guard_leaves_the_variable_free() {
    let q = "SELECT * WHERE { { :a :has ?m } UNION { ?m :pinned ?p } ?m :body ?b }";
    assert!(wakes(q, &channels(), ("m2", "body", "y")));
}

#[test]
fn values_guard_the_subject_and_the_predicate() {
    let q = "SELECT * WHERE { VALUES ?s { :m1 } VALUES ?p { :body } ?s ?p ?o }";
    assert!(wakes(q, &channels(), ("m1", "body", "y")));
    assert!(!wakes(q, &channels(), ("m1", "other", "y")));
    assert!(!wakes(q, &channels(), ("m2", "body", "y")));
}

#[test]
fn a_quoted_triple_keeps_its_slots_and_guards() {
    let found = extract(&query(
        "SELECT * WHERE { :a :has ?m . ?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( ?m :body ?b )>> }",
    ));
    let quoted = found
        .templates
        .iter()
        .find_map(|t| t.quoted.as_deref())
        .expect("a quoted template");
    assert_eq!(quoted.p, Slot::Is(Term::from(n("body"))));
    assert!(matches!(
        quoted.guards.as_slice(),
        [(Position::Subject, Guard::Linked { .. })]
    ));
}

#[test]
fn a_template_knows_what_the_query_requires_of_its_subject() {
    let found = extract(&query(
        "SELECT * WHERE { { ?r :reifies ?x . ?r :a ?y } UNION { ?r :reifies ?z } OPTIONAL { ?r :fact ?f } }",
    ));
    let fact = found
        .templates
        .iter()
        .find(|t| t.p == Slot::Is(Term::from(n("fact"))))
        .unwrap();
    assert!(fact.subject_requires.contains(&n("reifies")));
    assert!(!fact.subject_requires.contains(&n("a")), "only one branch");
    // A branch that does not require it leaves the subject without.
    let found = extract(&query(
        "SELECT * WHERE { { ?r :reifies ?x } UNION { ?r :fact ?f } }",
    ));
    assert!(found
        .templates
        .iter()
        .filter(|t| t.p == Slot::Is(Term::from(n("fact"))))
        .all(|t| !t.subject_requires.contains(&n("reifies"))));
}

#[test]
fn a_link_the_caller_cannot_look_up_guards_nothing() {
    let q = query("SELECT * WHERE { :a :has ?m . ?m :body ?b }");
    let found = extract_with(&q, &|p, _| *p != n("has"));
    assert!(found.templates.iter().all(|t| t.guards.is_empty()));
}

#[test]
fn a_filter_that_ties_a_variable_to_a_term_guards_it() {
    let data = Data(vec![("m1", "type", "post"), ("c1", "type", "comment")]);
    let q = "SELECT ?s ?b WHERE { ?s :type ?k . FILTER(sameTerm(?k, :post)) ?s :body ?b }";
    assert!(wakes(q, &data, ("m2", "type", "post")));
    assert!(wakes(q, &data, ("m1", "body", "x")));
    assert!(!wakes(q, &data, ("c2", "type", "comment")));
    assert!(!wakes(q, &data, ("c1", "body", "x")));
    // `&&` ties each side; `=` ties to an IRI as `sameTerm` does.
    let q = "SELECT ?s WHERE { ?s :type ?k . ?s :a ?x FILTER(?k = :post && sameTerm(?x, :y)) }";
    assert!(wakes(q, &data, ("m2", "type", "post")));
    assert!(!wakes(q, &data, ("c2", "type", "comment")));
    assert!(!wakes(q, &data, ("m1", "a", "z")));
    // An `||` ties neither side, nor does a filter inside an `OPTIONAL` tie
    // the group around it.
    let q = "SELECT ?s WHERE { ?s :type ?k FILTER(sameTerm(?k, :post) || sameTerm(?k, :note)) }";
    assert!(wakes(q, &data, ("c2", "type", "comment")));
    let q = "SELECT ?s WHERE { ?s :type ?k OPTIONAL { ?s :a ?x FILTER(sameTerm(?k, :post)) } }";
    assert!(wakes(q, &data, ("c2", "type", "comment")));
}
