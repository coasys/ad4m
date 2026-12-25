//! Class membership of a read is the type index, and the index is the structural rule.
//!
//! A random store (valid, forged, Shared and Local links; concrete and abstract classes) is
//! read two ways: by a model query (membership is a triple on the index) and by an oracle
//! that applies the structural rule to the links in memory. The two must give the same ids for
//! every class and both guards. Half way, the classes are registered again with other rules,
//! and the two must agree again.

use super::test_helpers::{
    flag, prop, read_fixture, shape, signed_link, signed_link_by, StaticShapeResolver,
};
use super::types::{ModelQueryInput, ModelShape, OrderDirection};
use crate::perspectives::sparql_store::type_index::{ClassRule, TypeRules};
use crate::perspectives::sparql_store::SparqlStore;
use crate::perspectives::subject_classes_of::{class_rules, required_triples};
use crate::types::{LinkExpression, LinkStatus};
use std::collections::BTreeSet;

const KIND: &str = "ns://kind";
const FLAG: &str = "ns://flag";
const TEXT: &str = "ns://text";
const IMAGE: &str = "ns://image";

/// A fixed-seed generator, so a failure repeats.
pub(super) struct Rng(pub(super) u64);
impl Rng {
    fn next(&mut self) -> u64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0
    }
    pub(super) fn below(&mut self, n: u64) -> u64 {
        self.next() % n
    }
}

/// One generated link, kept for the oracle.
struct Fact {
    subject: String,
    predicate: &'static str,
    target: String,
    shared: bool,
    valid: bool,
}

fn class(name: &str) -> String {
    format!("ns://models/{name}")
}

fn required(name: &str, predicate: &str) -> super::types::ShapeProperty {
    let mut p = prop(name, predicate);
    p.is_required = true;
    p
}

/// The classes of one registration. `strict` makes Post require `text` as well.
fn shapes(strict: bool) -> Vec<ModelShape> {
    let mut post = vec![flag("kind", KIND, "ns://node")];
    if strict {
        post.push(required("text", TEXT));
    }
    vec![
        shape(&class("Post"), post),
        shape(
            &class("TextBlock"),
            vec![
                flag("flag", FLAG, "ns://text_block"),
                required("text", TEXT),
            ],
        ),
        shape(
            &class("ImagePost"),
            vec![
                flag("kind", KIND, "ns://node"),
                required("image", IMAGE),
                required("text", TEXT),
            ],
        ),
    ]
}

fn rules_of(shapes: &[ModelShape]) -> TypeRules {
    let mut rules = TypeRules::default();
    for shape in shapes {
        let mut rule = ClassRule {
            class: shape.target_class.clone(),
            flags: vec![],
            required: vec![],
            single: crate::perspectives::subject_classes_of::single_valued(shape),
        };
        for (predicate, value) in required_triples(shape).unwrap() {
            match value {
                Some(value) => rule.flags.push((predicate, value)),
                None => rule.required.push(predicate),
            }
        }
        rules.classes.push(rule);
    }
    // An abstract class: what has text, whichever concrete class it is.
    rules.abstracts.push((
        class("Textual"),
        vec![class("TextBlock"), class("ImagePost")],
    ));
    rules
}

/// The structural rule applied to the links in memory: the subjects of `class_iri` under one
/// guard (`shared_only` keeps `Shared` evidence only). A forged link is never evidence.
fn oracle(
    facts: &[Fact],
    shapes: &[ModelShape],
    class_iri: &str,
    shared_only: bool,
) -> BTreeSet<String> {
    let members = |shape: &ModelShape| -> BTreeSet<String> {
        let triples = required_triples(shape).unwrap();
        let subjects: BTreeSet<&str> = facts.iter().map(|f| f.subject.as_str()).collect();
        subjects
            .into_iter()
            .filter(|s| {
                triples.iter().all(|(predicate, value)| {
                    facts.iter().any(|f| {
                        f.subject == *s
                            && f.predicate == predicate
                            && f.valid
                            && (f.shared || !shared_only)
                            && value.as_ref().map_or(true, |v| &f.target == v)
                    })
                })
            })
            .map(str::to_string)
            .collect()
    };
    if class_iri == class("Textual") {
        return shapes
            .iter()
            .filter(|s| s.target_class != class("Post"))
            .flat_map(members)
            .collect();
    }
    members(shapes.iter().find(|s| s.target_class == class_iri).unwrap())
}

/// The ids a model query of `shape` returns under `status`: read as the author of the
/// links, or, for `Shared`, from the shared store alone.
async fn read(
    store: &SparqlStore,
    shape: &ModelShape,
    status: Option<LinkStatus>,
) -> BTreeSet<String> {
    let view = if status == Some(LinkStatus::Shared) {
        store.shared_only()
    } else {
        store.as_sole_private_owner()
    };
    // Ordered by a value, not by creation time: an abstract class has members on the index but
    // no `since`, which only a class with a rule of its own has.
    let query = ModelQueryInput {
        link_status: status,
        order: Some(vec![("id".to_string(), OrderDirection::ASC)]),
        ..Default::default()
    };
    read_fixture(&view, shape, &query, &StaticShapeResolver::new())
        .await
        .unwrap()
        .instances
        .iter()
        .filter_map(|i| i["id"].as_str().map(str::to_string))
        .collect()
}

async fn check(store: &SparqlStore, facts: &[Fact], registered: &[ModelShape], round: &str) {
    let mut every: Vec<ModelShape> = registered
        .iter()
        .map(|s| shape(&s.target_class, s.properties.clone()))
        .collect();
    every.push(shape(&class("Textual"), vec![required("text", TEXT)]));
    for shape in &every {
        for (status, shared_only) in [(None, false), (Some(LinkStatus::Shared), true)] {
            let want = oracle(facts, registered, &shape.target_class, shared_only);
            let got = read(store, shape, status.clone()).await;
            assert_eq!(
                got, want,
                "{round}: class {} under {status:?}",
                shape.target_class
            );
            assert!(
                !want.is_empty() || round.is_empty(),
                "{round}: {} has members",
                shape.target_class
            );
        }
    }
}

/// The one agent that writes every link: its `Local` links are in its private store.
fn author() -> &'static crate::agent::signatures::TestSigner {
    static AUTHOR: std::sync::OnceLock<crate::agent::signatures::TestSigner> =
        std::sync::OnceLock::new();
    AUTHOR.get_or_init(crate::agent::signatures::TestSigner::generate)
}

fn write(store: &SparqlStore, facts: &mut Vec<Fact>, rng: &mut Rng, tick: &mut u64, count: usize) {
    for _ in 0..count {
        let subject = format!("ns://s/{}", rng.below(40));
        let (predicate, target) = match rng.below(4) {
            0 => (KIND, "ns://node".to_string()),
            1 => (FLAG, "ns://text_block".to_string()),
            2 => (TEXT, format!("literal:string:t{}", rng.below(9))),
            _ => (IMAGE, format!("ns://img/{}", rng.below(5))),
        };
        // A wrong value for a flag, now and then: a link, and no evidence of the class.
        let target = if (predicate == KIND || predicate == FLAG) && rng.below(6) == 0 {
            "ns://other".to_string()
        } else {
            target
        };
        let shared = rng.below(2) == 0;
        let valid = rng.below(5) != 0;
        *tick += 1;
        let mut link: LinkExpression =
            signed_link_by(author(), &subject, predicate, &target, &tick.to_string());
        link.status = Some(if shared {
            LinkStatus::Shared
        } else {
            LinkStatus::Local
        });
        if !valid {
            // A forged link: the signature covers another target.
            link.data.target = format!("{}-forged", link.data.target);
        }
        store.add_link(&link).unwrap();
        facts.push(Fact {
            subject,
            predicate,
            target: link.data.target.clone(),
            shared,
            valid,
        });
    }
}

#[tokio::test]
async fn a_read_by_class_equals_the_structural_rule_on_a_random_store() {
    let store = SparqlStore::new(None).unwrap();
    let mut rng = Rng(0x9E37_79B9_7F4A_7C15);
    let mut facts: Vec<Fact> = Vec::new();
    let mut tick = 0u64;

    // The first registration, links written after it.
    let first = shapes(false);
    store.set_type_rules(rules_of(&first)).unwrap();
    write(&store, &mut facts, &mut rng, &mut tick, 300);
    check(&store, &facts, &first, "after the first registration").await;

    // The classes are registered again with another rule (Post needs text). The index
    // reclassifies every subject; more links follow.
    let second = shapes(true);
    store.set_type_rules(rules_of(&second)).unwrap();
    check(
        &store,
        &facts,
        &second,
        "after the classes were registered again",
    )
    .await;
    write(&store, &mut facts, &mut rng, &mut tick, 300);
    check(&store, &facts, &second, "after more links").await;
}

/// A flag value that is not an absolute IRI (`true` has no scheme) cannot be written as
/// `<…>` in a query. The index compares stored terms, so such a class has a rule like any other.
#[tokio::test]
async fn a_flag_value_that_is_not_an_iri_selects_through_the_index() {
    let todo = shape(&class("Todo"), vec![flag("done", "ns://done", "true")]);
    let resolver = StaticShapeResolver::new();
    resolver.register(
        &class("Todo"),
        shape(&class("Todo"), todo.properties.clone()),
    );
    let store = SparqlStore::new(None).unwrap();
    store
        .set_type_rules(TypeRules {
            classes: class_rules(&resolver, [class("Todo")]),
            ..TypeRules::default()
        })
        .unwrap();
    for (i, (subject, target)) in [("ns://s/yes", "true"), ("ns://s/no", "false")]
        .into_iter()
        .enumerate()
    {
        store
            .add_link(&signed_link(subject, "ns://done", target, &i.to_string()))
            .unwrap();
    }
    assert_eq!(
        read(&store, &todo, None).await,
        BTreeSet::from(["ns://s/yes".to_string()])
    );
}
