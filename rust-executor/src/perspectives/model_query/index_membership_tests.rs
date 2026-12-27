//! Class membership of a read is the type index, and the index is the structural rule.
//!
//! A random store (valid, forged, Shared and Local links; concrete and abstract classes) is
//! read two ways: by the id query the builder emits (a triple on the index) and by an oracle
//! that applies the structural rule to the links in memory. The two must give the same ids for
//! every class and both guards. Half way, the classes are registered again with other rules,
//! and the two must agree again.

use super::sparql_builder::ids_query;
use super::test_helpers::{flag, prop, shape, signed_link, signed_link_by, StaticShapeResolver};
use super::types::{ModelQueryInput, ModelShape, ShapeResolver};
use crate::perspectives::sparql_store::type_index::{ClassRule, TypeRules};
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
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

/// The ids the builder's id query returns for `shape` under `status`: read as the author of the
/// links, or, for `Shared`, from the shared store alone.
fn read(store: &SparqlStore, shape: &ModelShape, status: Option<LinkStatus>) -> BTreeSet<String> {
    let query: ModelQueryInput = serde_json::from_value(serde_json::json!({})).unwrap();
    let view = if status == Some(LinkStatus::Shared) {
        store.shared_only()
    } else {
        store.as_sole_private_owner()
    };
    let query = ModelQueryInput {
        link_status: status,
        ..query
    };
    let sparql = ids_query(shape, &query, None).expect("a class selects by membership");
    let rows: Vec<serde_json::Value> =
        serde_json::from_str(&view.query(&EvalStop::none(), &sparql).unwrap()).unwrap();
    rows.iter()
        .filter_map(|r| r["source"].as_str().map(str::to_string))
        .collect()
}

fn check(store: &SparqlStore, facts: &[Fact], registered: &[ModelShape], round: &str) {
    let mut every: Vec<ModelShape> = registered
        .iter()
        .map(|s| shape(&s.target_class, s.properties.clone()))
        .collect();
    every.push(shape(&class("Textual"), vec![required("text", TEXT)]));
    for shape in &every {
        for (status, shared_only) in [(None, false), (Some(LinkStatus::Shared), true)] {
            let want = oracle(facts, registered, &shape.target_class, shared_only);
            let got = read(store, shape, status.clone());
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

#[test]
fn a_read_by_class_equals_the_structural_rule_on_a_random_store() {
    let store = SparqlStore::new(None).unwrap();
    let mut rng = Rng(0x9E37_79B9_7F4A_7C15);
    let mut facts: Vec<Fact> = Vec::new();
    let mut tick = 0u64;

    // The first registration, links written after it.
    let first = shapes(false);
    store.set_type_rules(rules_of(&first)).unwrap();
    write(&store, &mut facts, &mut rng, &mut tick, 300);
    check(&store, &facts, &first, "after the first registration");

    // The classes are registered again with another rule (Post needs text). The index
    // reclassifies every subject; more links follow.
    let second = shapes(true);
    store.set_type_rules(rules_of(&second)).unwrap();
    check(
        &store,
        &facts,
        &second,
        "after the classes were registered again",
    );
    write(&store, &mut facts, &mut rng, &mut tick, 300);
    check(&store, &facts, &second, "after more links");
}

/// A flag value that is not an absolute IRI (`true` has no scheme) cannot be written as
/// `<…>` in a query. The index compares stored terms, so such a class has a rule like any other.
#[test]
fn a_flag_value_that_is_not_an_iri_selects_through_the_index() {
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
        read(&store, &todo, None),
        BTreeSet::from(["ns://s/yes".to_string()])
    );
}

/// `has_type_rule` as `PerspectiveShapeResolver` answers it: the rule and the
/// dirt — a class the rebuild has marked tests structurally, a clean one
/// reads its index rows.
struct DirtAwareResolver<'a> {
    inner: &'a StaticShapeResolver,
    store: &'a SparqlStore,
}

impl ShapeResolver for DirtAwareResolver<'_> {
    fn has_type_rule(&self, class: &str) -> bool {
        !self.store.class_dirty(class)
            && self
                .store
                .type_rules()
                .classes
                .iter()
                .any(|rule| rule.class == class)
    }

    fn get_shape(&self, class_name: &str) -> Result<std::sync::Arc<ModelShape>, anyhow::Error> {
        self.inner.get_shape(class_name)
    }
}

/// A model query that plans while the index is clean and reads between two
/// chunks of a scoped rebuild of its class must not answer the partial set
/// the derived graphs then hold. The dirt snapshot taken over the run moves
/// on the rebuild's mark, so the run repeats — `has_type_rule` now reads the
/// marked class dirty and its membership tests the links — and answers the
/// whole set. Without the check the first run keeps its plan and answers the
/// first chunk's members only.
#[tokio::test]
async fn a_model_query_rereads_when_a_scoped_rebuild_lands_after_its_plan() {
    let store = SparqlStore::new(None).unwrap();
    let rules = |required: &[&str]| TypeRules {
        classes: vec![ClassRule {
            class: class("Post"),
            flags: vec![(FLAG.into(), "ns://node".into())],
            required: required.iter().map(|r| r.to_string()).collect(),
            single: vec![],
        }],
        ..TypeRules::default()
    };
    // a* satisfy `flag + text + image`, b* only `flag + text`: the image
    // requirement dropping out of the rule is the diff the scoped rebuild
    // owes — it adds b0 and b1.
    let mut tick = 0;
    let mut add = |subject: &str, predicate: &str, target: &str| {
        tick += 1;
        store
            .add_link(&signed_link(subject, predicate, target, &tick.to_string()))
            .unwrap();
    };
    for subject in ["ns://a0", "ns://a1"] {
        add(subject, FLAG, "ns://node");
        add(subject, TEXT, "literal:string:x");
        add(subject, IMAGE, "ns://i");
    }
    for subject in ["ns://b0", "ns://b1"] {
        add(subject, FLAG, "ns://node");
        add(subject, TEXT, "literal:string:x");
    }
    store.set_type_rules(rules(&[TEXT, IMAGE])).unwrap();

    let post = shape(
        &class("Post"),
        vec![flag("kind", FLAG, "ns://node"), required("text", TEXT)],
    );
    let inner = StaticShapeResolver::new();
    inner.register(&class("Post"), post.clone());
    let resolver = DirtAwareResolver {
        inner: &inner,
        store: &store,
    };

    // The rebuild aborts after its first chunk: two of the four candidates
    // are visited and committed, the dirt mark stays on the class, and the
    // derived graphs hold a partial member set — a rebuild in flight for the
    // reader.
    crate::perspectives::sparql_store::type_index::REBUILD_CHUNK_OVERRIDE.with(|c| c.set(Some(2)));
    crate::perspectives::sparql_store::type_index::BETWEEN_CHUNKS.with(|h| {
        *h.borrow_mut() = Some(Box::new(|_| {
            Err(anyhow::anyhow!("test: stopped after chunk one"))
        }));
    });
    super::query::AFTER_PLAN.with(|h| {
        *h.borrow_mut() = Some(Box::new(move |store: &SparqlStore| {
            // The shape write lands after the plan: it marks the class dirty
            // and runs the scoped rebuild — as far as the armed abort lets it.
            let _ = store.set_type_rules(rules(&[TEXT]));
        }));
    });

    let out =
        super::query::execute_model_query(&store, &post, &ModelQueryInput::default(), &resolver)
            .await
            .unwrap();
    let mut ids: Vec<String> = out
        .instances
        .iter()
        .filter_map(|i| i["id"].as_str().map(str::to_string))
        .collect();
    ids.sort();
    assert_eq!(
        ids,
        ["ns://a0", "ns://a1", "ns://b0", "ns://b1"],
        "the query answers the whole class, not the first chunk's part of it"
    );
}
