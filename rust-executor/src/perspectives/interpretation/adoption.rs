//! The per-kind adoption rule: what a pass does with the items it finds of one
//! class.
//!
//! The class's node shape carries one `ad4m://adoption` link
//! ([`ADOPTION_PREDICATE`], the `adoption` field of the shape) whose target is
//! `literal:string:auto` or `literal:string:never`. It says what a pass does
//! with an item of the kind:
//!
//! * `ask` (no link, or any value the executor does not know): the item is
//!   written and staged as an overlay the user keeps or skips, as it always was.
//! * `auto`: the item is written as a real record at once, as if the user had
//!   accepted its overlay ([`adopt_interpretation`]).
//! * `never`: the kind is not offered to the model, and an item of it the model
//!   returns anyway is dropped.
//!
//! Whoever may edit the perspective's social DNA sets it. Nothing reads the
//! `ad4m://auto_accept` links some spaces' DNA carries, nor the `adoption` key
//! of an annotations literal an app puts on the shape.
//!
//! [`adopt_interpretation`]: super::overlay::adopt_interpretation

use super::{class_label, InterpretationOp};
use crate::perspectives::model_query::types::ModelShape;
use crate::perspectives::perspective_instance::PerspectiveInstance;
use crate::perspectives::shacl_parser::{
    literal_value, newest_counting_adoption, ADOPTION_PREDICATE,
};
use crate::types::LinkQuery;
use std::collections::HashSet;

/// What a pass does with an item of one kind.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) enum Adoption {
    /// Stage the item for the user to keep or skip.
    #[default]
    Ask,
    /// Write the item as a real record at once.
    Auto,
    /// Neither offer the kind nor keep an item of it.
    Never,
}

impl Adoption {
    /// The rule an adoption link's target holds. Only a `literal:string:`
    /// target counts, as for the shape's other string predicates; any value
    /// but `auto` or `never` is `Ask`.
    pub(crate) fn from_target(target: &str) -> Self {
        if !target.starts_with("literal:string:") {
            return Self::Ask;
        }
        match literal_value(target).as_str() {
            "auto" => Self::Auto,
            "never" => Self::Never,
            _ => Self::Ask,
        }
    }
}

/// The rule written on `shape`'s node shape. A store that cannot be read
/// answers `Ask`: the pass behaves as it did before the rule existed.
pub(crate) async fn adoption_of(perspective: &PerspectiveInstance, shape: &ModelShape) -> Adoption {
    let links = perspective
        .get_links(&LinkQuery {
            source: Some(shape.shape_uri.clone()),
            predicate: Some(ADOPTION_PREDICATE.to_string()),
            ..Default::default()
        })
        .await;
    match links {
        // `get_links` sorts by timestamp ascending: the last write wins. A link
        // whose signature could not be confirmed does not count, as for the
        // shape reader: it must not switch a kind to `auto`.
        Ok(links) => newest_counting_adoption(&links)
            .map(|l| Adoption::from_target(&l.data.target))
            .unwrap_or_default(),
        Err(e) => {
            log::warn!(
                "interpretation: cannot read the adoption rule of '{}': {e:#}",
                shape.target_class
            );
            Adoption::Ask
        }
    }
}

/// The classes of one pass after the adoption rules applied.
pub(crate) struct AdoptionPlan {
    /// The shapes the model is offered: every shape but the `never` ones.
    pub shapes: Vec<ModelShape>,
    /// The labels ([`class_label`] over `shapes`) of the `auto` kinds.
    pub auto_classes: HashSet<String>,
}

impl AdoptionPlan {
    /// Read the rule of each of `shapes` from `perspective`.
    pub(crate) async fn resolve(perspective: &PerspectiveInstance, shapes: &[ModelShape]) -> Self {
        let mut rules = Vec::with_capacity(shapes.len());
        for shape in shapes {
            rules.push(adoption_of(perspective, shape).await);
        }
        Self::from_rules(shapes, &rules)
    }

    /// The plan for `shapes` whose rules are `rules`, index for index.
    pub(crate) fn from_rules(shapes: &[ModelShape], rules: &[Adoption]) -> Self {
        let kept: Vec<(ModelShape, Adoption)> = shapes
            .iter()
            .cloned()
            .zip(rules.iter().copied())
            .filter(|(_, rule)| *rule != Adoption::Never)
            .collect();
        let shapes: Vec<ModelShape> = kept.iter().map(|(s, _)| s.clone()).collect();
        let auto_classes = kept
            .iter()
            .filter(|(_, rule)| *rule == Adoption::Auto)
            .map(|(s, _)| class_label(&s.target_class, &shapes))
            .collect();
        Self {
            shapes,
            auto_classes,
        }
    }
}

/// `ops` without the writes to a class `shapes` does not offer. `AddLinks`
/// name no class and stay.
pub(crate) fn retain_offered_ops(
    ops: Vec<InterpretationOp>,
    shapes: &[ModelShape],
) -> Vec<InterpretationOp> {
    let offered: HashSet<String> = shapes
        .iter()
        .map(|s| class_label(&s.target_class, shapes))
        .collect();
    ops.into_iter()
        .filter(|op| match op {
            InterpretationOp::Create { class, .. } | InterpretationOp::Update { class, .. } => {
                offered.contains(class)
            }
            InterpretationOp::AddLinks { .. } => true,
        })
        .collect()
}

/// The bases `ops` mint for a kind in `auto_classes`.
pub(crate) fn auto_created_bases(
    ops: &[InterpretationOp],
    auto_classes: &HashSet<String>,
) -> Vec<String> {
    ops.iter()
        .filter_map(|op| match op {
            InterpretationOp::Create { base, class, .. } if auto_classes.contains(class) => {
                Some(base.clone())
            }
            _ => None,
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::perspectives::interpretation_test_support::{
        shape_from_sdna, QUESTION_SDNA, TASK_SDNA, VISION_SDNA,
    };
    use ad4m_literal::Literal;
    use serde_json::{json, Map};

    use crate::perspectives::interpretation::{
        list_overlays, run_interpretation, TranscriptTurn, OVERLAY_ADOPTED_PRED,
    };
    use crate::perspectives::interpretation_test_support::{
        completion, llama_model, model_instances, setup_perspective_no_llm,
    };
    use crate::types::{Link, LinkQuery, LinkStatus};

    fn literal_of(value: serde_json::Value) -> String {
        Literal::from_json(value).to_url().unwrap()
    }

    /// WE's annotations literal, which no longer carries the rule.
    const WE_ANNOTATIONS: &str = "https://we.example/ns/records#annotations";

    #[test]
    fn auto_and_never_are_read() {
        assert_eq!(Adoption::from_target("literal:string:auto"), Adoption::Auto);
        assert_eq!(
            Adoption::from_target("literal:string:never"),
            Adoption::Never
        );
    }

    #[test]
    fn unknown_values_are_ask() {
        for target in [
            "literal:string:ask",
            "literal:string:Auto",
            "literal:string:sometimes",
            "literal:string:",
            "literal:number:1",
            "literal:json:%7B%22adoption%22%3A%22auto%22%7D",
            "literal://string:auto",
            "auto",
            "",
            "literal:",
            "https://example.org/adoption/never",
        ] {
            assert_eq!(Adoption::from_target(target), Adoption::Ask, "{target}");
        }
    }

    /// What the shape writer emits for `adoption` is what the reader takes,
    /// and the shape read back from its links holds the value.
    #[test]
    fn the_shape_writer_and_the_reader_agree() {
        use crate::perspectives::shacl_parser::{parse_shacl_to_links, shape_from_links};
        let json = r#"{"target_class":"task://Task","properties":[],"adoption":"never"}"#;
        let links = parse_shacl_to_links(json, "Task").expect("links");
        let written: Vec<&Link> = links
            .iter()
            .filter(|l| l.predicate.as_deref() == Some(ADOPTION_PREDICATE))
            .collect();
        assert_eq!(written.len(), 1, "one adoption link on the shape node");
        assert_eq!(written[0].source, "task://TaskShape");
        assert_eq!(Adoption::from_target(&written[0].target), Adoption::Never);
        let back = shape_from_links("task://Task", &links).expect("the shape");
        assert_eq!(back.adoption.as_deref(), Some("never"));

        let none = r#"{"target_class":"task://Task","properties":[]}"#;
        let links = parse_shacl_to_links(none, "Task").expect("links");
        assert!(links
            .iter()
            .all(|l| l.predicate.as_deref() != Some(ADOPTION_PREDICATE)));
    }

    fn three_shapes() -> Vec<ModelShape> {
        vec![
            shape_from_sdna("Task", TASK_SDNA),
            shape_from_sdna("Question", QUESTION_SDNA),
            shape_from_sdna("Vision", VISION_SDNA),
        ]
    }

    #[test]
    fn the_plan_drops_never_and_names_the_auto_kinds() {
        let shapes = three_shapes();
        let plan =
            AdoptionPlan::from_rules(&shapes, &[Adoption::Ask, Adoption::Never, Adoption::Auto]);
        let labels: Vec<String> = plan
            .shapes
            .iter()
            .map(|s| class_label(&s.target_class, &plan.shapes))
            .collect();
        assert_eq!(labels, ["Task", "Vision"]);
        assert_eq!(plan.auto_classes, HashSet::from(["Vision".to_string()]));
    }

    #[test]
    fn the_plan_of_all_ask_is_the_input() {
        let shapes = three_shapes();
        let plan = AdoptionPlan::from_rules(&shapes, &[Adoption::Ask; 3]);
        assert_eq!(plan.shapes.len(), 3);
        assert!(plan.auto_classes.is_empty());
    }

    #[test]
    fn the_plan_of_all_never_offers_nothing() {
        let shapes = three_shapes();
        let plan = AdoptionPlan::from_rules(&shapes, &[Adoption::Never; 3]);
        assert!(plan.shapes.is_empty());
        assert!(plan.auto_classes.is_empty());
    }

    fn create(base: &str, class: &str) -> InterpretationOp {
        InterpretationOp::Create {
            base: base.to_string(),
            class: class.to_string(),
            values: Map::new(),
        }
    }

    #[test]
    fn ops_of_a_class_that_is_not_offered_are_dropped() {
        let shapes = three_shapes();
        let plan =
            AdoptionPlan::from_rules(&shapes, &[Adoption::Ask, Adoption::Never, Adoption::Auto]);
        let ops = vec![
            create("a", "Task"),
            create("b", "Question"),
            InterpretationOp::Update {
                base: "c".into(),
                class: "Question".into(),
                values: Map::new(),
            },
            create("d", "Vision"),
            InterpretationOp::AddLinks {
                source: "a".into(),
                links: Vec::new(),
            },
        ];
        let kept = retain_offered_ops(ops, &plan.shapes);
        let bases: Vec<&str> =
            kept.iter()
                .map(|op| match op {
                    InterpretationOp::Create { base, .. }
                    | InterpretationOp::Update { base, .. } => base.as_str(),
                    InterpretationOp::AddLinks { source, .. } => source.as_str(),
                })
                .collect();
        assert_eq!(bases, ["a", "d", "a"]);
    }

    #[test]
    fn only_created_bases_of_auto_kinds_are_auto() {
        let auto = HashSet::from(["Vision".to_string()]);
        let ops = vec![
            create("a", "Task"),
            create("d", "Vision"),
            InterpretationOp::Update {
                base: "e".into(),
                class: "Vision".into(),
                values: Map::new(),
            },
        ];
        assert_eq!(auto_created_bases(&ops, &auto), ["d"]);
        assert!(auto_created_bases(&ops, &HashSet::new()).is_empty());
    }

    /// One pass over a model that answers with a Task (rule `ask`), a Question
    /// (`never`) and a Vision (`auto`): the Task is staged for the user, the
    /// Vision is a kept record that names its run, the Question is not offered
    /// and not written.
    #[tokio::test]
    async fn a_pass_stages_ask_adopts_auto_and_drops_never() {
        let (mut perspective, shapes, ctx) = setup_perspective_no_llm(&[
            ("Task", TASK_SDNA),
            ("Question", QUESTION_SDNA),
            ("Vision", VISION_SDNA),
        ])
        .await;
        for (shape, rule) in shapes.iter().zip(["ask", "never", "auto"]) {
            perspective
                .add_link(
                    Link {
                        source: shape.shape_uri.clone(),
                        predicate: Some(ADOPTION_PREDICATE.to_string()),
                        target: format!("literal:string:{rule}"),
                    },
                    LinkStatus::Local,
                    None,
                    &ctx,
                )
                .await
                .expect("write the adoption rule");
        }

        let mut upstream = mockito::Server::new_async().await;
        let model = upstream
            .mock("POST", "/v1/chat/completions")
            // The mock answers only a prompt that does not offer the `never` kind.
            .match_request(|request| {
                let body = String::from_utf8(request.body().unwrap().to_vec()).unwrap();
                body.contains("ship the parser")
                    && body.contains("long-term aspiration")
                    && !body.contains("open question raised")
            })
            .with_body(completion(
                r#"[{"class":"Task","title":"Ship the parser"},
                {"class":"Question","title":"Why is CI red?"},
                {"class":"Vision","title":"A calmer release train"}]"#,
            ))
            .expect_at_least(1)
            .create_async()
            .await;
        llama_model(&upstream.url(), 16_000).await;

        let turns = vec![TranscriptTurn::from_speaker_text(
            "alice",
            "We should ship the parser. Why is CI red? Long term: a calmer release train."
                .to_string(),
        )];
        let bases = run_interpretation(
            &mut perspective,
            &shapes,
            &turns,
            "ad4m://adoption/",
            &ctx,
            None,
        )
        .await
        .expect("the pass");
        model.assert_async().await;

        let instances_of = |class: &'static str| {
            let perspective = &perspective;
            async move { model_instances(perspective, class, &["title"]).await }
        };
        let base_of = |instances: &[serde_json::Value], title: &str| -> Option<String> {
            instances
                .iter()
                .find(|i| i["title"] == title)
                .and_then(|i| i["id"].as_str().map(str::to_string))
        };
        let questions = instances_of("Question").await;
        assert!(
            questions.is_empty(),
            "a `never` kind is not written: {questions:?}"
        );
        let tasks = instances_of("Task").await;
        let task = base_of(&tasks, "Ship the parser")
            .unwrap_or_else(|| panic!("the `ask` kind is written: {tasks:?}"));
        let visions = instances_of("Vision").await;
        let vision = base_of(&visions, "A calmer release train")
            .unwrap_or_else(|| panic!("the `auto` kind is written: {visions:?}"));
        assert_eq!(bases.len(), 2, "only the two offered kinds land: {bases:?}");

        let overlays = list_overlays(&perspective, None).await.unwrap();
        assert_eq!(
            overlays.iter().map(|o| o.base.as_str()).collect::<Vec<_>>(),
            [task.as_str()],
            "only the `ask` record is staged for the user"
        );

        let adopted = perspective
            .get_links(&LinkQuery {
                source: Some(vision.clone()),
                predicate: Some(OVERLAY_ADOPTED_PRED.to_string()),
                ..Default::default()
            })
            .await
            .unwrap();
        assert_eq!(
            adopted.len(),
            1,
            "the `auto` record names the pass that wrote it"
        );
        let run = &adopted[0].data.target;
        assert!(
            !perspective
                .get_links(&LinkQuery {
                    source: Some(run.clone()),
                    ..Default::default()
                })
                .await
                .unwrap()
                .is_empty(),
            "the run node it names exists: {run}"
        );
        let ask_adopted = perspective
            .get_links(&LinkQuery {
                source: Some(task),
                predicate: Some(OVERLAY_ADOPTED_PRED.to_string()),
                ..Default::default()
            })
            .await
            .unwrap();
        assert!(ask_adopted.is_empty(), "the `ask` record is not adopted");
    }

    /// A newer adoption link that says `auto` but whose signature does not
    /// verify does not count: the older link that counts (`never`) still
    /// rules.
    #[tokio::test]
    async fn an_adoption_link_that_does_not_count_cannot_switch_a_kind_to_auto() {
        use crate::agent::signatures::TestSigner;
        use crate::types::LinkExpression;

        let (mut perspective, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        let shape = &shapes[0];
        perspective
            .add_link(
                Link {
                    source: shape.shape_uri.clone(),
                    predicate: Some(ADOPTION_PREDICATE.to_string()),
                    target: "literal:string:never".to_string(),
                },
                LinkStatus::Local,
                None,
                &ctx,
            )
            .await
            .expect("write the adoption rule");
        assert_eq!(adoption_of(&perspective, shape).await, Adoption::Never);

        // The signature covers another target: a peer without the key can gossip this.
        let signer = TestSigner::generate();
        let mut forged = LinkExpression::from(signer.sign_at(
            Link {
                source: shape.shape_uri.clone(),
                predicate: Some(ADOPTION_PREDICATE.to_string()),
                target: "literal:string:never".to_string(),
            },
            chrono::Utc::now() + chrono::Duration::seconds(60),
        ));
        forged.status = Some(LinkStatus::Shared);
        forged.data.target = "literal:string:auto".to_string();
        assert!(!forged.compute_proof_valid(), "the fixture must not verify");
        perspective.sparql_store.add_link(&forged).unwrap();

        let all = perspective
            .get_links(&LinkQuery {
                source: Some(shape.shape_uri.clone()),
                predicate: Some(ADOPTION_PREDICATE.to_string()),
                ..Default::default()
            })
            .await
            .unwrap();
        assert_eq!(all.len(), 2, "the forged link is the newest read: {all:?}");
        assert!(!all.last().unwrap().counts());
        assert_eq!(adoption_of(&perspective, shape).await, Adoption::Never);
    }

    /// The `adoption` key of WE's annotations literal no longer sets the rule.
    #[tokio::test]
    async fn the_we_annotations_adoption_key_is_not_honoured() {
        let (mut perspective, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        let shape = &shapes[0];
        for adoption in ["auto", "never"] {
            perspective
                .add_link(
                    Link {
                        source: shape.shape_uri.clone(),
                        predicate: Some(WE_ANNOTATIONS.to_string()),
                        target: literal_of(json!({"adoption": adoption, "extractable": true})),
                    },
                    LinkStatus::Local,
                    None,
                    &ctx,
                )
                .await
                .expect("write the annotations");
        }
        assert_eq!(adoption_of(&perspective, shape).await, Adoption::Ask);
    }
}
