//! Optional second LLM pass that confirms a `requires`-satisfied transition
//! semantically before the engine writes its proposal.
//!
//! A `FlowState` may carry a `semanticCheck` hint: a natural-language
//! condition that structural evidence alone cannot settle ("the scope was
//! agreed on, not merely discussed"). When the deterministic guard holds
//! and such a hint exists, the engine asks the LLM a yes/no question and
//! only a clear YES lets the proposal through. NO, an unclear answer and an
//! LLM error all discard the transition: an uncertain confirmation must
//! never advance a flow.

use crate::perspectives::flow_evaluator::SatisfiedTransition;
use anyhow::Result;
use std::sync::Arc;

/// A scripted confirmation, so a test can record the call without a model.
/// Production leaves it unset and [`AIServiceSemanticCheck::confirm`] calls
/// `prompt_interpretation_pass`.
#[async_trait::async_trait]
pub(crate) trait ConfirmationSource: Send + Sync {
    async fn complete(&self, prompt: &str, bill_to: Option<&str>) -> Result<String>;
}

/// The one LLM call the gate needs, behind a trait so tests can script it.
#[async_trait::async_trait]
pub trait SemanticCheckLlm: Send + Sync {
    async fn confirm(&self, prompt: &str) -> Result<String>;
}

/// Prompt for one transition. `hint` is the target state's `semanticCheck`;
/// `flow_hint` the flow-level `interpretationHint`, when the definition has
/// one.
pub fn build_semantic_check_prompt(
    transition: &SatisfiedTransition,
    hint: &str,
    flow_hint: Option<&str>,
) -> String {
    let mut p = String::from(
        "You are checking whether a specific state transition in a group's shared workflow really applies.\n\n",
    );
    p.push_str(&format!("## Flow: {}\n", transition.flow_name));
    if let Some(flow_hint) = flow_hint {
        p.push_str(flow_hint);
        p.push('\n');
    }
    p.push_str(&format!(
        "\n## Transition\nFROM: {}\nTO:   {}\n\n",
        transition.from_state, transition.to_state
    ));
    p.push_str(&format!(
        "## Semantic check to verify\n{hint}\n\n## Evidence found in the graph\n"
    ));
    if transition.evidence.is_empty() {
        p.push_str("(none)\n");
    }
    for item in transition.evidence.iter().take(MAX_EVIDENCE_ITEMS) {
        p.push_str(&format!("### {} ({})\n", item.id, item.class_name));
        p.push_str(&truncate_chars(&item.content, MAX_EVIDENCE_CHARS));
        p.push('\n');
    }
    if transition.evidence.len() > MAX_EVIDENCE_ITEMS {
        p.push_str(&format!(
            "…and {} more matching instance(s) not shown.\n",
            transition.evidence.len() - MAX_EVIDENCE_ITEMS
        ));
    }
    p.push_str(
        "\n## Instructions\nAnswer with exactly one word on the first line: YES, NO, or UNCLEAR.\n\
         YES = the semantic check is satisfied by the current evidence.\n\
         NO = the evidence contradicts or does not support the check.\n\
         UNCLEAR = the check cannot be confidently evaluated.\n",
    );
    p
}

/// Prompt-size guards: at most this many evidence instances are rendered…
const MAX_EVIDENCE_ITEMS: usize = 25;
/// …at most this many characters each.
const MAX_EVIDENCE_CHARS: usize = 1500;

/// Truncate on a char boundary, marking the cut.
fn truncate_chars(s: &str, max: usize) -> String {
    if s.chars().count() <= max {
        return s.to_string();
    }
    let mut out: String = s.chars().take(max).collect();
    out.push_str("…[truncated]");
    out
}

/// Only the exact word `YES` as the first word of the answer passes — the
/// same vocabulary the prompt instructs (`YES`/`NO`/`UNCLEAR`), so the
/// parser accepts nothing the prompt didn't ask for. Code fences and
/// punctuation around it are tolerated; anything else, including UNCLEAR,
/// fails.
pub fn semantic_check_passed(raw: &str) -> bool {
    let first_line = raw
        .lines()
        .map(str::trim)
        .find(|l| !l.is_empty() && !l.starts_with("```"))
        .unwrap_or("");
    let token = first_line
        .split_whitespace()
        .next()
        .unwrap_or("")
        .trim_matches(|c: char| c.is_ascii_punctuation())
        .to_ascii_uppercase();
    token == "YES"
}

/// Runs the check on the same AIService task as the extraction pass, so both
/// share one worker and the caller's billing scope. `credit_gate` is checked
/// once per request. The service path hands it to `prompt_interpretation_pass`,
/// which checks before each request it sends, including a no-thinking retry.
/// A scripted completion has no such check, so the gate runs before that
/// completion. Checking before both would reserve twice. `bill_to` is the
/// billing identity handed to `prompt_interpretation_pass`. Both are `None` on
/// an executor-owned pass, which stays unbilled and ungated, exactly as the
/// extraction is.
pub struct AIServiceSemanticCheck {
    pub task_id: String,
    pub credit_gate: Option<Arc<dyn crate::ai_service::harness::CreditGate>>,
    pub bill_to: Option<String>,
    /// Scripted stand-in for the completion. Tests use it. Production is `None`.
    completions: Option<Arc<dyn ConfirmationSource>>,
}

impl AIServiceSemanticCheck {
    pub(crate) fn new(
        task_id: String,
        credit_gate: Option<Arc<dyn crate::ai_service::harness::CreditGate>>,
        bill_to: Option<String>,
    ) -> Self {
        Self {
            task_id,
            credit_gate,
            bill_to,
            completions: None,
        }
    }

    /// Answer from `source` instead of AIService. Tests only.
    #[cfg(test)]
    pub(crate) fn with_completions(mut self, source: Arc<dyn ConfirmationSource>) -> Self {
        self.completions = Some(source);
        self
    }
}

#[async_trait::async_trait]
impl SemanticCheckLlm for AIServiceSemanticCheck {
    async fn confirm(&self, prompt: &str) -> Result<String> {
        if let Some(source) = &self.completions {
            // A scripted source does not check the gate. The service path
            // checks inside `prompt_interpretation_pass`, once per request it
            // sends, including a no-thinking retry. Checking here as well
            // would reserve twice. A refusal makes no completion.
            if let Some(gate) = self.credit_gate.as_ref() {
                if let Err(error) = gate.check().await {
                    return Err(crate::ai_service::harness::credit_refusal(error));
                }
            }
            return source.complete(prompt, self.bill_to.as_deref()).await;
        }
        let ai = crate::ai_service::AIService::global_instance()
            .await
            .map_err(|e| anyhow::anyhow!("AIService not ready: {e:#}"))?;
        let res = ai
            .prompt_interpretation_pass(
                self.task_id.clone(),
                prompt.to_string(),
                None,
                self.bill_to.clone(),
                self.credit_gate.as_deref(),
            )
            .await
            .map_err(|e| {
                // The pass already returns a credit refusal. Wrapping it would
                // drop the marker the caller uses to tell a refusal from an
                // upstream failure.
                if crate::ai_service::harness::is_credit_refusal(&e) {
                    e
                } else {
                    anyhow::anyhow!("AIService::prompt_interpretation_pass failed: {e:#}")
                }
            })?;
        Ok(res.text)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    use crate::perspectives::flow_evaluator::EvidenceItem;
    use anyhow::Result;
    use std::sync::{Arc, Mutex};

    /// Records each confirmation it is asked for, including the `bill_to` it was handed.
    struct RecordingConfirmation {
        calls: Mutex<Vec<Option<String>>>,
        answer: String,
    }

    #[async_trait::async_trait]
    impl ConfirmationSource for RecordingConfirmation {
        async fn complete(&self, _prompt: &str, bill_to: Option<&str>) -> Result<String> {
            self.calls
                .lock()
                .expect("recording")
                .push(bill_to.map(str::to_string));
            Ok(self.answer.clone())
        }
    }

    struct Refuse;

    #[async_trait::async_trait]
    impl crate::ai_service::harness::CreditGate for Refuse {
        async fn check(&self) -> Result<()> {
            anyhow::bail!("no credits left")
        }
    }

    struct Allow;

    #[async_trait::async_trait]
    impl crate::ai_service::harness::CreditGate for Allow {
        async fn check(&self) -> Result<()> {
            Ok(())
        }
    }

    /// Counts each `check`. `refuse` makes that check the credit refusal.
    struct Counted {
        checks: std::sync::atomic::AtomicUsize,
        refuse: bool,
    }

    #[async_trait::async_trait]
    impl crate::ai_service::harness::CreditGate for Counted {
        async fn check(&self) -> Result<()> {
            self.checks
                .fetch_add(1, std::sync::atomic::Ordering::SeqCst);
            if self.refuse {
                anyhow::bail!("no credits left")
            } else {
                Ok(())
            }
        }
    }

    fn checks_of(gate: &Counted) -> usize {
        gate.checks.load(std::sync::atomic::Ordering::SeqCst)
    }

    /// A refusing gate returns the credit refusal and never asks for a completion.
    #[tokio::test]
    async fn a_refusing_gate_makes_no_completion_and_returns_the_credit_refusal() {
        let source = Arc::new(RecordingConfirmation {
            calls: Mutex::new(Vec::new()),
            answer: "YES".into(),
        });
        let check = AIServiceSemanticCheck::new(
            "task-1".into(),
            Some(Arc::new(Refuse)),
            Some("did:key:payer".into()),
        )
        .with_completions(source.clone());
        let err = check
            .confirm("does the transition apply?")
            .await
            .expect_err("the gate refused");
        assert!(
            crate::ai_service::harness::is_credit_refusal(&err),
            "{err:#}"
        );
        assert!(format!("{err:#}").contains("no credits left"), "{err:#}");
        assert!(
            source.calls.lock().expect("recording").is_empty(),
            "a refusal must not start a completion"
        );
    }

    /// `bill_to` is an argument of the confirmation call, not only a field on the adapter.
    #[tokio::test]
    async fn bill_to_reaches_the_confirmation_call() {
        let source = Arc::new(RecordingConfirmation {
            calls: Mutex::new(Vec::new()),
            answer: "YES".into(),
        });
        let check = AIServiceSemanticCheck::new(
            "task-1".into(),
            Some(Arc::new(Allow)),
            Some("did:key:payer".into()),
        )
        .with_completions(source.clone());
        let text = check
            .confirm("does the transition apply?")
            .await
            .expect("the gate allowed the call");
        assert_eq!(text, "YES");
        assert_eq!(
            source.calls.lock().expect("recording").as_slice(),
            &[Some("did:key:payer".to_string())]
        );
    }

    /// The service path (`completions` unset) hands the gate to
    /// `prompt_interpretation_pass`. A refusal is the credit refusal and the
    /// model is not called. An accepting gate is checked once for one
    /// confirmation: the pass checks before the request it sends, and a
    /// complete answer is not retried.
    #[tokio::test]
    async fn the_service_path_checks_the_gate_once_and_a_refusal_makes_no_request() {
        crate::db::Ad4mDb::init_global_instance(":memory:").expect("db");
        crate::ai_service::AIService::init_global_instance()
            .await
            .expect("ai service");
        let ai = crate::ai_service::AIService::global_instance()
            .await
            .expect("ai service");
        ai.wait_loaded().await;

        let mut upstream = mockito::Server::new_async().await;
        let chats = upstream
            .mock("POST", "/v1/chat/completions")
            .with_body(r#"{"choices":[{"message":{"content":"YES"},"finish_reason":"stop"}]}"#)
            .expect(1)
            .create_async()
            .await;
        let mut endpoint = crate::types::Endpoint::for_test(
            "llama",
            crate::types::EndpointKind::LlamaServer,
            &upstream.url(),
            "",
        );
        endpoint.max_num_ctx = Some(8_192);
        crate::db::Ad4mDb::with_global_instance(|db| db.insert_endpoint(&endpoint)).unwrap();
        let model_id = ai
            .add_model(crate::types::ModelInput {
                name: "llm-model".into(),
                model_type: crate::types::ModelType::Llm,
                endpoint_id: endpoint.id.clone(),
                remote_model: "m".into(),
                native_tools: Some(false),
            })
            .await
            .expect("model");
        let task_id = ai
            .add_task(
                crate::types::AITaskInput {
                    name: "confirm".into(),
                    model_id,
                    system_prompt: "s".into(),
                    prompt_examples: vec![],
                    meta_data: None,
                },
                None,
            )
            .await
            .expect("task")
            .task_id;

        let refusing = Arc::new(Counted {
            checks: std::sync::atomic::AtomicUsize::new(0),
            refuse: true,
        });
        let refused = AIServiceSemanticCheck::new(task_id.clone(), Some(refusing.clone()), None);
        let err = refused
            .confirm("does the transition apply?")
            .await
            .expect_err("the gate refused");
        assert!(
            crate::ai_service::harness::is_credit_refusal(&err),
            "{err:#}"
        );
        assert!(format!("{err:#}").contains("no credits left"), "{err:#}");
        assert_eq!(checks_of(&refusing), 1, "a refusal is one check");

        let accepting = Arc::new(Counted {
            checks: std::sync::atomic::AtomicUsize::new(0),
            refuse: false,
        });
        let accepted = AIServiceSemanticCheck::new(task_id, Some(accepting.clone()), None);
        let text = accepted
            .confirm("does the transition apply?")
            .await
            .expect("the gate allowed the call");
        assert_eq!(text, "YES");
        assert_eq!(
            checks_of(&accepting),
            1,
            "one confirmation checks the gate once"
        );
        chats.assert_async().await;
    }

    fn transition() -> SatisfiedTransition {
        SatisfiedTransition {
            flow_name: "Delivery".into(),
            instance_uri: "ad4m://flow/instance/1".into(),
            from_state: "identified".into(),
            to_state: "scoped".into(),
            evidence_ids: vec!["ad4m://task/1".into(), "ad4m://task/2".into()],
            evidence: vec![
                EvidenceItem {
                    id: "ad4m://task/1".into(),
                    class_name: "ns://Task".into(),
                    content: r#"{"id":"ad4m://task/1","title":"Ship parser","body":"We agreed on the scope in Tuesday's standup."}"#.into(),
                },
                EvidenceItem {
                    id: "ad4m://task/2".into(),
                    class_name: "ns://Task".into(),
                    content: r#"{"id":"ad4m://task/2","title":"Write tests"}"#.into(),
                },
            ],
            evidence_hash: "abc".into(),
            semantic_check: Some("The scope was agreed on.".into()),
            outputs: None,
        }
    }

    /// The central claim of the semantic check: the LLM sees the evidence's
    /// CONTENT, not a bare URI list — "agreed on" is only decidable from
    /// property values like the body text below.
    #[test]
    fn prompt_carries_flow_transition_hint_and_evidence_content() {
        let p = build_semantic_check_prompt(
            &transition(),
            "The scope was agreed on.",
            Some("A unit of work moving to done."),
        );
        for needle in [
            "## Flow: Delivery",
            "A unit of work moving to done.",
            "FROM: identified",
            "TO:   scoped",
            "The scope was agreed on.",
            "### ad4m://task/1 (ns://Task)",
            "We agreed on the scope in Tuesday's standup.",
            "### ad4m://task/2 (ns://Task)",
            "Write tests",
            "YES, NO, or UNCLEAR",
        ] {
            assert!(p.contains(needle), "prompt must contain {needle:?}:\n{p}");
        }
        let mut t = transition();
        t.evidence.clear();
        assert!(build_semantic_check_prompt(&t, "x", None).contains("(none)"));
    }

    #[test]
    fn oversized_evidence_is_truncated_not_dropped() {
        let mut t = transition();
        t.evidence[0].content =
            format!(r#"{{"id":"ad4m://task/1","body":"{}"}}"#, "x".repeat(5000));
        let p = build_semantic_check_prompt(&t, "hint", None);
        assert!(p.contains("…[truncated]"));
        // The second, small item survives untouched after a truncated first.
        assert!(p.contains("Write tests"));
        assert!(p.len() < 4000);
    }

    #[test]
    fn only_a_leading_yes_passes() {
        for yes in [
            "YES",
            "yes.",
            "Yes, the scope is clear.",
            "```\nYES\n```",
            "\n\n  YES",
        ] {
            assert!(semantic_check_passed(yes), "{yes:?} must pass");
        }
        // Only the prompt's own vocabulary passes: Y/TRUE/PASS are answers
        // the prompt never asked for and must not be treated as YES.
        for no in [
            "NO",
            "no",
            "UNCLEAR",
            "",
            "Y",
            "TRUE",
            "PASS",
            "Maybe yes",
            "The answer is YES",
            "```json\n```",
        ] {
            assert!(!semantic_check_passed(no), "{no:?} must not pass");
        }
    }
}
