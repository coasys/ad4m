use super::dedup::semantic_embedding_model;
use super::existing_budget::{existing_for_prompt, Compact};
use super::{
    apply_with_overlay, build_interpretation_input_showing, build_speaker_name_map, class_label,
    ensure_interpretation_task_for_model, existing_instance_context, existing_relation_links,
    identity_property, mint_scope_parents, normalize_identity, parse_interpretation_output,
    plan_interpretation_ops_resolved, resolve_already_present_with_strategy, DedupStrategy,
    ExistingInstances, ExistingLinks, InterpretationOp, InterpretationOutput,
    InterpretationRunCursor, TranscriptTurn,
};
use crate::agent::AgentContext;
use crate::ai_service::harness::flow_propose::{FlowProposalBuffer, FlowTransitionProposeProvider};
use crate::ai_service::harness::propose::{
    class_propose_shape_from_shacl, ProposalBuffer, ProposeWritesProvider,
};
use crate::ai_service::harness::provider::{
    is_read_only, BoundArgsProvider, FilteredProvider, ToolProvider, ToolSchema,
};
use crate::ai_service::harness::{run_with_tools_outcome, HarnessConfig};
use crate::perspectives::model_query::types::{ModelShape, Scope};
use crate::perspectives::perspective_instance::{PerspectiveInstance, SubjectClassOption};
use crate::types::LinkStatus;
use anyhow::Context;
use std::collections::HashMap;
use std::sync::Arc;

/// Max attempts for [`retry_interpretation_parse`]. Mirrors Flux's `LLMutils`
/// retry-×5 loop: local models occasionally emit half-valid JSON, so we ask
/// again a few times before giving up on the whole call.
pub const INTERPRETATION_MAX_ATTEMPTS: u8 = 5;

/// How much of an unparseable model response the debug log shows.
const RAW_LOG_CHARS: usize = 500;

/// How much of the previous parse error a retry prompt carries. A serde data
/// error can quote a value of the model's own answer, which can be long.
const PARSE_FEEDBACK_CHARS: usize = 200;

/// `error` cut to [`PARSE_FEEDBACK_CHARS`] characters, on a character boundary,
/// with `…` when something was cut.
fn cap_feedback(error: &str) -> String {
    match error.char_indices().nth(PARSE_FEEDBACK_CHARS) {
        Some((end, _)) => format!("{}…", &error[..end]),
        None => error.to_string(),
    }
}

/// One line on the single extra ask after a non-empty transcript parsed to
/// nothing and thinking is already off. It makes that call a different
/// request from the thinking-off retry that just returned no ops.
const ZERO_BASE_NUDGE: &str = "The transcript contains items to classify.";

/// Run `prompt_fn` up to [`INTERPRETATION_MAX_ATTEMPTS`] times, parsing each
/// response as an [`InterpretationOutput`] (instances plus flow proposals). Returns the first successful parse;
/// the last parse error propagates if every attempt fails. `prompt_fn` is an
/// async closure so callers can inject anything (real `AIService`, a canned
/// script, a mock) without a live LLM.
///
/// `prompt_fn` gets the attempt number and, after a parse failure, the reason
/// the last answer was rejected ([`with_parse_feedback`] adds it to the
/// prompt). A model that left out a required field answers the same way to an
/// unchanged prompt, so a bare resend does not recover it.
///
/// This is deliberately a thin generic wrapper: it never mutates state, and it
/// is the only place we tolerate LLM flake. Any bug in prompt assembly should
/// fail deterministically in [`build_interpretation_input`], not here.
pub async fn retry_interpretation_parse<F, Fut>(
    mut prompt_fn: F,
) -> anyhow::Result<InterpretationOutput>
where
    F: FnMut(u8, Option<String>) -> Fut,
    Fut: std::future::Future<Output = anyhow::Result<String>>,
{
    let mut last_err: Option<anyhow::Error> = None;
    // The parse error of the previous attempt, `None` after a failed call.
    let mut feedback: Option<String> = None;
    for attempt in 1..=INTERPRETATION_MAX_ATTEMPTS {
        let raw = match prompt_fn(attempt, feedback.take()).await {
            Ok(r) => r,
            Err(e) => {
                // A prompt that does not fit the window will not fit on a
                // retry. Surface it once so the caller can split the batch
                // instead of asking the model again.
                if crate::ai_service::prompt_does_not_fit(&e) {
                    return Err(e);
                }
                log::warn!("interpretation: prompt attempt {attempt} failed: {e:#}");
                last_err = Some(e);
                continue;
            }
        };
        match parse_interpretation_output(&raw) {
            Ok(output) => return Ok(output),
            Err(e) => {
                log::warn!(
                    "interpretation: parse attempt {attempt} failed: {e:#}; will retry (max {INTERPRETATION_MAX_ATTEMPTS})"
                );
                // The raw output is derived from the transcript: log only its head.
                log::debug!(
                    "interpretation: raw response that failed to parse ({} bytes), first {RAW_LOG_CHARS} chars: {}",
                    raw.len(),
                    raw.chars().take(RAW_LOG_CHARS).collect::<String>()
                );
                // A syntax error carries serde's position and the payload length
                // (see `parse_error_does_not_leak_llm_payload`). A data error from
                // `from_value` can quote a value of the answer, so the feedback is
                // capped; it goes only to the same model that wrote it.
                feedback = Some(cap_feedback(&format!("{e:#}")));
                last_err = Some(e);
            }
        }
    }
    Err(last_err.unwrap_or_else(|| {
        anyhow::anyhow!(
            "interpretation: failed after {INTERPRETATION_MAX_ATTEMPTS} attempts with no captured error"
        )
    }))
}

/// The prompt for one parse attempt: `prompt` itself on the first, and on a
/// retry `prompt` plus the reason the last answer was rejected, so the model
/// can correct that instead of repeating it.
pub(crate) fn with_parse_feedback(prompt: &str, feedback: Option<&str>) -> String {
    match feedback {
        None => prompt.to_string(),
        Some(why) => format!(
            "{prompt}\nYour previous answer was rejected: {why}. Answer again with the JSON \
             only, in the shape the instructions describe; every element carries `class`."
        ),
    }
}

/// One interpretation prompt: the request and response events, then the model
/// call. `allow_size_retry` is true in the parse loop, where a size problem
/// may add the thinking-off call, and false for the empty-answer retry and
/// the zero-base retry, which must not nest that call.
async fn prompt_interpretation_text(
    service: Option<&crate::ai_service::AIService>,
    completions: Option<&Arc<dyn crate::ai_service::harness::CompletionSource>>,
    model_id: &str,
    task_id: String,
    prompt: &str,
    stick_no_thinking: &std::sync::atomic::AtomicBool,
    allow_size_retry: bool,
    emit_ctx: Option<&crate::perspectives::auto_processor::events::InterpretationEmitContext>,
    debug_response: Option<&std::sync::Mutex<Option<String>>>,
) -> anyhow::Result<String> {
    use crate::perspectives::auto_processor::events::{
        emit, AutoProcessorEvent, AutoProcessorStep,
    };

    if let Some(ctx) = emit_ctx {
        emit(
            AutoProcessorEvent::new(
                &ctx.perspective_uuid,
                &ctx.processor_id,
                AutoProcessorStep::LlmRequestSent,
            )
            .with_agent_did(&ctx.agent_did)
            .with_items(&ctx.item_ids)
            .with_batch_key(&ctx.batch_key)
            .with_llm_input(prompt.to_string()),
        )
        .await;
    }

    // The model: the AI service, or the source a test passes (#1804).
    let text = match (completions, service) {
        (Some(source), _) => {
            let messages = [serde_json::json!({ "role": "user", "content": prompt })];
            source
                .complete(model_id, &messages, Vec::new())
                .await?
                .content
        }
        (None, Some(service)) => {
            service
                .prompt_interpretation_call(
                    task_id,
                    prompt.to_string(),
                    Some(stick_no_thinking),
                    allow_size_retry,
                )
                .await
                .context("AIService::prompt failed")?
                .text
        }
        (None, None) => anyhow::bail!("run_interpretation: no model source"),
    };

    if let Some(ctx) = emit_ctx {
        emit(
            AutoProcessorEvent::new(
                &ctx.perspective_uuid,
                &ctx.processor_id,
                AutoProcessorStep::LlmResponseReceived,
            )
            .with_agent_did(&ctx.agent_did)
            .with_items(&ctx.item_ids)
            .with_batch_key(&ctx.batch_key)
            .with_llm_output(text.clone()),
        )
        .await;
    }

    if let Some(slot) = debug_response {
        if let Ok(mut guard) = slot.lock() {
            *guard = Some(text.clone());
        }
    }
    Ok(text)
}

/// Drop [`InterpretationOp::Update`] ops whose new field values already match
/// the perspective's current state (per-property value-set equality). Small LLMs
/// occasionally re-emit an existing `existing` entry verbatim after being
/// taught the upsert path — that's a semantic no-op (a setter "set" of the same
/// value), and letting it through would clear-and-rewrite scalar links for
/// nothing, producing spurious link churn and confusing test placement counts.
///
/// Comparison happens on **decoded** values read back through `model_query` —
/// the same read path app code uses — so each property is resolved through its
/// own shape/getter (`resolveLanguage` and all), not hand-decoded on the
/// assumption every scalar is a `literal:`. The instance's current field values
/// are compared with what the model proposed; equal ⇒ the Update is a no-op.
///
/// Only Updates are considered: Creates are already deduped upstream by
/// [`filter_already_present`], and `AddLinks` is additive by design. If the
/// base isn't resolvable as an instance of `class` (or a proposed field isn't
/// present on it), we treat the op as "can't prove it's a no-op" and keep it.
/// Purely additive Updates (a property not yet set on the base) survive
/// naturally — the current value is absent, so it can't equal the proposal.
pub async fn strip_noop_updates(
    perspective: &PerspectiveInstance,
    shapes: &[ModelShape],
    ops: Vec<InterpretationOp>,
) -> anyhow::Result<Vec<InterpretationOp>> {
    let perspective = &perspective.processing_view();
    let mut kept = Vec::with_capacity(ops.len());
    for op in ops {
        let InterpretationOp::Update {
            base,
            class,
            values,
        } = &op
        else {
            kept.push(op);
            continue;
        };
        if shapes
            .iter()
            .all(|s| class_label(&s.target_class, shapes) != *class)
        {
            kept.push(op);
            continue;
        }

        // Read the instance's current state via the generic model-query read
        // path (decodes each property through its own getter), then locate the
        // row for this base.
        let props: Vec<&str> = values.keys().map(String::as_str).collect();
        let query = serde_json::json!({ "properties": props }).to_string();
        let result_json = perspective.model_query(class, &query).await.map_err(|e| {
            anyhow::anyhow!("strip_noop_updates: model_query({class}) failed: {e:#}")
        })?;
        let result: serde_json::Value = serde_json::from_str(&result_json).map_err(|e| {
            anyhow::anyhow!("strip_noop_updates: bad model_query result for {class}: {e:#}")
        })?;
        let current_row = result
            .get("instances")
            .and_then(|v| v.as_array())
            .and_then(|rows| {
                rows.iter()
                    .find(|r| r.get("id").and_then(|i| i.as_str()) == Some(base.as_str()))
            });

        // A no-op only if the base exists and every proposed field already holds
        // the proposed value (decoded equality). Missing row / missing field ⇒
        // keep the op.
        let all_noop = !values.is_empty()
            && current_row.is_some_and(|row| {
                values
                    .iter()
                    .all(|(name, new_value)| row.get(name) == Some(new_value))
            });

        if all_noop {
            log::debug!("interpretation: dropping no-op update on {base}");
        } else {
            kept.push(op);
        }
    }
    Ok(kept)
}

/// Collapse duplicate ops from a harness buffer drain against the perspective's
/// existing state — the same identity-property matching the classic path runs
/// via [`resolve_already_present_with_strategy`], but operating on raw
/// [`InterpretationOp`]s rather than [`ProposedInstance`]s.
///
/// - `Create` whose identity-property value (under [`normalize_identity`])
///   matches an existing instance of the same class is rewritten to an `Update`
///   on that existing base, preventing unbounded duplicate accretion when the
///   auto-processor re-proposes the same instance across passes.
/// - Intra-batch `Create` dedup: if two `Create`s in the same drain match on
///   (class, normalized identity), only the first survives.
/// - `AddLinks` whose `(source, predicate, target)` triples all exist in
///   `existing_links` are dropped entirely; partially-new link sets are
///   filtered down to the novel triples.
/// - `Update` ops pass through unchanged (their base already exists by
///   definition).
/// - A harness `Create` mints its base and the model links to it
///   (`propose_link_child`). When dedup turns that `Create` into an `Update`
///   or drops it, the source and target of every `AddLinks` are rewritten to
///   the base that stays (the existing row, or the first `Create` of the
///   batch), so no link names a row that is never written. A link that the
///   rewrite turns into a link from a row to itself is dropped.
pub(crate) fn dedup_ops_against_existing(
    ops: Vec<InterpretationOp>,
    existing: &ExistingInstances,
    shapes: &[ModelShape],
    existing_links: &ExistingLinks,
) -> Vec<InterpretationOp> {
    let identity_props: HashMap<String, String> = shapes
        .iter()
        .filter_map(|s| {
            identity_property(s).map(|idp| (class_label(&s.target_class, shapes), idp.name.clone()))
        })
        .collect();

    // Pre-existing graph identities → (normalized value → existing base), per class.
    let mut existing_norm_to_base: HashMap<String, HashMap<String, String>> = HashMap::new();
    for entries in existing.values() {
        for inst in entries {
            let Some(idp_name) = identity_props.get(&inst.class) else {
                continue;
            };
            // InstanceContext stores the identity value in `title`.
            let _ = idp_name; // identity prop name used for Create.values lookup below
            existing_norm_to_base
                .entry(inst.class.clone())
                .or_default()
                .entry(normalize_identity(&inst.title))
                .or_insert_with(|| inst.id.clone());
        }
    }

    // Intra-batch: (class, normalized identity) → base of the first Create
    // we kept, so a later same-key Create is dropped.
    let mut seen_in_batch: HashMap<String, HashMap<String, String>> = HashMap::new();
    // Minted base of a Create that dedup removed → the base that stays.
    let mut survivor: HashMap<String, String> = HashMap::new();

    let mut out = Vec::with_capacity(ops.len());
    for op in ops {
        match op {
            InterpretationOp::Create {
                base,
                class,
                values,
            } => {
                let Some(idp_name) = identity_props.get(&class) else {
                    // No identity property for this class — no dedup possible.
                    out.push(InterpretationOp::Create {
                        base,
                        class,
                        values,
                    });
                    continue;
                };
                let id_value = values.get(idp_name).and_then(|v| v.as_str()).unwrap_or("");
                if id_value.is_empty() {
                    out.push(InterpretationOp::Create {
                        base,
                        class,
                        values,
                    });
                    continue;
                }
                let normalized = normalize_identity(id_value);

                // Check against existing graph instances.
                if let Some(existing_base) = existing_norm_to_base
                    .get(&class)
                    .and_then(|m| m.get(&normalized))
                    .cloned()
                {
                    log::debug!(
                        "harness dedup: Create({class}, {:?}) → Update on existing {existing_base}",
                        id_value,
                    );
                    survivor.insert(base, existing_base.clone());
                    out.push(InterpretationOp::Update {
                        base: existing_base,
                        class,
                        values,
                    });
                    continue;
                }

                // Intra-batch dedup: drop if we already kept a Create with the
                // same (class, normalized identity) earlier in this drain.
                if let Some(kept) = seen_in_batch
                    .get(&class)
                    .and_then(|m| m.get(&normalized))
                    .cloned()
                {
                    log::debug!(
                        "harness dedup: dropping intra-batch duplicate Create({class}, {:?})",
                        id_value,
                    );
                    survivor.insert(base, kept);
                    continue;
                }
                seen_in_batch
                    .entry(class.clone())
                    .or_default()
                    .insert(normalized, base.clone());
                out.push(InterpretationOp::Create {
                    base,
                    class,
                    values,
                });
            }
            // Rewritten below, once every Create of the drain is seen: a link
            // may come before the Create whose base it names.
            op @ InterpretationOp::AddLinks { .. } => out.push(op),
            // Update ops pass through — their base already exists.
            op @ InterpretationOp::Update { .. } => out.push(op),
        }
    }
    let rewrite = |base: String| survivor.get(&base).cloned().unwrap_or(base);
    out.into_iter()
        .filter_map(|op| match op {
            InterpretationOp::AddLinks { source, links } => {
                let source = rewrite(source);
                let novel: Vec<_> = links
                    .into_iter()
                    .filter_map(|link| {
                        let was_loop = link.source == link.target;
                        let link = crate::types::Link {
                            source: rewrite(link.source),
                            predicate: link.predicate,
                            target: rewrite(link.target),
                        };
                        // Two rows of the batch were one row: the link between
                        // them would point the row at itself.
                        (was_loop || link.source != link.target).then_some(link)
                    })
                    .filter(|link| {
                        let predicate = link.predicate.clone().unwrap_or_default();
                        !existing_links.contains(&(
                            link.source.clone(),
                            predicate,
                            link.target.clone(),
                        ))
                    })
                    .collect();
                if novel.is_empty() {
                    log::debug!(
                        "harness dedup: dropping AddLinks on {source} — all triples already exist"
                    );
                    return None;
                }
                Some(InterpretationOp::AddLinks {
                    source,
                    links: novel,
                })
            }
            op => Some(op),
        })
        .collect()
}

/// Persist a planned set of [`InterpretationOp`]s into the perspective, inside a
/// single batch so a mid-write failure rolls back the whole run rather than
/// leaving a half-formed node.
///
/// Each op maps onto the same model-level write API app code uses:
///   * `Create` -> `create_subject` (constructor mints the type flag, then the
///     per-property setters run);
///   * `Update` -> `update_subject` (the same setters, no constructor — the node
///     is already of that class);
///   * `AddLinks` -> plain `add_links`, purely additive. Relation targets are
///     instance URIs, so there is nothing for a setter to encode, and a node may
///     hold many edges under one predicate (`hasMany`). These links are written
///     `Shared`, matching the default an SDNA action takes when it declares no
///     `local` flag.
pub async fn apply_interpretation_ops(
    perspective: &mut PerspectiveInstance,
    ops: &[InterpretationOp],
    context: &AgentContext,
) -> anyhow::Result<()> {
    // Nothing to write? bail before opening a batch — an empty run should be
    // a no-op, not a stray zero-diff commit.
    if ops.is_empty() {
        return Ok(());
    }

    let batch_id = perspective.create_batch().await;
    let mut apply_err: Option<anyhow::Error> = None;

    'apply: for op in ops {
        let step = match op {
            InterpretationOp::Create {
                base,
                class,
                values,
            } => perspective
                .create_subject_raw(
                    SubjectClassOption {
                        class_name: Some(class.clone()),
                        query: None,
                    },
                    base.clone(),
                    Some(serde_json::Value::Object(values.clone())),
                    Some(batch_id.clone()),
                    context,
                )
                .await
                .map(|_| ())
                .map_err(|e| {
                    anyhow::anyhow!(
                        "apply_interpretation_ops: create_subject({class}) failed: {e:#}"
                    )
                }),
            InterpretationOp::Update {
                base,
                class,
                values,
            } => perspective
                .update_subject_raw(
                    SubjectClassOption {
                        class_name: Some(class.clone()),
                        query: None,
                    },
                    base.clone(),
                    serde_json::Value::Object(values.clone()),
                    Some(batch_id.clone()),
                    context,
                )
                .await
                .map_err(|e| {
                    anyhow::anyhow!(
                        "apply_interpretation_ops: update_subject({class}) failed: {e:#}"
                    )
                }),
            InterpretationOp::AddLinks { links, .. } => {
                if links.is_empty() {
                    continue;
                }
                // Relation links are written `Shared`: the interpretation-facing
                // `ShapeRelation` carries no per-relation `local` flag today, so
                // there is nothing to honour. If local relations are added to the
                // shape model, thread that status onto `AddLinks` and use it here.
                perspective
                    .add_links(
                        links.clone(),
                        LinkStatus::Shared,
                        Some(batch_id.clone()),
                        context,
                    )
                    .await
                    .map(|_| ())
                    .map_err(|e| {
                        anyhow::anyhow!("apply_interpretation_ops: add_links failed: {e:#}")
                    })
            }
        };
        if let Err(e) = step {
            apply_err = Some(e);
            break 'apply;
        }
    }

    if let Some(e) = apply_err {
        // Drop the half-built batch so it does not sit in `batch_store` for
        // BATCH_TIMEOUT_SECS. `commit_batch` removes the batch itself on
        // success, but a mid-loop op failure never reaches it.
        let _ = perspective.discard_batch(&batch_id).await;
        return Err(e);
    }

    match perspective.commit_batch(batch_id.clone(), context).await {
        Ok(_) => Ok(()),
        Err(e) => {
            // Defense-in-depth: `commit_batch` already removes the batch on
            // entry (perspective_instance.rs `commit_batch`), so this is a
            // no-op today. Kept explicit so the invariant "no lingering batch
            // on any error path from apply_interpretation_ops" survives future
            // changes to `commit_batch`'s control flow.
            let _ = perspective.discard_batch(&batch_id).await;
            Err(anyhow::anyhow!(
                "apply_interpretation_ops: commit_batch failed: {e:#}"
            ))
        }
    }
}

/// end-to-end interpretation driver. Wires everything: build the input from
/// shapes' hints + transcript, call `AIService::prompt` on the registered
/// interpretation task, retry parsing up to 5×, plan the writes, then apply them
/// through `create_subject` / `update_subject` / `add_links` — the same pipeline
/// app code uses, reading each class's `ad4m://constructor` + per-property
/// `ad4m://setter` actions from the SDNA. Returns the base URIs of the affected
/// instances (created, updated, or given new relations); the links are owned by
/// `create_subject` / `update_subject`, not this function.
///
/// The run is tree-aware: the model is shown the instances already in the graph
/// (`id` + identity value per class), so it can
///   * skip re-proposing a known item (soft dedup, hard-enforced by
///     [`filter_already_present`]),
///   * *attach* to one by emitting its `id` — routed to the update path so an
///     existing node is refined instead of duplicated,
///   * *grow* the graph by referencing another instance (existing `id` or a
///     `new:<Class>:<n>` sibling minted in the same response) from a relation
///     field, which [`plan_interpretation_ops_with_context`] resolves into real
///     links.
///
/// The `shapes` argument is exactly the classes to consider — callers pick
/// which subject classes to interpret into (usually all classes carrying an
/// `interpretation_hint`). `base_prefix` is the URI namespace under which new
/// instance identities are minted, e.g. `"soa://ext/"`.
///
/// Link status is no longer a caller choice: it now derives from the SDNA's
/// `local` flags via `create_subject`, exactly like app code. The classes must
/// be registered as real subject classes in the perspective (constructor +
/// setter actions) or `create_subject` errors with "No SHACL constructor
/// found".
pub async fn run_interpretation(
    perspective: &mut PerspectiveInstance,
    shapes: &[ModelShape],
    transcript: &[TranscriptTurn],
    base_prefix: &str,
    context: &AgentContext,
    scope: Option<&Scope>,
) -> anyhow::Result<Vec<String>> {
    run_interpretation_with_strategy(
        perspective,
        shapes,
        transcript,
        base_prefix,
        context,
        &DedupStrategy::default(),
        scope,
    )
    .await
}

/// [`run_interpretation`] with live mid-pass telemetry.
///
/// Identical pipeline and defaults to [`run_interpretation`]; the only
/// difference is that `emit_ctx`, when `Some`, makes the engine emit
/// `LlmRequestSent` (with the prompt) and `LlmResponseReceived` (with the
/// response) around the model call.
///
/// Exists because the one-shot WS path had no way to reach that plumbing.
/// The parameters already existed on
/// [`run_interpretation_with_strategy_and_model`], but reaching them meant a
/// call site spelling out eleven arguments — nine of which are the defaults
/// [`run_interpretation`] already picks — so the handler either duplicated
/// those defaults (and drifted from them) or the one-shot path stayed silent.
/// It stayed silent — so a caller blocked on `runInterpretation` observed no
/// progress at all, while the same work under a standing watch produced a full
/// step stream.
///
/// `mint_scopes` are written in the commit that writes each created base; see
/// [`run_interpretation_with_strategy_and_model_linked`].
#[allow(clippy::too_many_arguments)]
pub async fn run_interpretation_observed(
    perspective: &mut PerspectiveInstance,
    shapes: &[ModelShape],
    transcript: &[TranscriptTurn],
    base_prefix: &str,
    context: &AgentContext,
    scope: Option<&Scope>,
    emit_ctx: Option<&crate::perspectives::auto_processor::events::InterpretationEmitContext>,
    mint_scopes: &[Scope],
) -> anyhow::Result<Vec<String>> {
    run_interpretation_with_strategy_and_model_linked(
        perspective,
        shapes,
        transcript,
        base_prefix,
        context,
        &DedupStrategy::default(),
        None,
        scope,
        None,
        false,
        emit_ctx,
        None,
        mint_scopes,
    )
    .await
    .map(|out| out.bases)
}

/// [`run_interpretation`] with an explicit [`DedupStrategy`] — same pipeline,
/// but the identity-dedup safety net switches between normalized-string
/// matching (default) and semantic (embedding-based) matching per call.
///
/// This is the shape the future AutoProcessor / activity-runner uses to plug
/// in a per-neighbourhood policy without touching the interpretation models
/// themselves; [`run_interpretation`] is just this call with
/// [`DedupStrategy::default`], so all existing callers observe zero behaviour
/// change.
pub async fn run_interpretation_with_strategy(
    perspective: &mut PerspectiveInstance,
    shapes: &[ModelShape],
    transcript: &[TranscriptTurn],
    base_prefix: &str,
    context: &AgentContext,
    dedup_strategy: &DedupStrategy,
    scope: Option<&Scope>,
) -> anyhow::Result<Vec<String>> {
    run_interpretation_with_strategy_and_model(
        perspective,
        shapes,
        transcript,
        base_prefix,
        context,
        dedup_strategy,
        None,
        scope,
        None,
        false,
        None,
        None,
    )
    .await
    .map(|out| out.bases)
}

/// [`run_interpretation_with_strategy`] with an optional per-call LLM model
/// override — routes the interpretation prompt through the AI-task DB row
/// bound to `model_override` (falling back to the shared default row when
/// `None`).
///
/// `model_override = None` reuses the exact task row every existing caller
/// already uses, so behaviour is unchanged for all non-processor callers.
/// Optional live-debug capture for a single interpretation pass — the raw
/// prompt fed to the LLM and its response, verbatim. Populated only when the
/// caller opts in via `emit_debug_events`. Kept out of the base `Vec<String>`
/// return so a normal pass does not carry tens of KB of prompt text through
/// every call site.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InterpretationDebug {
    pub prompt: String,
    pub response: String,
}

/// Enhanced outcome of one interpretation pass: the affected instance bases
/// (create/update/relations touched) plus optional live-debug capture.
///
/// This is the shape `run_interpretation_with_strategy_and_model` returns
/// now; delegators (`run_interpretation`, `run_interpretation_with_strategy`)
/// preserve their `Vec<String>` return by extracting `.bases`.
#[derive(Debug, Clone)]
pub struct InterpretationOutcome {
    pub bases: Vec<String>,
    pub debug: Option<InterpretationDebug>,
    /// URIs of the `FlowTransitionProposal`s the deterministic flow pass
    /// minted after this pass's writes were committed.
    pub flow_proposals: Vec<String>,
    /// How the pass ran ([`RUN_MODE_SINGLE_SHOT`], [`RUN_MODE_HARNESS`] or
    /// [`RUN_MODE_FALLBACK`]), as its run record says.
    pub mode: &'static str,
}

/// The run record's `mode` for a single-shot pass.
pub const RUN_MODE_SINGLE_SHOT: &str = "single-shot";
/// The run record's `mode` for a harness pass.
pub const RUN_MODE_HARNESS: &str = "harness";
/// The run record's `mode` for a harness pass that fell back to single-shot.
pub const RUN_MODE_FALLBACK: &str = "fallback";

/// [`run_interpretation_with_strategy`] with a per-call model override.
///
/// A batch whose prompt does not fit the model window is split in half and
/// each half is run on its own. See [`super::overflow`].
#[allow(clippy::too_many_arguments)] // interpretation run wires every pipeline knob from the caller
pub async fn run_interpretation_with_strategy_and_model(
    perspective: &mut PerspectiveInstance,
    shapes: &[ModelShape],
    transcript: &[TranscriptTurn],
    base_prefix: &str,
    context: &AgentContext,
    dedup_strategy: &DedupStrategy,
    model_override: Option<&str>,
    scope: Option<&Scope>,
    cursor: Option<&InterpretationRunCursor>,
    emit_debug_events: bool,
    emit_ctx: Option<&crate::perspectives::auto_processor::events::InterpretationEmitContext>,
    flow_filter: Option<&[String]>,
) -> anyhow::Result<InterpretationOutcome> {
    run_interpretation_with_strategy_and_model_linked(
        perspective,
        shapes,
        transcript,
        base_prefix,
        context,
        dedup_strategy,
        model_override,
        scope,
        cursor,
        emit_debug_events,
        emit_ctx,
        flow_filter,
        &[],
    )
    .await
}

/// [`run_interpretation_with_strategy_and_model`] that also writes each
/// created base's mint-scope links in the commit that writes the base. Every
/// entry of `mint_scopes` must be [`Scope::Raw`].
#[allow(clippy::too_many_arguments)]
pub async fn run_interpretation_with_strategy_and_model_linked(
    perspective: &mut PerspectiveInstance,
    shapes: &[ModelShape],
    transcript: &[TranscriptTurn],
    base_prefix: &str,
    context: &AgentContext,
    dedup_strategy: &DedupStrategy,
    model_override: Option<&str>,
    scope: Option<&Scope>,
    cursor: Option<&InterpretationRunCursor>,
    emit_debug_events: bool,
    emit_ctx: Option<&crate::perspectives::auto_processor::events::InterpretationEmitContext>,
    flow_filter: Option<&[String]>,
    mint_scopes: &[Scope],
) -> anyhow::Result<InterpretationOutcome> {
    super::overflow::split_overflowing_batch(
        perspective,
        shapes,
        transcript,
        base_prefix,
        context,
        dedup_strategy,
        model_override,
        scope,
        cursor,
        emit_debug_events,
        emit_ctx,
        flow_filter,
        RUN_MODE_SINGLE_SHOT,
        None,
        mint_scopes,
    )
    .await
}

/// One single-shot pass over the whole `transcript`, with no split; `mode`
/// and `completions` as in [`super::overflow::split_overflowing_batch`].
#[allow(clippy::too_many_arguments)]
pub(super) async fn run_interpretation_once(
    perspective: &mut PerspectiveInstance,
    shapes: &[ModelShape],
    transcript: &[TranscriptTurn],
    base_prefix: &str,
    context: &AgentContext,
    dedup_strategy: &DedupStrategy,
    model_override: Option<&str>,
    scope: Option<&Scope>,
    cursor: Option<&InterpretationRunCursor>,
    emit_debug_events: bool,
    emit_ctx: Option<&crate::perspectives::auto_processor::events::InterpretationEmitContext>,
    flow_filter: Option<&[String]>,
    mode: &'static str,
    completions: Option<Arc<dyn crate::ai_service::harness::CompletionSource>>,
    mint_scopes: &[Scope],
) -> anyhow::Result<InterpretationOutcome> {
    run_single_shot(
        perspective,
        shapes,
        transcript,
        base_prefix,
        context,
        dedup_strategy,
        model_override,
        scope,
        cursor,
        emit_debug_events,
        emit_ctx,
        flow_filter,
        mode,
        completions,
        mint_scopes,
    )
    .await
}

/// The single-shot pass, with the `mode` its run record gets.
#[allow(clippy::too_many_arguments)]
async fn run_single_shot(
    perspective: &mut PerspectiveInstance,
    shapes: &[ModelShape],
    transcript: &[TranscriptTurn],
    base_prefix: &str,
    context: &AgentContext,
    dedup_strategy: &DedupStrategy,
    model_override: Option<&str>,
    scope: Option<&Scope>,
    cursor: Option<&InterpretationRunCursor>,
    emit_debug_events: bool,
    emit_ctx: Option<&crate::perspectives::auto_processor::events::InterpretationEmitContext>,
    flow_filter: Option<&[String]>,
    mode: &'static str,
    completions: Option<Arc<dyn crate::ai_service::harness::CompletionSource>>,
    mint_scopes: &[Scope],
) -> anyhow::Result<InterpretationOutcome> {
    // Refuse a scope that cannot be linked before the model call, not after it.
    mint_scope_parents(mint_scopes)?;
    // The task row `prompt` reads (see `ensure_interpretation_task_for_model`).
    let task = ensure_interpretation_task_for_model(model_override)?;
    let interpretation_started = std::time::Instant::now();
    let class_names: Vec<String> = shapes
        .iter()
        .map(|s| class_label(&s.target_class, shapes))
        .collect();
    log::info!(
        "🧠 interpretation start strategy={:?} model={} classes={:?} transcript_turns={}",
        dedup_strategy,
        model_override.unwrap_or("<default>"),
        class_names,
        transcript.len()
    );
    // Symmetry rule (see rust-executor/LOGGING.md): every `start` info
    // line gets exactly one companion — `done` on success, `failed` on
    // error. Wrap the fallible body so failures also produce a log line
    // instead of leaving a dangling `start`.
    let outcome_result: anyhow::Result<InterpretationOutcome> = async {
        // Existing-instance snapshot: gives the model both the `id` handle to
        // upsert/reference (so it can refine or link an existing node instead of
        // duplicating) and the identity value to recognise it by. This one
        // id-keyed map is the single source: the prompt, the dedup safety net, and
        // Create-vs-Update routing all project what they need from it, so every
        // path agrees on what counts as "existing".
        let existing_ctx = existing_instance_context(perspective, shapes, scope).await?;
        // The relation edges already in the graph, so a repeated continuous pass
        // does not re-emit a link that already exists (James #883 #4). Additive
        // AddLinks would otherwise duplicate the edge — and its reifier node, whose
        // IRI hashes in the link timestamp — on every pass.
        let existing_links = existing_relation_links(perspective, shapes).await?;
        // class local name → identity property name, for the deterministic
        // safety-net below. Classes with no identity property are omitted.
        let identity_props: HashMap<String, String> = shapes
            .iter()
            .filter_map(|s| {
                identity_property(s)
                    .map(|idp| (class_label(&s.target_class, shapes), idp.name.clone()))
            })
            .collect();
        // Slice 10.3c — Model C becomes end-to-end flow-aware. Flow context
        // loads silently-empty on I/O failure so a broken flow-definition
        // never blinds the extraction pass; the fallback is byte-for-byte
        // the pre-slice-10.2 prompt shape.
        //
        // Flow subjects = the records the prompt shows as `existing` (#1257);
        // see [`flow_subjects_for_pass`].
        let flow_subjects = flow_subjects_for_pass(&existing_ctx, scope);
        let active_flows = crate::perspectives::flow_context::gather_active_flow_contexts(
            perspective,
            context,
            &flow_subjects,
            flow_filter,
        )
        .await;
        let speaker_names = build_speaker_name_map(transcript);
        // The prompt shows a budgeted, compact view of `existing` (#1804);
        // everything after the model's answer still reads the full set.
        let embed_model = semantic_embedding_model(dedup_strategy);
        let shown = existing_for_prompt(
            &task,
            shapes,
            transcript,
            &existing_ctx,
            &active_flows,
            &speaker_names,
            base_prefix,
            embed_model.as_deref(),
            Compact::Yes,
            // The answer always goes through `resolve_already_present*`.
            true,
        )
        .await;
        let prompt = build_interpretation_input_showing(
            shapes,
            transcript,
            &shown.shown,
            &active_flows,
            &speaker_names,
            Some(shown.counts(true)),
        );

        // The model: the AI service, or the source a test passes.
        let service = match &completions {
            Some(_) => None,
            None => Some(
                crate::ai_service::AIService::global_instance()
                    .await
                    .map_err(|e| {
                        anyhow::anyhow!("run_interpretation: AIService not ready: {e:#}")
                    })?,
            ),
        };

        // Mid-pass observability (Nico 2026-08-20 + CodeRabbit #903 CR #6):
        // `LlmRequestSent` fires right before EACH model call and
        // `LlmResponseReceived` fires right after EACH successful prompt
        // response — including responses that later fail parsing, so a UI
        // can diagnose why a retry happened. Both live inside
        // [`prompt_interpretation_text`], which the parse loop and the
        // empty-answer retry share. Emitting them once around the whole
        // loop would hide any raw response that was not the one we kept.
        //
        // `debug_response_capture` retains the raw response kept for
        // `InterpretationRun` persistence — the same value that ends up
        // on the run node's `debugResponse` scalar. The parse loop replaces
        // it on every successful prompt. The empty-answer retry replaces it
        // only when that retry's text parses; a retry that does not parse
        // leaves the first answer.
        let debug_response_capture: std::sync::Arc<std::sync::Mutex<Option<String>>> =
            std::sync::Arc::new(std::sync::Mutex::new(None));
        // One no-reasoning retry per pass inside the parse loop. Once a pass
        // falls back, later parse retries stay there. A parsed empty answer
        // after that fallback is asked once more here, with thinking left off.
        let stick_no_thinking = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
        // The prompt of the latest parse attempt: with the retry line, the kept
        // answer was sampled from that text, not from `prompt`.
        let parse_prompt: std::sync::Arc<std::sync::Mutex<Option<String>>> =
            std::sync::Arc::new(std::sync::Mutex::new(None));
        let mut parsed = retry_interpretation_parse(|_attempt, feedback| {
            let service = service.clone();
            let completions = completions.clone();
            let model_id = task.model_id.clone();
            let task_id = task.task_id.clone();
            let prompt = with_parse_feedback(&prompt, feedback.as_deref());
            if let Ok(mut slot) = parse_prompt.lock() {
                *slot = Some(prompt.clone());
            }
            let capture = debug_response_capture.clone();
            let emit_ctx_cloned = emit_ctx.cloned();
            let stick_no_thinking = stick_no_thinking.clone();
            async move {
                prompt_interpretation_text(
                    service.as_ref(),
                    completions.as_ref(),
                    &model_id,
                    task_id,
                    &prompt,
                    &stick_no_thinking,
                    true,
                    emit_ctx_cloned.as_ref(),
                    emit_debug_events.then_some(capture.as_ref()),
                )
                .await
            }
        })
        .await?;
        // A parsed answer with nothing in it, on a pass that had transcript
        // items, is asked once more. This is not the parse loop (that one
        // retries bad JSON up to five times). When thinking is still on, the
        // extra call leaves it on. When thinking is already off, the same
        // call adds one line so the request is not the one that just
        // returned nothing. One extra call either way, then the pass plans
        // whatever came back.
        //
        // This branch is only an empty parse: no instances and no flow
        // proposals. That plans no ops, so the pass would write 0 bases.
        // An answer that named instances and then lost them in
        // `resolve_already_present` or `strip_noop_updates` is not empty.
        // Those answers are "nothing to add" and are not asked again.
        // The debug prompt is the text the kept answer was sampled from.
        // A retry that parses replaces it. A retry that does not parse, or
        // that does not fit, leaves the original.
        let mut debug_prompt = emit_debug_events.then(|| {
            parse_prompt
                .lock()
                .ok()
                .and_then(|slot| slot.clone())
                .unwrap_or_else(|| prompt.clone())
        });
        if parsed.instances.is_empty()
            && parsed.flow_proposals.is_empty()
            && !transcript.is_empty()
        {
            let processor = emit_ctx
                .map(|ctx| ctx.processor_id.as_str())
                .or(cursor.map(|cursor| cursor.processor.as_str()))
                .unwrap_or("-");
            let perspective_uuid = emit_ctx
                .map(|ctx| ctx.perspective_uuid.as_str())
                .unwrap_or(perspective.uuid.as_str());
            let nudged = stick_no_thinking.load(std::sync::atomic::Ordering::Relaxed);
            let ask = if nudged {
                format!("{prompt}\n{ZERO_BASE_NUDGE}")
            } else {
                prompt.clone()
            };
            if nudged {
                log::warn!(
                    "interpretation: retrying once more: non-empty transcript, 0 bases processor={processor} perspective={perspective_uuid} transcript_items={}",
                    transcript.len()
                );
            } else {
                log::warn!(
                    "interpretation: empty answer with transcript items; retrying once processor={processor} perspective={perspective_uuid} transcript_items={}",
                    transcript.len()
                );
            }
            let previous_debug = emit_debug_events
                .then(|| {
                    debug_response_capture
                        .lock()
                        .ok()
                        .and_then(|slot| slot.clone())
                })
                .flatten();
            match prompt_interpretation_text(
                service.as_ref(),
                completions.as_ref(),
                &task.model_id,
                task.task_id.clone(),
                &ask,
                &stick_no_thinking,
                false,
                emit_ctx,
                emit_debug_events.then_some(debug_response_capture.as_ref()),
            )
            .await
            {
                Ok(text) => match parse_interpretation_output(&text) {
                    Ok(retry) => {
                        log::warn!(
                            "interpretation: empty-answer retry found instances={} flow_proposals={}",
                            retry.instances.len(),
                            retry.flow_proposals.len()
                        );
                        if let Some(stored) = debug_prompt.as_mut() {
                            *stored = ask.clone();
                        }
                        parsed = retry;
                    }
                    Err(error) => {
                        if emit_debug_events {
                            if let Ok(mut slot) = debug_response_capture.lock() {
                                *slot = previous_debug;
                            }
                        }
                        log::warn!(
                            "interpretation: empty-answer retry found instances=0 flow_proposals=0 error={error}"
                        );
                    }
                },
                Err(error) => {
                    // The nudge is a few tokens. A prompt that just fit can
                    // miss the output floor once that line is added. The
                    // source still fits: the thinking-off reply came back.
                    // Keep the empty answer. Returning this error would
                    // retire a single item as oversized.
                    if nudged && crate::ai_service::prompt_does_not_fit(&error) {
                        log::warn!(
                            "interpretation: zero-base retry does not fit the window; keeping the empty answer processor={processor} perspective={perspective_uuid}"
                        );
                    } else {
                        log::warn!(
                            "interpretation: empty-answer retry found instances=0 flow_proposals=0 error={error}"
                        );
                        return Err(error);
                    }
                }
            }
        }
        let InterpretationOutput {
            instances,
            flow_proposals: llm_proposals,
        } = parsed;
        // Handles (`P3`) back to full ids.
        let instances = shown.handles.resolve(instances, shapes);

        // Hard dedup guarantee: even if the model ignored the `existing` hint, an
        // already-present (class, identity value) never becomes a *new* instance.
        // Updates (proposals carrying an `id`) bypass this — they name a specific
        // target. Rather than *drop* duplicates (which would shift later
        // `new:<Class>:<n>` ordinals — James #883), we TAG every proposal in
        // emission order with its `Resolution`; the planner indexes all of them for
        // ordinal resolution but writes ops only for the kept ones.
        let resolved = resolve_already_present_with_strategy(
            instances,
            &existing_ctx,
            &identity_props,
            dedup_strategy,
        )
        .await?;

        let planned = plan_interpretation_ops_resolved(
            shapes,
            &resolved,
            base_prefix,
            &existing_ctx,
            &existing_links,
        );
        // Filter no-op Updates: the LLM occasionally re-emits an unchanged existing
        // entry, and applying that would clear-and-rewrite scalar links for nothing.
        let ops = strip_noop_updates(perspective, shapes, planned).await?;

        // Apply the writes AND the provenance overlay (#883): every create/update
        // also instantiates/updates an `InterpretationOverlay` over the same base
        // (kind + run + `inferred/<p>` snapshot), and the human-divergence gate keeps
        // real writes only where the value is still the LLM's own. One
        // `InterpretationRun` is minted per pass and threaded onto every overlay.
        let run_id = uuid::Uuid::new_v4().to_string();
        let ran_at = chrono::Utc::now().timestamp_millis().to_string();
        // Build the debug capture struct once so the shared cell's contents live
        // exactly one hop: extracted here, cloned into the meta persisted on the
        // run node, and returned to the caller for the live event.
        let debug = if emit_debug_events {
            let response = debug_response_capture
                .lock()
                .ok()
                .and_then(|slot| slot.clone())
                .unwrap_or_default();
            Some(InterpretationDebug {
                prompt: debug_prompt.unwrap_or_else(|| prompt.clone()),
                response,
            })
        } else {
            None
        };
        let (bases, flow_proposals) = apply_ops_and_run_flow_passes(
            perspective,
            shapes,
            ops,
            &task,
            run_id,
            ran_at,
            context,
            cursor,
            debug.as_ref(),
            Some(mode),
            &llm_proposals,
            &flow_subjects,
            flow_filter,
            mint_scopes,
        )
        .await?;

        Ok(InterpretationOutcome {
            bases,
            debug,
            flow_proposals,
            mode,
        })
    }
    .await;
    match outcome_result {
        Ok(outcome) => {
            log::info!(
                "✅ 🧠 interpretation done model={} latency={}ms bases_written={} flow_proposals={}",
                model_override.unwrap_or("<default>"),
                interpretation_started.elapsed().as_millis(),
                outcome.bases.len(),
                outcome.flow_proposals.len()
            );
            Ok(outcome)
        }
        Err(e) => {
            // A prompt that does not fit is split by the caller; that is
            // recovery, not a failure an operator must see.
            let level = if crate::ai_service::prompt_does_not_fit(&e) {
                log::Level::Debug
            } else {
                log::Level::Error
            };
            log::log!(
                level,
                "❌ 🧠 interpretation failed model={} latency={}ms err={e:#}",
                model_override.unwrap_or("<default>"),
                interpretation_started.elapsed().as_millis(),
            );
            Err(e)
        }
    }
}

/// The subjects whose live flows go into an interpretation prompt: the ids of
/// the records the prompt shows the model as `existing` (the candidates it
/// may update), plus the dedup `scope`'s anchor when there is one. Sorted and
/// deduplicated so the prompt is deterministic.
///
/// A `FlowInstance`'s subject is the record it governs (a task's URI), so
/// flow context is keyed on records, not on what the run consumed. The
/// auto-processor's `cursor.sources` are turn hashes (`turn_id`), which never
/// match a subject: keying on them left every auto-processor prompt without
/// flow context (#1257). They are not used here; they stay the cursor's record
/// of the turns this run processed.
///
/// The bound from the #929 review (J#1: never sweep every flow in the
/// perspective) holds: `existing` is already limited by the same dedup scope,
/// and a flow can only matter to a record the model might update. The scope
/// anchor keeps what the manual path (scope, no cursor) loaded before.
pub(crate) fn flow_subjects_for_pass(
    existing: &ExistingInstances,
    scope: Option<&Scope>,
) -> Vec<String> {
    let mut subjects: Vec<String> = existing
        .values()
        .flatten()
        .map(|inst| inst.id.clone())
        .chain(
            scope
                .map(crate::perspectives::flow_context::scope_subject)
                .map(str::to_string),
        )
        .filter(|s| !s.is_empty())
        .collect();
    subjects.sort();
    subjects.dedup();
    subjects
}

/// Shared tail of both interpretation paths (single-shot strategy and the
/// tool-calling harness): capture the created bases from the planned ops
/// **before** they move into the apply, apply with overlay, run the spawn pass
/// on the created items, then the flow proposal pass on the relevant subjects.
///
/// Extracted so the capture-before-move ordering — the one place the flow
/// wiring reasons about a value taken before a move — is a single testable
/// unit instead of a convention duplicated at two call sites. Returns
/// `(bases, flow_proposals)`.
///
/// Spawn runs before the proposal pass: a freshly created item whose class is
/// in some flow's `inputTypes` gets its `FlowInstance` minted now, so the
/// flow's first-state `requires` are evaluated against this run's own evidence
/// in the same pass rather than the next one.
#[allow(clippy::too_many_arguments)]
pub(crate) async fn apply_ops_and_run_flow_passes(
    perspective: &mut PerspectiveInstance,
    shapes: &[ModelShape],
    ops: Vec<InterpretationOp>,
    task: &crate::types::AITask,
    run_id: String,
    ran_at: String,
    context: &AgentContext,
    cursor: Option<&InterpretationRunCursor>,
    debug: Option<&crate::perspectives::interpretation::InterpretationDebug>,
    mode: Option<&str>,
    llm_proposals: &[crate::perspectives::interpretation::LlmFlowProposal],
    flow_subjects: &[String],
    flow_filter: Option<&[String]>,
    mint_scopes: &[Scope],
) -> anyhow::Result<(Vec<String>, Vec<String>)> {
    // Captured before `ops` moves into the apply: the spawn pass below is
    // scoped to *created* instances (design §10 v1), and the returned
    // `bases` mix created and updated indistinguishably.
    let created = crate::perspectives::flow_spawn::created_bases_of(&ops);
    let bases = apply_with_overlay(
        perspective,
        shapes,
        ops,
        task,
        run_id,
        ran_at,
        context,
        cursor,
        debug,
        mode,
        mint_scopes,
    )
    .await?;

    let spawned = crate::perspectives::flow_spawn::run_flow_spawn_pass(
        perspective,
        &created,
        context,
        flow_filter,
    )
    .await;
    if !spawned.is_empty() {
        log::info!(
            "🌱 interpretation: spawned {} flow instance(s) on new items",
            spawned.len()
        );
    }

    // The affected instance base URIs (created, updated, or given new
    // relations). Links are owned by `create_subject` / `update_subject`.
    let flow_proposals = run_flow_post_pass(
        perspective,
        &bases,
        flow_subjects,
        context,
        llm_proposals,
        &task.task_id,
        flow_filter,
    )
    .await;
    Ok((bases, flow_proposals))
}

/// Shared flow post-processing for both interpretation paths (single-shot
/// strategy and harness): the LLM's writes are on the graph now, so
/// re-evaluate the guards of every flow anchored on `subjects` — the union
/// of what this pass wrote (`bases`) and what the LLM was shown
/// (`flow_subjects`, see [`flow_subjects_for_pass`]). The LLM's own
/// proposals only contribute a rationale; the semantic check reuses the
/// extraction task so both share one worker and billing scope.
///
/// The subject set is bounded to: everything the pass wrote plus everything
/// the LLM was shown flow context for, deduplicated. Never empty-by-accident
/// on a pass that did work, never a sweep.
async fn run_flow_post_pass(
    perspective: &mut PerspectiveInstance,
    bases: &[String],
    flow_subjects: &[String],
    context: &AgentContext,
    llm_proposals: &[crate::perspectives::interpretation::LlmFlowProposal],
    task_id: &str,
    flow_filter: Option<&[String]>,
) -> Vec<String> {
    let mut subjects: Vec<String> = bases.to_vec();
    for s in flow_subjects {
        if !subjects.contains(s) {
            subjects.push(s.clone());
        }
    }
    let semantic_check = crate::perspectives::flow_semantic_check::AIServiceSemanticCheck {
        task_id: task_id.to_string(),
    };
    let minted = crate::perspectives::flow_evaluator::run_engine_proposal_pass(
        perspective,
        &subjects,
        context,
        llm_proposals,
        Some(&semantic_check),
        flow_filter,
    )
    .await;

    // Sweep straight after minting: with the default `{ n: 1 }` rule a freshly
    // satisfied transition has already settled by the time the mint returns,
    // and this is what records it — the cache write and the fired marks.
    // Higher thresholds leave the proposal live for other agents' votes.
    // The sweep takes the flow lock; the mint above does not, so a vote is
    // never held up behind the semantic check's LLM call.
    let lock = perspective.flow_pass_lock.clone();
    let _passes = lock.lock().await;
    let recorded = crate::perspectives::flow_instance::pass::run_flow_consensus_pass(
        perspective,
        None,
        context,
        flow_filter,
        None,
    )
    .await;
    for outcome in &recorded {
        log::info!(
            "🔥 flow settled: {} {} → {} (by {:?})",
            outcome.instance_uri,
            outcome.from_state,
            outcome.to_state,
            outcome.voters
        );
    }
    crate::perspectives::flow_instance::pass::run_flow_pass_for_co_owners(
        perspective,
        context,
        flow_filter,
        None,
    )
    .await;

    minted
}

/// Harness-dispatched interpretation pass — the tool-calling alternative to
/// [`run_interpretation_with_strategy_and_model`]. Same inputs/outputs, but
/// the LLM sees a live tool surface (`{Class}_query`, `{Class}_get`,
/// `{Class}_propose_create`, `{Class}_propose_link_child`, …) and drives the
/// extraction by tool calls rather than by emitting one big JSON blob.
///
/// Design v3 §6: writes only cross the overlay gate at pass boundary — the
/// LLM's `_propose_*` calls buffer [`InterpretationOp`]s; when the harness
/// loop terminates (plain answer or budget exhausted), the buffer drains
/// straight into [`apply_with_overlay`] with the same run-id + task threading
/// the single-shot path uses.
///
/// When `dedup_on_drain` is `false` (the WS-RPC one-shot default), the
/// buffer flows straight into the overlay gate — the harness trusts the
/// LLM to query-first. When `true` (the auto-processor's recurrent path),
/// the drained ops pass through [`dedup_ops_against_existing`] before
/// `apply_with_overlay`: `Create`s whose identity matches an existing
/// instance collapse to `Update`s, intra-batch duplicate `Create`s are
/// dropped, and `AddLinks` whose triples already exist are filtered out.
/// This bounds duplicate accretion on the indefinitely-running processor.
///
/// **Fallback (#1804).** The pass runs single-shot one time on the same
/// batch, with `dedup_strategy` and `emit_debug_events`, when the harness
/// loop:
///
/// - degraded: the model server failed a round two times (#1738);
/// - made no tool call: the model answered with text only, or with nothing;
/// - returned an error, for example a 4xx answer.
///
/// The proposals buffered before then are dropped: the harness writes
/// nothing before its drain, so each row is written one time. The run record
/// says `mode: fallback`. A loop that reached its cap, and a loop whose
/// proposals were all refused, fall back too: their result may be partial,
/// and a used result consumes every source of the batch.
/// If the fallback fails too, its error is the pass's error.
///
/// `max_tool_calls` = 0 is treated as "no harness path"; callers should
/// route to [`run_interpretation_with_strategy_and_model`] instead of
/// calling this with 0.
#[allow(clippy::too_many_arguments)]
pub async fn run_interpretation_with_harness_and_model(
    perspective: &mut PerspectiveInstance,
    shapes: &[ModelShape],
    transcript: &[TranscriptTurn],
    base_prefix: &str,
    context: &AgentContext,
    model_override: Option<&str>,
    scope: Option<&Scope>,
    cursor: Option<&InterpretationRunCursor>,
    max_tool_calls: u32,
    caller: Option<Arc<crate::agent::session::Session>>,
    emit_ctx: Option<&crate::perspectives::auto_processor::events::InterpretationEmitContext>,
    dedup_on_drain: bool,
    credit_gate: Option<Arc<dyn crate::ai_service::harness::CreditGate>>,
    flow_filter: Option<&[String]>,
    dedup_strategy: &DedupStrategy,
    emit_debug_events: bool,
    mint_scopes: &[Scope],
) -> anyhow::Result<InterpretationOutcome> {
    run_harness_pass(
        perspective,
        shapes,
        transcript,
        base_prefix,
        context,
        model_override,
        scope,
        cursor,
        max_tool_calls,
        caller,
        emit_ctx,
        dedup_on_drain,
        credit_gate,
        flow_filter,
        dedup_strategy,
        emit_debug_events,
        None,
        mint_scopes,
    )
    .await
}

/// Why a harness loop's result is not used, so the pass falls back to
/// single-shot; `None` when it is used.
///
/// A pass whose result is used is committed with the full cursor: each source
/// counts as processed. So a pass that may have left work undone falls back:
/// one that reached its cap (rows or links after the cap are missing), and
/// one whose proposals were all refused (`accepted` is 0, `rejected` above 0).
pub(crate) fn fallback_reason(
    result: &anyhow::Result<crate::ai_service::harness::HarnessOutcome>,
    accepted: usize,
    rejected: usize,
) -> Option<String> {
    use crate::ai_service::harness::HarnessEnd;
    match result {
        // The status only: an upstream error's Display carries the response
        // body, which can echo the prompt, and this goes to a WARN line.
        Err(e) => Some(format!(
            "the harness failed ({})",
            crate::ai_service::harness::upstream_status_label(e)
        )),
        Ok(o) if o.end == HarnessEnd::Degraded => {
            Some("the model server failed two times (degraded)".to_string())
        }
        Ok(o) if o.end == HarnessEnd::CapReached => Some(format!(
            "the pass reached its cap of tool calls ({}); its writes may be partial",
            o.tool_calls
        )),
        Ok(o) if o.end == HarnessEnd::Finished && o.tool_calls == 0 => {
            Some("the model made no tool call".to_string())
        }
        Ok(_) if accepted == 0 && rejected > 0 => Some(format!(
            "each of the {rejected} proposals of the pass was refused"
        )),
        Ok(_) => None,
    }
}

/// [`run_interpretation_with_harness_and_model`] with the completion source
/// the loop talks to: `None` is the AI service (the model the task names);
/// tests pass a scripted source.
#[allow(clippy::too_many_arguments)]
pub(crate) async fn run_harness_pass(
    perspective: &mut PerspectiveInstance,
    shapes: &[ModelShape],
    transcript: &[TranscriptTurn],
    base_prefix: &str,
    context: &AgentContext,
    model_override: Option<&str>,
    scope: Option<&Scope>,
    cursor: Option<&InterpretationRunCursor>,
    max_tool_calls: u32,
    caller: Option<Arc<crate::agent::session::Session>>,
    emit_ctx: Option<&crate::perspectives::auto_processor::events::InterpretationEmitContext>,
    dedup_on_drain: bool,
    credit_gate: Option<Arc<dyn crate::ai_service::harness::CreditGate>>,
    flow_filter: Option<&[String]>,
    dedup_strategy: &DedupStrategy,
    emit_debug_events: bool,
    completions: Option<Arc<dyn crate::ai_service::harness::CompletionSource>>,
    mint_scopes: &[Scope],
) -> anyhow::Result<InterpretationOutcome> {
    // Refuse a scope that cannot be linked before the tool loop, not after it.
    mint_scope_parents(mint_scopes)?;
    // Same task-row selection as the single-shot path so the model + system
    // prompt + few-shots + billing meta come from the same row the operator
    // configured — the harness pass is just a different loop, not a
    // different LLM identity.
    let task = ensure_interpretation_task_for_model(model_override)?;

    // Same existing-instance snapshot as the single-shot path: goes into the
    // prompt so the LLM has context (and can name existing `id`s in
    // propose_link_child) even before its first query tool call.
    let existing_ctx = existing_instance_context(perspective, shapes, scope).await?;
    // Existing relation links: consumed by the dedup-on-drain pass to filter
    // AddLinks ops whose triples already exist in the graph.
    let existing_links = existing_relation_links(perspective, shapes).await?;

    // Slice 10.3c — same flow-context load as the single-shot path.
    // Silently-empty on failure so a broken flow definition can never
    // blind the harness pass. Same subjects too: the records the prompt
    // shows as `existing` (#1257).
    let flow_subjects = flow_subjects_for_pass(&existing_ctx, scope);
    let active_flows = crate::perspectives::flow_context::gather_active_flow_contexts(
        perspective,
        context,
        &flow_subjects,
        flow_filter,
    )
    .await;
    let speaker_names = build_speaker_name_map(transcript);
    // Budgeted like the single-shot path (#1804), but with full ids and
    // values: the tools take ids, and the model can `_get` the rest. No
    // dedup strategy here, so the rows that do not all fit go by recency.
    let shown = existing_for_prompt(
        &task,
        shapes,
        transcript,
        &existing_ctx,
        &active_flows,
        &speaker_names,
        base_prefix,
        None,
        Compact::No,
        dedup_on_drain,
    )
    .await;
    let prompt = build_interpretation_input_showing(
        shapes,
        transcript,
        &shown.shown,
        &active_flows,
        &speaker_names,
        Some(shown.counts(dedup_on_drain)),
    );

    // Build per-class propose shapes from the perspective's SHACL classes,
    // filtered to the class-name set the caller passed as `shapes`. Any
    // class in `shapes` that isn't a registered SHACL subject class is
    // skipped — the propose-write surface only makes sense for classes
    // with constructors + setters.
    let all_shacl_classes = crate::mcp::shacl::load_classes(perspective).await;
    let requested_class_names: HashMap<String, ()> = shapes
        .iter()
        .map(|s| (class_label(&s.target_class, shapes), ()))
        .collect();
    let propose_shapes: Vec<_> = all_shacl_classes
        .iter()
        .filter(|c| requested_class_names.contains_key(&c.name))
        .map(class_propose_shape_from_shacl)
        .collect();

    // The AD4M MCP handler is the read-tool surface (see `pass_mcp_context`).
    let has_caller = caller.is_some();
    let mcp_context = pass_mcp_context(perspective, context, caller).await;
    let mcp_handler = Arc::new(crate::mcp::tools::Ad4mMcpHandler::new(mcp_context));
    let ad4m_provider = Arc::new(crate::mcp::tools::provider_impl::Ad4mToolProvider::new(
        mcp_handler,
    ));

    // Bind `perspective_id` to the pass's own perspective UUID: strip it from
    // every schema (LLM never sees it) and auto-inject on every dispatch.
    // Rationale: every dynamic per-class tool (`extbelief_query`,
    // `extintention_propose_create`, `_get`, `_list`, collection ops) declares
    // `perspective_id` as required, but the LLM has no reliable way to know
    // the UUID. CI job 22287 on `dcaeba21b` failed 8/8 because gemma3:12b
    // hallucinated the string `"ad4m"`, hit "Perspective not found", and
    // bailed in plain text. Binding closes that gap without any tool-schema
    // migration work.
    let ad4m_bound: Arc<dyn ToolProvider> = Arc::new(BoundArgsProvider::new(
        ad4m_provider,
        std::collections::BTreeMap::from([(
            "perspective_id".to_string(),
            serde_json::Value::String(perspective.uuid.clone()),
        )]),
    ));

    // Narrow the Ad4m tool surface to (a) class-scoped tools for the offered
    // classes only, and (b) read verbs only. Rationale: a smaller local LLM
    // like `gemma3:12b` faced with 60+ generic tools (`add_perspective`,
    // neighbourhood/agent/runtime helpers, dynamic write verbs on every
    // registered class) tends to hallucinate simpler tool names and skips
    // the propose-write path — observed in CI job 22252 on `5c34ed868`,
    // where the LLM called dynamic `extintention_create` (bypassing the
    // overlay) and never touched `extintention_propose_create`. Filtering
    // down to the ~2 classes × ~3 read verbs the pass actually needs
    // forces the LLM through the propose-write wrappers below.
    let offered_classes: Vec<_> = all_shacl_classes
        .iter()
        .filter(|c| requested_class_names.contains_key(&c.name))
        .cloned()
        .collect();
    let ad4m_filtered: Arc<dyn ToolProvider> = Arc::new(FilteredProvider::new(
        ad4m_bound,
        offered_class_tools(&offered_classes),
    ));

    // Wrap in ProposeWritesProvider so the LLM also sees the two synthetic
    // per-class writers whose side-effect is "queue an InterpretationOp",
    // not "mutate the graph." The buffer is drained after the loop.
    let buffer = ProposalBuffer::new();
    let classes_offered = propose_shapes.len();
    let writes = ProposeWritesProvider::new(
        ad4m_filtered,
        propose_shapes,
        buffer.clone(),
        base_prefix.to_string(),
    );
    let rejected = writes.rejected();
    let write_provider: Arc<dyn ToolProvider> = Arc::new(writes);
    // One `{Flow}_propose_transition` tool per active flow; calls are
    // validated against the flow's reachable states and buffered.
    let flow_buffer = FlowProposalBuffer::new();
    let provider: Arc<dyn ToolProvider> = Arc::new(FlowTransitionProposeProvider::new(
        write_provider,
        active_flows,
        flow_buffer.clone(),
    ));

    // OpenAI-compat bridge: real CompletionSource that talks to AIService
    // via the tool-grammar constrained-decoding path Josh cherry-picked
    // into /v1. Local + remote models both go through this one seam.
    // A test's source also answers the single-shot fallback.
    let completions_for_fallback = completions.clone();
    let bridge: Arc<dyn crate::ai_service::harness::CompletionSource> = match completions {
        Some(source) => source,
        None => {
            let service = crate::ai_service::AIService::global_instance()
                .await
                .map_err(|e| {
                    anyhow::anyhow!("run_interpretation_harness: AIService not ready: {e:#}")
                })?;
            // A pass with a caller bills the agent it acts as (by DID); the caller's session
            // named that agent. An executor-owned pass (no caller) bills no one.
            let bill_to = context
                .managed_did()
                .map(str::to_string)
                .filter(|_| has_caller);
            Arc::new(
                crate::api::openai_compat::harness_bridge::OpenAiCompatBridge::new(
                    Arc::new(service),
                    bill_to,
                ),
            )
        }
    };
    // Sized from the window the model's requests actually run at — the same
    // resolved `num_ctx` the bridge trims its outgoing list to.
    let tool_result_max_bytes = bridge.tool_result_max_bytes(&task.model_id).await;

    // Single user message carrying the entire interpretation prompt —
    // OpenAiCompatBridge prepends the tools-system-prompt automatically
    // when tools are advertised, so we don't split system-vs-user here.
    let initial_messages = vec![serde_json::json!({
        "role": "user",
        "content": prompt,
    })];

    // Drive the loop. The returned text is discarded — the LLM wrote via
    // propose_* tools, which populated `buffer`. How the loop ended decides
    // whether the pass falls back to single-shot (see the doc above).
    let pass_started = std::time::Instant::now();
    let harness = run_with_tools_outcome(
        &task.model_id,
        initial_messages,
        provider,
        bridge,
        HarnessConfig {
            max_tool_calls,
            tool_result_max_bytes,
            // The pass's final text is discarded — a model that made its
            // propose_* calls and went quiet is a normal finish, and each
            // nudge would cost a billed completion nobody reads.
            empty_completion_nudges: 0,
        },
        emit_ctx.map(|ctx| ctx as &dyn crate::ai_service::harness::ToolObserver),
        credit_gate,
    )
    .await;
    // A credit halt ends the pass: the fallback's completions would not pass
    // the caller's credit gate. Nothing is written and no source is consumed.
    let credit_halted = match &harness {
        Ok(o) => o.end == crate::ai_service::harness::HarnessEnd::CreditHalted,
        Err(e) => crate::ai_service::harness::is_credit_refusal(e),
    };
    if credit_halted {
        let _ = buffer.drain();
        let _ = flow_buffer.drain();
        anyhow::bail!(
            "run_interpretation_harness: the credit gate stopped the pass; nothing was \
             written, and it does not fall back to single-shot"
        );
    }
    let accepted = buffer.len() + flow_buffer.len();
    let rejected = rejected.load(std::sync::atomic::Ordering::SeqCst);
    if let Some(reason) = fallback_reason(&harness, accepted, rejected) {
        // Nothing was written: the buffers are dropped, and the single-shot
        // pass writes each row one time.
        let dropped = buffer.drain().len();
        let _ = flow_buffer.drain();
        log::warn!(
            "harness: falling back to single-shot: {reason}; dropped_proposals={dropped} \
             model={} harness_ms={}",
            task.model_id,
            pass_started.elapsed().as_millis(),
        );
        // Through the overflow split (#1808), as the single-shot arm: a batch
        // that does not fit the window is halved, and a source that alone
        // does not fit is recorded, so the next tick does not take it again.
        // No slice link: the caller links the pass's bases, as for a harness
        // pass.
        return super::overflow::split_overflowing_batch(
            perspective,
            shapes,
            transcript,
            base_prefix,
            context,
            dedup_strategy,
            model_override,
            scope,
            cursor,
            emit_debug_events,
            emit_ctx,
            flow_filter,
            RUN_MODE_FALLBACK,
            completions_for_fallback,
            mint_scopes,
        )
        .await;
    }
    let harness = harness.expect("an error falls back above");
    log::info!(
        "harness: pass ended end={:?} tool_calls={}/{} harness_ms={}",
        harness.end,
        harness.tool_calls,
        max_tool_calls,
        pass_started.elapsed().as_millis(),
    );

    // Drain the buffered ops. When `dedup_on_drain` is active (auto-processor
    // path), collapse duplicate Creates and filter stale AddLinks before
    // handing off to the overlay gate.
    let ops = buffer.drain();
    let ops = if dedup_on_drain {
        dedup_ops_against_existing(ops, &existing_ctx, shapes, &existing_links)
    } else {
        ops
    };
    // CI-visible diagnostic: pairs with the per-round log in `run_with_tools`.
    // When the harness silently returns zero bases it's almost always because
    // the LLM chose to answer instead of tool-calling, so the buffer is empty
    // — surfacing that here turns a mysterious empty result into an obvious
    // "LLM refused to write" data point.
    log::warn!(
        "harness: pass complete, ops_buffered={} classes_offered={} model={}",
        ops.len(),
        classes_offered,
        task.model_id,
    );
    let run_id = uuid::Uuid::new_v4().to_string();
    let ran_at = chrono::Utc::now().timestamp_millis().to_string();
    // Harness path has no single "raw prompt / raw response" to persist —
    // it's a multi-turn loop with per-round tool_calls. `None` skips the
    // `InterpretationDebug` payload dev #903 wires into the classic path;
    // a follow-up commit on this branch can carry a per-round transcript
    // once the shape is agreed.
    // Same tail as the single-shot path — one shared unit, so the
    // capture-before-move ordering can't drift between the two.
    let (bases, flow_proposals) = apply_ops_and_run_flow_passes(
        perspective,
        shapes,
        ops,
        &task,
        run_id,
        ran_at,
        context,
        cursor,
        None,
        Some(RUN_MODE_HARNESS),
        &flow_buffer.drain(),
        &flow_subjects,
        flow_filter,
        mint_scopes,
    )
    .await?;

    log::warn!("harness: apply_with_overlay produced {} bases", bases.len());
    if !flow_proposals.is_empty() {
        log::info!(
            "harness: flow pass minted {} proposal(s): {flow_proposals:?}",
            flow_proposals.len()
        );
    }

    Ok(InterpretationOutcome {
        bases,
        // No single prompt/response to snapshot on the multi-turn harness
        // loop; per-tool-call events carry the debug surface instead.
        debug: None,
        flow_proposals,
        mode: RUN_MODE_HARNESS,
    })
}

/// Which AD4M tools a pass sees: the read tools generated for `offered` classes, by exact
/// name. Not a name prefix: offered classes come from graph state neighbourhood peers write,
/// and a class named `List` would otherwise admit the static `list_perspectives`.
fn offered_class_tools(
    offered: &[crate::mcp::shacl::ShaclClass],
) -> impl Fn(&ToolSchema) -> bool + Send + Sync + 'static {
    let names = crate::mcp::tools::Ad4mMcpHandler::class_tool_names(offered);
    move |t: &ToolSchema| is_read_only(t) && names.contains(&t.name)
}

/// The MCP context of an interpretation pass on `perspective`. The pass runs in-process but
/// has no request headers, so its reach is `Network`: a tokenless fallback inside it is
/// anonymous. Its dynamic tool list names the classes of `perspective` only, and its tools
/// read shared links only: no `Local` link reaches the model.
///
/// - A pass with a caller acts as the caller's session: the one its RPC request arrived on,
///   so the pass's tools reach what the caller reaches, and stop once that session's grant
///   ends.
/// - A pass without one (the auto-processor's) acts as the perspective's owner, limited to
///   querying `perspective` ([`pass_owner_session`]), never as the operator: the transcript it
///   reads may come from
///   neighbourhood peers and can steer the model, and the operator reaches every user's
///   perspectives.
pub(crate) async fn pass_mcp_context(
    perspective: &PerspectiveInstance,
    context: &AgentContext,
    caller: Option<Arc<crate::agent::session::Session>>,
) -> crate::mcp::server::McpContext {
    let session = match caller {
        Some(session) => session,
        None => Arc::new(pass_owner_session(perspective, context).await),
    };
    crate::mcp::server::McpContext::new(
        // The pass holds its session; no token arrives that a credential would decide.
        None,
        // A pass has no request headers, so nothing shows it local: any tokenless
        // fallback inside a pass is anonymous, never the operator.
        crate::agent::capabilities::ListenerReach::Network,
        // The harness bridge's `list_tool_schemas` includes the dynamic
        // per-class tools only under this flag, and a pass takes the full
        // generated surface before `offered_class_tools` narrows it.
        // Set explicitly so the intent is visible at the construction site.
        true,
    )
    .scoped_to(&perspective.uuid)
    .reading_shared_links_only()
    .with_session(session)
}

/// The session a pass without a caller acts as, from the owners of `perspective`. Always an
/// in-process session ([`Session::in_process`]): one of the executor's agents, never the
/// operator.
///
/// - a managed user who owns it (the pass's own user, if it is one of them) acts as that
///   user's agent;
/// - otherwise (unowned, owned by the main agent, or by a DID that is no managed user) the
///   main agent. The perspective guard lets the main agent reach its own and unowned
///   perspectives only, so the pass reaches no user's perspective.
///
/// Either way the session may only query this perspective, so even a tool outside the pass's
/// offered ones ([`offered_class_tools`]) would reach nothing else of the agent's. The pass
/// writes through its proposal buffer.
///
/// [`Session::in_process`]: crate::agent::session::Session::in_process
async fn pass_owner_session(
    perspective: &PerspectiveInstance,
    context: &AgentContext,
) -> crate::agent::session::Session {
    use crate::agent::session::Session;
    let handle = perspective.persisted.snapshot();
    let main_did = crate::agent::AgentService::global_instance()
        .lock()
        .ok()
        .and_then(|agent| agent.as_ref().and_then(|a| a.did.clone()));
    let main_owns = handle.is_unowned()
        || main_did
            .as_deref()
            .is_some_and(|did| handle.is_owned_by(did));
    // Owners are agent DIDs (D16); the managed ones are those a user account holds.
    let managed = crate::agent::AgentService::managed_agent_dids().unwrap_or_default();
    let users: Vec<String> = handle
        .get_owners()
        .into_iter()
        .filter(|did| managed.contains(did))
        .collect();
    let own_user = users
        .iter()
        .find(|did| context.managed_did() == Some(did.as_str()));
    let owner = own_user.or_else(|| users.first().filter(|_| !main_owns));
    let caps = vec![crate::agent::capabilities::perspective_query_capability(
        vec![handle.uuid],
    )];
    match owner {
        Some(did) => Session::in_process(AgentContext::managed(did.clone()), caps).with_did(did),
        None => Session::in_process(AgentContext::main_agent(), caps),
    }
}

/// Whom the tools of a pass without a caller token act as, and what they reach.
#[cfg(test)]
mod pass_session_tests {
    use super::*;
    use crate::agent::session::Principal;
    use crate::mcp::tools::provider_impl::Ad4mToolProvider;
    use crate::mcp::tools::Ad4mMcpHandler;
    use crate::perspectives::interpretation_test_support::setup_perspective_no_llm;
    use crate::perspectives::{register_perspective, unregister_perspective};
    use serde_json::{json, Value};

    const NOTE_SDNA: &str = r#"{
      "target_class": "pass://Note",
      "constructor_actions": [
        {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"pass://Note"}
      ],
      "properties": [
        {"path":"pass://note_title","name":"title","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
         "setter":[{"action":"setSingleTarget","source":"this","predicate":"pass://note_title","target":"value"}]}
      ]
    }"#;

    const DIARY_SDNA: &str = r#"{
      "target_class": "pass://Diary",
      "constructor_actions": [
        {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"pass://Diary"}
      ],
      "properties": [
        {"path":"pass://diary_entry","name":"entry","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
         "setter":[{"action":"setSingleTarget","source":"this","predicate":"pass://diary_entry","target":"value"}]}
      ]
    }"#;

    const LEDGER_SDNA: &str = r#"{
      "target_class": "pass://Ledger",
      "constructor_actions": [
        {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"pass://Ledger"}
      ],
      "properties": [
        {"path":"pass://ledger_sum","name":"sum","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
         "setter":[{"action":"setSingleTarget","source":"this","predicate":"pass://ledger_sum","target":"value"}]}
      ]
    }"#;

    /// What user B wrote in B's perspective: no tool of another pass may return it.
    const B_SECRET: &str = "pass-test-b-secret-entry";

    /// A registered perspective with one class, owned by `owner` (`None`: unowned).
    /// Unregistered when dropped.
    struct Fixture {
        perspective: PerspectiveInstance,
        uuid: String,
    }

    impl Drop for Fixture {
        fn drop(&mut self) {
            unregister_perspective(&self.uuid);
        }
    }

    async fn fixture(class: &str, sdna: &str, owner: Option<&str>) -> Fixture {
        let (perspective, _shapes, _ctx) = setup_perspective_no_llm(&[(class, sdna)]).await;
        let uuid = perspective
            .persisted
            .update(|handle| {
                handle.owners = owner.map(|did| vec![did.to_string()]);
                handle.uuid.clone()
            })
            .await;
        register_perspective(uuid.clone(), perspective.clone());
        Fixture { perspective, uuid }
    }

    /// A managed user: a row in the users table, which makes the owner DID a managed agent.
    fn managed_user(email: &str, did: &str) {
        crate::perspectives::interpretation_test_support::ensure_db_init();
        let known = crate::db::Ad4mDb::with_global_instance(|db| db.get_user_by_did(did))
            .ok()
            .flatten();
        if known.is_none() {
            crate::db::Ad4mDb::with_global_instance(|db| db.add_user(did, Some(email), Some("pw")))
                .expect("a managed user");
        }
    }

    const A_EMAIL: &str = "pass.owner.a@example.org";
    const A_DID: &str = "did:key:pass-owner-a";
    const B_EMAIL: &str = "pass.owner.b@example.org";
    const B_DID: &str = "did:key:pass-owner-b";

    /// User B's perspective with a Diary entry in it, written as the operator.
    async fn b_perspective() -> Fixture {
        managed_user(B_EMAIL, B_DID);
        let b = fixture("Diary", DIARY_SDNA, Some(B_DID)).await;
        let operator = crate::mcp::tools::test_support::handler_as(
            crate::mcp::tools::test_support::operator(),
        );
        let created = operator
            .call_tool_by_name(
                "instance_create",
                json!({
                    "perspective_id": b.uuid,
                    "class_name": "Diary",
                    "properties": { "entry": B_SECRET },
                }),
            )
            .await
            .expect("the operator writes B's diary");
        assert!(!created.contains("error"), "{created}");
        // The operator reads it: the secret is there for a tool to leak.
        let read = operator
            .call_tool_by_name(
                "instance_query",
                json!({ "perspective_id": b.uuid, "class_name": "Diary" }),
            )
            .await
            .unwrap();
        assert!(read.contains(B_SECRET), "{read}");
        b
    }

    /// The handler of a pass without a caller token on `pass`, run by `context`.
    async fn pass_handler(pass: &Fixture, context: &AgentContext) -> Arc<Ad4mMcpHandler> {
        let mcp = pass_mcp_context(&pass.perspective, context, None).await;
        Arc::new(Ad4mMcpHandler::new(mcp))
    }

    /// A value for a schema property the test does not care about, of the declared type,
    /// that the tool parses before it reaches its guard.
    fn filler(name: &str, schema: &Value) -> Value {
        if name == "commands" {
            return json!(
                r#"[{"action":"addLink","source":"this","predicate":"pass://p","target":"pass://t"}]"#
            );
        }
        match schema["type"].as_str() {
            Some("integer") | Some("number") => json!(1),
            Some("boolean") => json!(false),
            Some("array") => json!([]),
            Some("object") => json!({}),
            _ => json!("Diary"),
        }
    }

    /// Calls every tool of `handler` that names a perspective with `target` as that
    /// perspective (the other required arguments filled in), and returns each answer.
    async fn every_perspective_tool_on(
        handler: &Ad4mMcpHandler,
        target: &str,
    ) -> Vec<(String, String)> {
        let mut answers = Vec::new();
        for tool in handler.list_tool_schemas().await {
            let properties = tool.parameters["properties"].clone();
            let Some(properties) = properties.as_object() else {
                continue;
            };
            let key = ["perspective_id", "perspective_uuid", "uuid"]
                .into_iter()
                .find(|k| properties.contains_key(*k));
            let Some(key) = key else { continue };
            let mut args = serde_json::Map::new();
            for required in tool.parameters["required"].as_array().into_iter().flatten() {
                let name = required.as_str().unwrap_or_default();
                args.insert(name.to_string(), filler(name, &properties[name]));
            }
            args.insert(key.to_string(), json!(target));
            let answer = match handler
                .call_tool_by_name(&tool.name, Value::Object(args))
                .await
            {
                Ok(answer) => answer,
                Err(e) => e.to_string(),
            };
            answers.push((tool.name, answer));
        }
        answers
    }

    /// No answer carries B's data, and every one refuses B: as missing, by status, or as a
    /// tool the in-process bridge does not dispatch.
    fn assert_b_unreachable(answers: &[(String, String)], b: &str) {
        assert!(answers.len() > 10, "the tools that name a perspective ran");
        let not_refused: Vec<_> = answers
            .iter()
            .filter(|(_, answer)| {
                answer.contains(B_SECRET)
                    || !((answer.contains(&format!("Perspective {b} not found"))
                        && answer.contains("\"status\":404"))
                        || answer.contains("\"status\":403")
                        || answer.contains("\"status\":401")
                        || answer.starts_with("Unknown tool:"))
            })
            .collect();
        assert!(not_refused.is_empty(), "reached B: {not_refused:#?}");
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn a_tokenless_pass_acts_as_the_user_who_owns_the_perspective() {
        managed_user(A_EMAIL, A_DID);
        let a = fixture("Note", NOTE_SDNA, Some(A_DID)).await;
        let session = pass_handler(&a, &AgentContext::managed(A_DID.into()))
            .await
            .session()
            .await
            .unwrap();
        assert!(!session.is_operator());
        assert_eq!(session.managed_did(), Some(A_DID));
        // Run by the main agent's loop, it is still the owner.
        let session = pass_handler(&a, &AgentContext::main_agent())
            .await
            .session()
            .await
            .unwrap();
        assert_eq!(session.managed_did(), Some(A_DID));
    }

    /// A pass has no request headers, so its reach is `Network`: any tokenless fallback
    /// inside a pass is anonymous, never the operator, even without an admin credential.
    #[tokio::test(flavor = "multi_thread")]
    async fn a_tokenless_fallback_inside_a_pass_is_anonymous() {
        managed_user(A_EMAIL, A_DID);
        let a = fixture("Note", NOTE_SDNA, Some(A_DID)).await;
        let handler = pass_handler(&a, &AgentContext::managed(A_DID.into())).await;
        let tokenless = handler.tokenless_session().unwrap();
        assert!(!tokenless.is_operator());
        assert!(!tokenless.is_authenticated());
        // The pass's own session is unchanged: the owner's.
        let session = handler.session().await.unwrap();
        assert_eq!(session.managed_did(), Some(A_DID));
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn a_pass_on_user_as_perspective_cannot_read_user_bs() {
        managed_user(A_EMAIL, A_DID);
        let a = fixture("Note", NOTE_SDNA, Some(A_DID)).await;
        let b = b_perspective().await;
        let handler = pass_handler(&a, &AgentContext::managed(A_DID.into())).await;

        // The pass reads its own perspective.
        let described = handler
            .call_tool_by_name("describe_perspective", json!({ "perspective_id": a.uuid }))
            .await
            .unwrap();
        assert!(described.contains("Note"), "{described}");

        // Every perspective tool, called with B's uuid, refuses.
        assert_b_unreachable(&every_perspective_tool_on(&handler, &b.uuid).await, &b.uuid);

        // Through the pass's provider, a model that sends B's uuid reads A's perspective.
        let bound = BoundArgsProvider::new(
            Arc::new(Ad4mToolProvider::new(handler)),
            std::collections::BTreeMap::from([(
                "perspective_id".to_string(),
                Value::String(a.uuid.clone()),
            )]),
        );
        for (tool, args) in [
            (
                "instance_query",
                json!({ "perspective_id": b.uuid, "class_name": "Diary" }),
            ),
            ("describe_perspective", json!({ "perspective_id": b.uuid })),
            ("query_links", json!({ "perspective_id": b.uuid })),
        ] {
            let answer = bound
                .call(tool, args)
                .await
                .unwrap_or_else(|e| e.to_string());
            assert!(!answer.contains(B_SECRET), "{tool} read B: {answer}");
            assert!(!answer.contains(&b.uuid), "{tool} named B: {answer}");
        }
    }

    /// The class tools of a pass read shared links only: what they answer goes to the model,
    /// and a `Local` link is its author's alone.
    #[tokio::test(flavor = "multi_thread")]
    async fn the_tools_of_a_pass_do_not_read_local_links() {
        const BASE: &str = "pass://private-note";
        const PARENT: &str = "pass://private-parent";
        const SECRET: &str = "pass-test-local-secret";
        let mut note = fixture("Note", NOTE_SDNA, None).await;
        let author = AgentContext::main_agent();
        note.perspective
            .add_links(
                vec![
                    crate::types::Link {
                        source: BASE.into(),
                        predicate: Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type".into()),
                        target: "pass://Note".into(),
                    },
                    crate::types::Link {
                        source: BASE.into(),
                        predicate: Some("pass://note_title".into()),
                        target: format!("literal:string:{SECRET}"),
                    },
                    crate::types::Link {
                        source: PARENT.into(),
                        predicate: Some("ad4m://has_child".into()),
                        target: BASE.into(),
                    },
                ],
                crate::types::LinkStatus::Local,
                None,
                &author,
            )
            .await
            .expect("the author's Local note");

        // The author's own session reads it: it is there for a tool to leak.
        let operator = crate::mcp::tools::test_support::handler_as(
            crate::mcp::tools::test_support::operator(),
        );
        let pass = pass_handler(&note, &author).await;
        // `query` and `list` answer with addresses; `get` is asked for one, so only its
        // values tell.
        for (tool, args, private) in [
            ("note_query", json!({ "perspective_id": note.uuid }), BASE),
            (
                "note_list",
                json!({ "perspective_id": note.uuid, "parent": PARENT }),
                BASE,
            ),
            (
                "note_get",
                json!({ "perspective_id": note.uuid, "expression_address": BASE }),
                SECRET,
            ),
        ] {
            let own = operator
                .call_tool_by_name(tool, args.clone())
                .await
                .unwrap();
            assert!(own.contains(private), "{tool}: {own}");
            let answer = pass
                .call_tool_by_name(tool, args)
                .await
                .unwrap_or_else(|e| e.to_string());
            assert!(
                !answer.contains(private),
                "{tool} read a Local link: {answer}"
            );
        }
    }

    /// A class with no properties, named `name`.
    fn bare_class(name: &str) -> crate::mcp::shacl::ShaclClass {
        crate::mcp::shacl::ShaclClass {
            name: name.to_string(),
            name_lower: name.to_lowercase(),
            properties: vec![],
            shape_uri: None,
            all_predicates: vec![],
        }
    }

    /// A read tool named `name`, as the filter sees it.
    fn read_tool(name: &str) -> crate::ai_service::harness::provider::ToolSchema {
        crate::ai_service::harness::provider::ToolSchema {
            name: name.to_string(),
            description: String::new(),
            parameters: json!({}),
            side_effect: crate::ai_service::harness::provider::SideEffect::Read,
        }
    }

    // Offered classes come from SHACL in the perspective, shared graph state that
    // neighbourhood peers write: a class named after a static tool's first word (`List`,
    // `Query`, `Get`, `Instance`, ...) must not admit that static tool.
    #[test]
    fn an_offered_class_admits_its_own_tools_and_no_static_tool() {
        let statics = Ad4mMcpHandler::static_tool_names();
        assert!(statics.iter().any(|n| n == "list_perspectives"));
        let mut words: Vec<&str> = statics.iter().filter_map(|n| n.split('_').next()).collect();
        words.extend(["List", "Query", "Get"]);
        for word in words {
            let mut chars = word.chars();
            let class_name: String = chars
                .next()
                .map(|c| c.to_uppercase().chain(chars).collect())
                .unwrap_or_default();
            let admits = offered_class_tools(&[bare_class(&class_name)]);
            for name in &statics {
                assert!(
                    !admits(&read_tool(name)),
                    "a class named `{class_name}` admits the static tool `{name}`"
                );
            }
        }

        let admits = offered_class_tools(&[bare_class("List")]);
        for own in ["list_query", "list_list", "list_get"] {
            assert!(admits(&read_tool(own)), "`{own}` is the class's own tool");
        }
        assert!(!admits(&read_tool("note_query")), "another class's tool");
    }

    // The pass reaches its own perspective, not the rest of its user's, even through a static
    // tool: the perspective's config and SHACL are shared graph state that neighbourhood peers
    // write.
    #[tokio::test(flavor = "multi_thread")]
    async fn a_tokenless_pass_lists_no_other_perspective_of_its_user() {
        managed_user(A_EMAIL, A_DID);
        let a = fixture("Note", NOTE_SDNA, Some(A_DID)).await;
        let other = fixture("Diary", DIARY_SDNA, Some(A_DID)).await;
        let handler = pass_handler(&a, &AgentContext::managed(A_DID.into())).await;
        let listed = handler
            .call_tool_by_name("list_perspectives", json!({}))
            .await
            .unwrap_or_else(|e| e.to_string());
        assert!(!listed.contains(&other.uuid), "{listed}");
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn a_pass_on_an_unowned_perspective_cannot_reach_a_users_perspective() {
        let unowned = fixture("Note", NOTE_SDNA, None).await;
        let b = b_perspective().await;
        let handler = pass_handler(&unowned, &AgentContext::main_agent()).await;
        let session = handler.session().await.unwrap();
        assert!(!session.is_operator());
        assert_eq!(
            session.principal,
            Principal::Agent(AgentContext::main_agent())
        );
        assert!(
            session.grant().is_none(),
            "an in-process session has no grant"
        );

        let described = handler
            .call_tool_by_name(
                "describe_perspective",
                json!({ "perspective_id": unowned.uuid }),
            )
            .await
            .unwrap();
        assert!(described.contains("Note"), "{described}");

        assert_b_unreachable(&every_perspective_tool_on(&handler, &b.uuid).await, &b.uuid);
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn the_tool_list_of_a_pass_names_the_classes_of_its_perspective_only() {
        managed_user(A_EMAIL, A_DID);
        let a = fixture("Note", NOTE_SDNA, Some(A_DID)).await;
        // A's other perspective: A may read it, the pass on A still does not list it.
        let a_other = fixture("Ledger", LEDGER_SDNA, Some(A_DID)).await;
        let b = b_perspective().await;

        let names = |tools: Vec<crate::ai_service::harness::provider::ToolSchema>| {
            tools.into_iter().map(|t| t.name).collect::<Vec<_>>()
        };
        let tokenless = pass_handler(&a, &AgentContext::managed(A_DID.into())).await;
        // A pass run by the operator reaches every perspective; its list is scoped too.
        let operator = Arc::new(crate::agent::session::Session::for_test(
            Principal::Operator,
        ));
        let operator_pass = Ad4mMcpHandler::new(
            pass_mcp_context(&a.perspective, &AgentContext::main_agent(), Some(operator)).await,
        );
        assert!(operator_pass.session().await.unwrap().is_operator());

        for listed in [
            names(tokenless.list_tool_schemas().await),
            names(operator_pass.list_tool_schemas().await),
        ] {
            assert!(listed.iter().any(|n| n.starts_with("note_")), "{listed:?}");
            assert!(
                !listed.iter().any(|n| n.starts_with("diary_")),
                "{listed:?}"
            );
            assert!(
                !listed.iter().any(|n| n.starts_with("ledger_")),
                "{listed:?}"
            );
        }
        drop((a_other, b));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::db::Ad4mDb;
    use crate::perspectives::flow_context::{load_flow_instances, FlowInstanceRecord};
    use crate::perspectives::interpretation::*;
    use crate::perspectives::interpretation_test_support::*;
    use crate::types::{AITask, Link};

    #[tokio::test]
    async fn strip_noop_updates_drops_same_value_upsert_keeps_real_change() {
        // Seed an Intention with title+owner. Then plan three ops on it:
        //   (1) same title + same owner   -> no-op, must be dropped.
        //   (2) new title (different value) -> real change, must survive.
        //   (3) a Create -> passed through unchanged (dedup happens elsewhere).
        let (mut perspective, shapes, ctx) =
            setup_perspective_no_llm(&[("Intention", INTENTION_SDNA)]).await;
        let base = "soa://existing/intention/noop-target";
        seed_instance(&mut perspective, &ctx, &shapes[0], base, "Ship the parser").await;
        // Seed an owner too so the no-op check covers a multi-field state.
        apply_one(
            &mut perspective,
            &shapes,
            &ctx,
            proposal(
                "Intention",
                Some(base),
                &[("owner", serde_json::json!("Nico"))],
            ),
        )
        .await;

        // Mirror `run_interpretation`: the graph's actual base is what makes an id
        // trusted, otherwise the planner treats it as hallucinated and creates.
        let existing_ctx = existing_instance_context(&perspective, &shapes, None)
            .await
            .expect("existing_instance_context");
        let planned = plan_interpretation_ops_with_context(
            &shapes,
            &[
                // No-op update: title + owner identical to the seeded state.
                proposal(
                    "Intention",
                    Some(base),
                    &[
                        ("title", serde_json::json!("Ship the parser")),
                        ("owner", serde_json::json!("Nico")),
                    ],
                ),
                // Real update: same base, but a rewritten title.
                proposal(
                    "Intention",
                    Some(base),
                    &[("title", serde_json::json!("Ship the parser this week"))],
                ),
                // A Create (no id) — strip_noop_updates only looks at Updates.
                proposal(
                    "Intention",
                    None,
                    &[("title", serde_json::json!("A brand new idea"))],
                ),
            ],
            "soa://ext/",
            &existing_ctx,
        );
        assert_eq!(planned.len(), 3, "sanity: planner emitted all three");

        let kept = strip_noop_updates(&perspective, &shapes, planned)
            .await
            .expect("strip_noop_updates");

        let updates: Vec<&InterpretationOp> = kept
            .iter()
            .filter(|op| matches!(op, InterpretationOp::Update { .. }))
            .collect();
        let creates: Vec<&InterpretationOp> = kept
            .iter()
            .filter(|op| matches!(op, InterpretationOp::Create { .. }))
            .collect();
        assert_eq!(
            updates.len(),
            1,
            "no-op Update dropped, real Update kept; got {kept:#?}"
        );
        assert_eq!(creates.len(), 1, "Create pass-through; got {kept:#?}");
        let InterpretationOp::Update { values, .. } = updates[0] else {
            unreachable!()
        };
        assert_eq!(
            values.get("title").and_then(|v| v.as_str()),
            Some("Ship the parser this week"),
            "kept Update must be the real one"
        );
    }

    #[test]
    fn ensure_interpretation_task_registers_and_is_idempotent() {
        ensure_db_init();

        // Guard: some other test may have inserted the row already; wipe just
        // our name so the first call below is a real insert. (Global DB is
        // shared across the single-threaded test run.)
        let existing: Vec<AITask> = Ad4mDb::with_global_instance(|db| db.get_tasks())
            .unwrap()
            .into_iter()
            .filter(|t| t.name == INTERPRETATION_TASK_NAME)
            .collect();
        for t in existing {
            Ad4mDb::with_global_instance(|db| db.remove_task(t.task_id.clone())).unwrap();
        }

        // Target the DB-only primitive: it registers the row without touching the
        // AIService, so this stays a no-model/no-GPU unit test. (The async
        // `ensure_interpretation_task` wrapper additionally spawns the task.)
        let (first, created) = register_interpretation_task().unwrap();
        assert!(created, "first call after wipe must insert the row");
        assert_eq!(first.name, INTERPRETATION_TASK_NAME);
        assert_eq!(first.model_id, "default");
        assert!(first.system_prompt.contains("You extract typed instances"));
        assert!(!first.task_id.is_empty());

        // Second call must find the same row, not insert a duplicate.
        let (second, created_again) = register_interpretation_task().unwrap();
        assert!(!created_again, "second call must find the existing row");
        assert_eq!(first.task_id, second.task_id);

        let rows: Vec<AITask> = Ad4mDb::with_global_instance(|db| db.get_tasks())
            .unwrap()
            .into_iter()
            .filter(|t| t.name == INTERPRETATION_TASK_NAME)
            .collect();
        assert_eq!(
            rows.len(),
            1,
            "expected exactly one interpretation task row"
        );
    }

    #[tokio::test]
    async fn gather_transcript_sparql_returns_speaker_text_and_timestamp() {
        // The generic SPARQL gather must:
        //   1. run an arbitrary SELECT against the perspective's Oxigraph store,
        //   2. bind `?speaker` from the body-link reifier (`ad4m://ontology/author`
        //      = the signing agent, NOT a separate ns://author property),
        //   3. bind `?text` and, when it's a `literal:string:...` URI, decode it,
        //   4. bind `?timestamp` from the same reifier,
        //   5. preserve caller-visible ordering by returning rows as SPARQL gave
        //      them (deterministic when ORDER BY is in the query).
        use crate::agent::did_for_context;
        use crate::perspectives::interpretation::graph::{
            gather_transcript_sparql, BODY_AUTHOR_TIMESTAMP_SCOPE_QUERY,
        };
        let (mut perspective, _shapes, ctx) =
            setup_perspective_no_llm(&[("Intention", INTENTION_SDNA)]).await;
        let me = did_for_context(&ctx).expect("test agent DID");
        seed_message(
            &mut perspective,
            &ctx,
            "msg://1",
            "did:key:alice",
            "hello world",
            "ns://body",
        )
        .await;
        // Link timestamps are RFC3339 millis; sleep so ORDER BY ?timestamp is
        // deterministic rather than a same-millisecond tie (undefined order).
        std::thread::sleep(std::time::Duration::from_millis(2));
        seed_message(
            &mut perspective,
            &ctx,
            "msg://2",
            "did:key:bob",
            "second turn",
            "ns://body",
        )
        .await;

        let turns = gather_transcript_sparql(&perspective, BODY_AUTHOR_TIMESTAMP_SCOPE_QUERY)
            .await
            .expect("gather_transcript_sparql");
        assert_eq!(turns.len(), 2, "got {turns:#?}");
        assert_eq!(turns[0].text, "hello world");
        assert_eq!(turns[1].text, "second turn");
        // Speaker is the link signer (test agent), not the ns://author target.
        assert_eq!(turns[0].speaker, me);
        assert_eq!(turns[1].speaker, me);
        assert!(
            !turns[0].timestamp.is_empty() && !turns[1].timestamp.is_empty(),
            "reifier timestamp must be bound; got {turns:#?}"
        );
        assert_ne!(
            turns[0].timestamp, turns[1].timestamp,
            "sequentially seeded links must have distinct timestamps"
        );
        assert!(
            turns[0].timestamp < turns[1].timestamp,
            "ORDER BY ?timestamp must be chronological; got {turns:#?}"
        );
    }

    #[tokio::test]
    async fn gather_transcript_sparql_scopes_to_predicate() {
        // Proves this is a real scope, not a rebranded gather-everything. Seed one
        // "body"-predicated message and one "system-log" message; a query that
        // filters on `ns://body` must return exactly the first.
        use crate::perspectives::interpretation::graph::{
            gather_transcript_sparql, BODY_AUTHOR_TIMESTAMP_SCOPE_QUERY,
        };
        let (mut perspective, _shapes, ctx) =
            setup_perspective_no_llm(&[("Intention", INTENTION_SDNA)]).await;
        seed_message(
            &mut perspective,
            &ctx,
            "msg://human",
            "did:key:alice",
            "I'll ship the doc",
            "ns://body",
        )
        .await;
        seed_message(
            &mut perspective,
            &ctx,
            "msg://bot",
            "did:key:bot",
            "system boot",
            "ns://system_log",
        )
        .await;

        let scoped = gather_transcript_sparql(&perspective, BODY_AUTHOR_TIMESTAMP_SCOPE_QUERY)
            .await
            .expect("gather_transcript_sparql");
        assert_eq!(
            scoped.len(),
            1,
            "scoped query must exclude messages under other predicates; got {scoped:#?}"
        );
        assert_eq!(scoped[0].text, "I'll ship the doc");
    }

    #[tokio::test]
    async fn gather_transcript_sparql_rejects_missing_timestamp() {
        use crate::perspectives::interpretation::graph::gather_transcript_sparql;
        let (mut perspective, _shapes, ctx) =
            setup_perspective_no_llm(&[("Intention", INTENTION_SDNA)]).await;
        seed_message(
            &mut perspective,
            &ctx,
            "msg://1",
            "did:key:alice",
            "hello",
            "ns://body",
        )
        .await;
        let err = gather_transcript_sparql(
            &perspective,
            "SELECT ?speaker ?text WHERE { ?m <ns://body> ?text . ?m <ns://author> ?speaker . }",
        )
        .await
        .expect_err("query without ?timestamp must fail");
        let msg = format!("{err:#}");
        assert!(
            msg.contains("?timestamp"),
            "error must mention the missing binding; got {msg}"
        );
    }

    // ---- interpretation_task_name_for_model + ensure_..._for_model --------

    /// Default (None) is the shared name; Some(model) yields a distinct
    /// `?model=<id>` variant so the DB row and the AIService routing key are
    /// keyed per model. Colons inside the model id (`gemma3:12b`) are preserved.
    #[test]
    fn task_name_default_vs_per_model_variants() {
        assert_eq!(
            interpretation_task_name_for_model(None),
            INTERPRETATION_TASK_NAME
        );
        assert_eq!(
            interpretation_task_name_for_model(Some("gemma3:12b")),
            format!("{INTERPRETATION_TASK_NAME}?model=gemma3:12b")
        );
        assert_ne!(
            interpretation_task_name_for_model(Some("gemma3:12b")),
            interpretation_task_name_for_model(Some("qwen3.5-27b")),
            "per-model names must be distinct"
        );
    }

    /// `ensure_interpretation_task_for_model` creates a separate DB row per model,
    /// re-uses that row on the next call (idempotent), and never touches the
    /// shared default row when a model is specified.
    #[test]
    fn ensure_for_model_creates_isolated_row_per_model_and_is_idempotent() {
        ensure_db_init();

        // Wipe any leftover rows for the two model-specific names we're about to
        // create so this test is a real insert path regardless of order.
        let target_names = [
            interpretation_task_name_for_model(Some("gemma3:12b")),
            interpretation_task_name_for_model(Some("qwen3.5-27b")),
        ];
        let leftover: Vec<AITask> = Ad4mDb::with_global_instance(|db| db.get_tasks())
            .unwrap()
            .into_iter()
            .filter(|t| target_names.contains(&t.name))
            .collect();
        for t in leftover {
            Ad4mDb::with_global_instance(|db| db.remove_task(t.task_id.clone())).unwrap();
        }

        // DB-only primitive (no model/GPU): registers the per-model row and
        // reports whether it minted it. The async `ensure_..._for_model` wrapper
        // additionally spawns the task.
        let (gemma_first, gemma_created) =
            register_interpretation_task_for_model(Some("gemma3:12b")).unwrap();
        assert!(gemma_created, "first call after wipe must insert the row");
        assert_eq!(gemma_first.name, target_names[0]);
        assert_eq!(gemma_first.model_id, "gemma3:12b");
        assert!(gemma_first
            .system_prompt
            .contains("You extract typed instances"));

        // Idempotent: second call must return the same row, not insert a duplicate.
        let (gemma_second, gemma_created_again) =
            register_interpretation_task_for_model(Some("gemma3:12b")).unwrap();
        assert!(
            !gemma_created_again,
            "second call must find the existing row"
        );
        assert_eq!(gemma_first.task_id, gemma_second.task_id);

        // Distinct model → distinct DB row.
        let (qwen, _) = register_interpretation_task_for_model(Some("qwen3.5-27b")).unwrap();
        assert_ne!(qwen.task_id, gemma_first.task_id);
        assert_eq!(qwen.model_id, "qwen3.5-27b");

        // The default row is untouched — model overrides never mutate the shared
        // task every other caller depends on.
        let (default_row, _) = register_interpretation_task().unwrap();
        assert_eq!(default_row.model_id, "default");
        assert_ne!(default_row.task_id, gemma_first.task_id);
        assert_ne!(default_row.task_id, qwen.task_id);

        // Exactly one row per (target_name), no accidental duplicates left behind.
        for name in &target_names {
            let rows: Vec<AITask> = Ad4mDb::with_global_instance(|db| db.get_tasks())
                .unwrap()
                .into_iter()
                .filter(|t| &t.name == name)
                .collect();
            assert_eq!(
                rows.len(),
                1,
                "expected exactly one row for {name}, got {}",
                rows.len()
            );
        }
    }

    // ---- dedup_ops_against_existing -----------------------------------------

    #[tokio::test]
    async fn dedup_ops_collapses_matching_creates_to_updates_keeps_new() {
        let (_perspective, shapes, _ctx) =
            setup_perspective_no_llm(&[("Intention", INTENTION_SDNA)]).await;

        let existing = existing_map(vec![InstanceContext {
            id: "soa://existing/intention/1".to_string(),
            title: "Ship the MVP".to_string(),
            class: "Intention".to_string(),
            properties: std::collections::BTreeMap::new(),
            updated_at: String::new(),
        }]);

        let ops = vec![
            // Matches existing by identity (title).
            InterpretationOp::Create {
                base: "soa://new/1".to_string(),
                class: "Intention".to_string(),
                values: serde_json::Map::from_iter([(
                    "title".to_string(),
                    serde_json::json!("Ship the MVP"),
                )]),
            },
            // Same identity, different whitespace — also matches.
            InterpretationOp::Create {
                base: "soa://new/2".to_string(),
                class: "Intention".to_string(),
                values: serde_json::Map::from_iter([(
                    "title".to_string(),
                    serde_json::json!("  ship   the   mvp  "),
                )]),
            },
            // Genuinely new — no match.
            InterpretationOp::Create {
                base: "soa://new/3".to_string(),
                class: "Intention".to_string(),
                values: serde_json::Map::from_iter([(
                    "title".to_string(),
                    serde_json::json!("Write the docs"),
                )]),
            },
        ];

        let deduped = dedup_ops_against_existing(ops, &existing, &shapes, &ExistingLinks::new());
        assert_eq!(deduped.len(), 3, "all three ops survive (two as Updates)");

        // First two should be Updates on the existing base.
        match &deduped[0] {
            InterpretationOp::Update { base, class, .. } => {
                assert_eq!(base, "soa://existing/intention/1");
                assert_eq!(class, "Intention");
            }
            other => panic!("expected Update, got {other:?}"),
        }
        match &deduped[1] {
            InterpretationOp::Update { base, class, .. } => {
                assert_eq!(base, "soa://existing/intention/1");
                assert_eq!(class, "Intention");
            }
            other => panic!("expected Update, got {other:?}"),
        }
        // Third should remain a Create.
        match &deduped[2] {
            InterpretationOp::Create { class, values, .. } => {
                assert_eq!(class, "Intention");
                assert_eq!(
                    values.get("title").and_then(|v| v.as_str()),
                    Some("Write the docs")
                );
            }
            other => panic!("expected Create, got {other:?}"),
        }
    }

    #[tokio::test]
    async fn dedup_ops_intra_batch_drops_duplicate_creates() {
        let (_perspective, shapes, _ctx) =
            setup_perspective_no_llm(&[("Intention", INTENTION_SDNA)]).await;
        let existing = ExistingInstances::new(); // empty graph

        let ops = vec![
            InterpretationOp::Create {
                base: "soa://new/1".to_string(),
                class: "Intention".to_string(),
                values: serde_json::Map::from_iter([(
                    "title".to_string(),
                    serde_json::json!("Ship the MVP"),
                )]),
            },
            // Duplicate of the above (normalized-equal).
            InterpretationOp::Create {
                base: "soa://new/2".to_string(),
                class: "Intention".to_string(),
                values: serde_json::Map::from_iter([(
                    "title".to_string(),
                    serde_json::json!("  SHIP  the  mvp  "),
                )]),
            },
            InterpretationOp::Create {
                base: "soa://new/3".to_string(),
                class: "Intention".to_string(),
                values: serde_json::Map::from_iter([(
                    "title".to_string(),
                    serde_json::json!("Write the docs"),
                )]),
            },
        ];

        let deduped = dedup_ops_against_existing(ops, &existing, &shapes, &ExistingLinks::new());
        assert_eq!(
            deduped.len(),
            2,
            "intra-batch duplicate must be dropped; got {deduped:#?}"
        );
        match &deduped[0] {
            InterpretationOp::Create { values, .. } => {
                assert_eq!(
                    values.get("title").and_then(|v| v.as_str()),
                    Some("Ship the MVP"),
                    "first occurrence wins"
                );
            }
            other => panic!("expected Create, got {other:?}"),
        }
        match &deduped[1] {
            InterpretationOp::Create { values, .. } => {
                assert_eq!(
                    values.get("title").and_then(|v| v.as_str()),
                    Some("Write the docs")
                );
            }
            other => panic!("expected Create, got {other:?}"),
        }
    }

    #[tokio::test]
    async fn dedup_ops_filters_existing_add_links_keeps_novel() {
        let (_perspective, shapes, _ctx) =
            setup_perspective_no_llm(&[("Intention", INTENTION_SDNA)]).await;
        let existing = ExistingInstances::new();

        let mut existing_links = ExistingLinks::new();
        existing_links.insert((
            "soa://src/1".to_string(),
            "ns://basedOn".to_string(),
            "soa://tgt/old".to_string(),
        ));

        let ops = vec![InterpretationOp::AddLinks {
            source: "soa://src/1".to_string(),
            links: vec![
                // Already exists — should be filtered.
                Link {
                    source: "soa://src/1".to_string(),
                    predicate: Some("ns://basedOn".to_string()),
                    target: "soa://tgt/old".to_string(),
                },
                // Novel — should survive.
                Link {
                    source: "soa://src/1".to_string(),
                    predicate: Some("ns://basedOn".to_string()),
                    target: "soa://tgt/new".to_string(),
                },
            ],
        }];

        let deduped = dedup_ops_against_existing(ops, &existing, &shapes, &existing_links);
        assert_eq!(deduped.len(), 1, "one AddLinks op with novel link survives");
        match &deduped[0] {
            InterpretationOp::AddLinks { links, .. } => {
                assert_eq!(links.len(), 1, "only the novel link survives");
                assert_eq!(links[0].target, "soa://tgt/new");
            }
            other => panic!("expected AddLinks, got {other:?}"),
        }
    }

    #[tokio::test]
    async fn dedup_ops_drops_all_duplicate_add_links() {
        let (_perspective, shapes, _ctx) =
            setup_perspective_no_llm(&[("Intention", INTENTION_SDNA)]).await;
        let existing = ExistingInstances::new();

        let mut existing_links = ExistingLinks::new();
        existing_links.insert((
            "soa://src/1".to_string(),
            "ns://basedOn".to_string(),
            "soa://tgt/1".to_string(),
        ));

        let ops = vec![InterpretationOp::AddLinks {
            source: "soa://src/1".to_string(),
            links: vec![Link {
                source: "soa://src/1".to_string(),
                predicate: Some("ns://basedOn".to_string()),
                target: "soa://tgt/1".to_string(),
            }],
        }];

        let deduped = dedup_ops_against_existing(ops, &existing, &shapes, &existing_links);
        assert!(
            deduped.is_empty(),
            "all-duplicate AddLinks should be dropped entirely; got {deduped:#?}"
        );
    }

    #[tokio::test]
    async fn dedup_ops_passes_updates_through_unchanged() {
        let (_perspective, shapes, _ctx) =
            setup_perspective_no_llm(&[("Intention", INTENTION_SDNA)]).await;
        let existing = ExistingInstances::new();

        let ops = vec![InterpretationOp::Update {
            base: "soa://existing/1".to_string(),
            class: "Intention".to_string(),
            values: serde_json::Map::from_iter([(
                "title".to_string(),
                serde_json::json!("Updated title"),
            )]),
        }];

        let deduped = dedup_ops_against_existing(ops, &existing, &shapes, &ExistingLinks::new());
        assert_eq!(deduped.len(), 1);
        assert!(matches!(&deduped[0], InterpretationOp::Update { .. }));
    }

    /// A harness `Create` of an Intention titled `title`, on `base`.
    fn intention_create(base: &str, title: &str) -> InterpretationOp {
        InterpretationOp::Create {
            base: base.to_string(),
            class: "Intention".to_string(),
            values: serde_json::Map::from_iter([("title".to_string(), serde_json::json!(title))]),
        }
    }

    /// An `AddLinks` of one `ns://child` link from `source` to `target`.
    fn child_link(source: &str, target: &str) -> InterpretationOp {
        InterpretationOp::AddLinks {
            source: source.to_string(),
            links: vec![Link {
                source: source.to_string(),
                predicate: Some("ns://child".to_string()),
                target: target.to_string(),
            }],
        }
    }

    /// Every (source, link source, link target) of the `AddLinks` in `ops`.
    fn link_ends(ops: &[InterpretationOp]) -> Vec<(String, String, String)> {
        ops.iter()
            .filter_map(|op| match op {
                InterpretationOp::AddLinks { source, links } => Some(
                    links
                        .iter()
                        .map(|l| (source.clone(), l.source.clone(), l.target.clone()))
                        .collect::<Vec<_>>(),
                ),
                _ => None,
            })
            .flatten()
            .collect()
    }

    // X2 / F6 on #1821: the model creates a row that already exists and links
    // it under a topic and to a child. Dedup makes the Create an Update on the
    // existing row; the links must name that row, not the minted base.
    #[tokio::test]
    async fn dedup_ops_rewrites_links_of_a_create_that_matches_an_existing_row() {
        let (_perspective, shapes, _ctx) =
            setup_perspective_no_llm(&[("Intention", INTENTION_SDNA)]).await;
        let existing = existing_map(vec![InstanceContext {
            id: "soa://existing/intention/1".to_string(),
            title: "Fix login".to_string(),
            class: "Intention".to_string(),
            properties: std::collections::BTreeMap::new(),
            updated_at: String::new(),
        }]);
        let ops = vec![
            intention_create("run://pass/new-1", "Fix login"),
            child_link("soa://topic/1", "run://pass/new-1"),
            child_link("run://pass/new-1", "soa://other/1"),
        ];

        let deduped = dedup_ops_against_existing(ops, &existing, &shapes, &ExistingLinks::new());
        assert!(
            matches!(&deduped[0], InterpretationOp::Update { base, .. } if base == "soa://existing/intention/1"),
            "{deduped:#?}"
        );
        assert_eq!(
            link_ends(&deduped),
            vec![
                (
                    "soa://topic/1".to_string(),
                    "soa://topic/1".to_string(),
                    "soa://existing/intention/1".to_string()
                ),
                (
                    "soa://existing/intention/1".to_string(),
                    "soa://existing/intention/1".to_string(),
                    "soa://other/1".to_string()
                ),
            ],
            "no link names the minted base: {deduped:#?}"
        );
    }

    // X2 / F6: two Creates of the same row in one batch. The second is
    // dropped; its links move to the first, a link between the two (now a
    // link from the row to itself) goes, and a link that then exists in the
    // graph goes too.
    #[tokio::test]
    async fn dedup_ops_rewrites_links_of_a_create_dropped_inside_the_batch() {
        let (_perspective, shapes, _ctx) =
            setup_perspective_no_llm(&[("Intention", INTENTION_SDNA)]).await;
        let mut existing_links = ExistingLinks::new();
        existing_links.insert((
            "soa://topic/old".to_string(),
            "ns://child".to_string(),
            "run://pass/new-1".to_string(),
        ));
        let ops = vec![
            // A link before the Create it names.
            child_link("soa://topic/1", "run://pass/new-2"),
            intention_create("run://pass/new-1", "Ship the MVP"),
            intention_create("run://pass/new-2", "  ship the  MVP "),
            child_link("run://pass/new-1", "run://pass/new-2"),
            child_link("soa://topic/old", "run://pass/new-2"),
        ];

        let deduped =
            dedup_ops_against_existing(ops, &ExistingInstances::new(), &shapes, &existing_links);
        let creates: Vec<_> = deduped
            .iter()
            .filter_map(|op| match op {
                InterpretationOp::Create { base, .. } => Some(base.clone()),
                _ => None,
            })
            .collect();
        assert_eq!(
            creates,
            vec!["run://pass/new-1".to_string()],
            "{deduped:#?}"
        );
        assert_eq!(
            link_ends(&deduped),
            vec![(
                "soa://topic/1".to_string(),
                "soa://topic/1".to_string(),
                "run://pass/new-1".to_string()
            )],
            "{deduped:#?}"
        );
    }

    // ---- apply_ops_and_run_flow_passes — the shared interpretation tail ----
    //
    // The central wiring claim of the spawn slice: an interpretation pass
    // whose ops CREATE an instance of a class some flow lists in `inputTypes`
    // ends with a `FlowInstance` on that item — and the created-bases capture
    // happens before the ops move into the apply. Both interpretation paths
    // (single-shot + harness) share this tail, so this covers the call
    // Marvin flagged as untested without needing an LLM in the loop.

    fn tail_task() -> AITask {
        AITask {
            model_id: "gemma3:12b".to_string(),
            system_prompt: "You extract typed instances.".to_string(),
            prompt_examples: Vec::new(),
            ..Default::default()
        }
    }

    fn tail_create_task_op(base: &str) -> InterpretationOp {
        InterpretationOp::Create {
            base: base.to_string(),
            class: "Task".to_string(),
            values: serde_json::Map::from_iter([(
                "title".to_string(),
                serde_json::json!("write the spawn wiring test"),
            )]),
        }
    }

    async fn run_tail(
        p: &mut PerspectiveInstance,
        shapes: &[ModelShape],
        ctx: &AgentContext,
        ops: Vec<InterpretationOp>,
        flow_filter: Option<&[String]>,
    ) -> (Vec<String>, Vec<String>) {
        apply_ops_and_run_flow_passes(
            p,
            shapes,
            ops,
            &tail_task(),
            uuid::Uuid::new_v4().to_string(),
            "1700000000000".to_string(),
            ctx,
            None,
            None,
            None,
            &[],
            &[],
            flow_filter,
            &[],
        )
        .await
        .expect("apply_ops_and_run_flow_passes failed")
    }

    async fn live_on(p: &PerspectiveInstance, base: &str) -> Vec<FlowInstanceRecord> {
        load_flow_instances(p, std::slice::from_ref(&base.to_string()))
            .await
            .expect("load_flow_instances failed")
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn interpretation_tail_spawns_flow_instance_on_created_item() {
        let (mut perspective, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        seed_flow(
            &mut perspective,
            &ctx,
            &delivery_flow_json_for("Task"),
            "Delivery",
        )
        .await;

        let base = "soa://tail/task/created";
        let (bases, _proposals) = run_tail(
            &mut perspective,
            &shapes,
            &ctx,
            vec![tail_create_task_op(base)],
            None,
        )
        .await;

        assert!(
            bases.iter().any(|b| b == base),
            "the Create op must land as a written base, got {bases:?}"
        );
        let live = live_on(&perspective, base).await;
        assert_eq!(
            live.len(),
            1,
            "exactly one FlowInstance must spawn on the created Task"
        );
        assert_eq!(live[0].flow_uri, "delivery://DeliveryFlow");
        let did = crate::agent::did_for_context(&ctx).expect("did");
        assert_eq!(
            crate::perspectives::flow_instance::replica_state::FlowReplicaState::current_state(
                &perspective.uuid,
                &did,
                &live[0].instance_uri,
            )
            .expect("recorded state")
            .as_deref(),
            Some("identified"),
            "fresh instance starts in the flow's first state by value"
        );
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn interpretation_tail_honours_empty_flow_selection() {
        let (mut perspective, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        seed_flow(
            &mut perspective,
            &ctx,
            &delivery_flow_json_for("Task"),
            "Delivery",
        )
        .await;

        // `Some(&[])` is the auto-processor's "no flows selected" — the pass
        // must be flow-blind even though the catalogue has a matching flow.
        let base = "soa://tail/task/filtered";
        let (bases, proposals) = run_tail(
            &mut perspective,
            &shapes,
            &ctx,
            vec![tail_create_task_op(base)],
            Some(&[]),
        )
        .await;

        assert!(bases.iter().any(|b| b == base), "the write itself proceeds");
        assert!(proposals.is_empty(), "flow-blind pass mints no proposals");
        let live = live_on(&perspective, base).await;
        assert!(
            live.is_empty(),
            "deselected flows must not spawn, got {live:?}"
        );
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn interpretation_tail_does_not_spawn_on_updates() {
        let (mut perspective, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        seed_flow(
            &mut perspective,
            &ctx,
            &delivery_flow_json_for("Task"),
            "Delivery",
        )
        .await;

        // Seed the Task first (a "pre-existing" item), then run the tail with
        // only an Update op on it. Spawn is scoped to created instances
        // (design §10 v1) — the capture from the op list must exclude it.
        let base = "soa://tail/task/updated";
        seed_instance(&mut perspective, &ctx, &shapes[0], base, "already here").await;

        let (_bases, _proposals) = run_tail(
            &mut perspective,
            &shapes,
            &ctx,
            vec![InterpretationOp::Update {
                base: base.to_string(),
                class: "Task".to_string(),
                values: serde_json::Map::from_iter([(
                    "title".to_string(),
                    serde_json::json!("edited title"),
                )]),
            }],
            None,
        )
        .await;

        let live = live_on(&perspective, base).await;
        assert!(
            live.is_empty(),
            "an updated (not created) item must not spawn, got {live:?}"
        );
    }

    fn existing_of(ids: &[(&str, &str)]) -> ExistingInstances {
        let mut out: ExistingInstances = HashMap::new();
        for (class, id) in ids {
            out.entry(class.to_string())
                .or_default()
                .push(InstanceContext {
                    id: id.to_string(),
                    title: format!("title of {id}"),
                    class: class.to_string(),
                    properties: Default::default(),
                    updated_at: String::new(),
                });
        }
        out
    }

    /// #1257: the auto-processor passes a cursor of turn hashes and (usually)
    /// no scope. Flow subjects must be the records the prompt shows as
    /// `existing`, never the turn hashes, so a flow on an existing record
    /// reaches the prompt.
    #[test]
    fn flow_subjects_are_the_existing_records_without_a_scope() {
        let existing = existing_of(&[
            ("Task", "soa://task/b"),
            ("Task", "soa://task/a"),
            ("Intention", "soa://intention/x"),
        ]);
        assert_eq!(
            flow_subjects_for_pass(&existing, None),
            vec!["soa://intention/x", "soa://task/a", "soa://task/b"],
        );
        // What the auto-processor's cursor carries: turn hashes. None of them
        // may become a subject.
        let turn_hash = crate::perspectives::auto_processor::watcher::turn_id(
            "did:key:alice",
            "Can you ship the parser?",
            "2026-11-04T10:00:00Z",
        );
        assert!(!flow_subjects_for_pass(&existing, None).contains(&turn_hash));
    }

    /// The manual path (scope, no cursor) loaded the scope anchor's flows
    /// before #1257; it still does, next to the existing records under it.
    #[test]
    fn flow_subjects_keep_the_scope_anchor_and_dedupe() {
        let existing = existing_of(&[("Task", "soa://task/a"), ("Task", "soa://task/a")]);
        let scope = Scope::Raw {
            id: "soa://project/p".to_string(),
            predicate: "ns://has_task".to_string(),
        };
        assert_eq!(
            flow_subjects_for_pass(&existing, Some(&scope)),
            vec!["soa://project/p", "soa://task/a"],
        );
        assert_eq!(
            flow_subjects_for_pass(&HashMap::new(), Some(&scope)),
            vec!["soa://project/p"],
        );
    }

    /// Nothing existing and no scope: no subjects, so no flow is loaded
    /// (the #929 J#1 bound: never a whole-perspective sweep).
    #[test]
    fn flow_subjects_are_empty_with_nothing_existing_and_no_scope() {
        assert!(flow_subjects_for_pass(&HashMap::new(), None).is_empty());
    }

    /// #1257 end to end on a real perspective: a live FlowInstance whose
    /// subject is an existing Task reaches `gather_active_flow_contexts`
    /// through the subjects the run computes from `existing_instance_context`
    /// (the auto-processor shape: no scope; its cursor holds only turn hashes).
    #[tokio::test(flavor = "multi_thread")]
    async fn flow_context_loads_for_an_existing_record_without_a_scope() {
        let (mut perspective, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        seed_flow(
            &mut perspective,
            &ctx,
            &delivery_flow_json_for("Task"),
            "Delivery",
        )
        .await;
        let task = "soa://flowctx/task/existing";
        let other = "soa://flowctx/task/no-flow";
        seed_instance(&mut perspective, &ctx, &shapes[0], task, "ship the parser").await;
        seed_instance(&mut perspective, &ctx, &shapes[0], other, "write the docs").await;
        let inst_uri = crate::perspectives::flow_classes::mint_flow_instance(
            &mut perspective,
            "delivery://DeliveryFlow",
            task,
            "identified",
            "flowctx-1257",
            None,
            &ctx,
        )
        .await
        .expect("mint_flow_instance");

        let existing_ctx = existing_instance_context(&perspective, &shapes, None)
            .await
            .expect("existing_instance_context");
        let subjects = flow_subjects_for_pass(&existing_ctx, None);
        assert_eq!(subjects, vec![task.to_string(), other.to_string()]);

        let flows = crate::perspectives::flow_context::gather_active_flow_contexts(
            &perspective,
            &ctx,
            &subjects,
            None,
        )
        .await;
        assert_eq!(
            flows.len(),
            1,
            "one live flow on the existing Task, got {flows:?}"
        );
        assert_eq!(flows[0].subject, task);
        assert_eq!(flows[0].instance_uri, inst_uri);
        assert_eq!(flows[0].current_state, "identified");
    }
}

/// A parsed empty answer (`[]`, or instances and flow proposals both empty)
/// on a pass that had transcript items is one sampling miss. These tests
/// drive that pass through the real runner and a scripted llama-server,
/// the same stub the thinking-off retry uses.
#[cfg(test)]
mod empty_answer_retry_tests {
    use super::run_interpretation_with_strategy_and_model;
    use crate::ai_service::AIService;
    use crate::db::Ad4mDb;
    use crate::perspectives::auto_processor::config::processor_node;
    use crate::perspectives::auto_processor::cursor::load_processed_source_ids;
    use crate::perspectives::interpretation::DedupStrategy;
    use crate::perspectives::interpretation::InterpretationRunCursor;
    use crate::perspectives::interpretation::TranscriptTurn;
    use crate::perspectives::interpretation_test_support::{
        graph_titles_lower, seed_instance, setup_perspective_no_llm, TASK_SDNA,
    };
    use crate::types::{Endpoint, EndpointKind, ModelInput, ModelType};

    const RECORD: &str = r#"[{"class":"Task","title":"Write the spec"}]"#;
    const FLOW_ONLY: &str = r#"{"instances":[],"flow_proposals":[{"instance":"ad4m://flow/instance/1","toState":"scoped"}]}"#;

    pub(super) fn reply(content: &str, finish: &str) -> String {
        serde_json::json!({
            "choices": [{
                "message": { "content": content },
                "finish_reason": finish
            }]
        })
        .to_string()
    }

    fn body(request: &mockito::Request) -> serde_json::Value {
        serde_json::from_slice(request.body().unwrap()).unwrap()
    }

    fn thinking_on(request: &mockito::Request) -> bool {
        body(request).get("chat_template_kwargs").is_none()
    }

    fn thinking_off(request: &mockito::Request) -> bool {
        body(request)["chat_template_kwargs"]["enable_thinking"] == false
    }

    fn has_zero_base_nudge(request: &mockito::Request) -> bool {
        body(request)
            .get("messages")
            .and_then(|messages| messages.as_array())
            .is_some_and(|messages| {
                messages.iter().any(|message| {
                    message
                        .get("content")
                        .and_then(|content| content.as_str())
                        .is_some_and(|text| text.contains(super::ZERO_BASE_NUDGE))
                })
            })
    }

    fn thinking_off_plain(request: &mockito::Request) -> bool {
        thinking_off(request) && !has_zero_base_nudge(request)
    }

    fn thinking_off_nudged(request: &mockito::Request) -> bool {
        thinking_off(request) && has_zero_base_nudge(request)
    }

    pub(super) async fn install_llama(base_url: &str) {
        AIService::init_global_instance().await.expect("AIService");
        let service = AIService::global_instance().await.expect("AIService");
        service.wait_loaded().await;
        let name = format!("empty-retry-{}", uuid::Uuid::new_v4());
        let mut endpoint = Endpoint::for_test(&name, EndpointKind::LlamaServer, base_url, &name);
        // Large enough that the interpretation prompt is not a size failure.
        // The empty retry is about a parsed `[]`, not a window overflow.
        endpoint.max_num_ctx = Some(131_072);
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&endpoint)).expect("endpoint");
        let model_id = service
            .add_model(ModelInput {
                name: format!("empty-retry-{}", uuid::Uuid::new_v4()),
                model_type: ModelType::Llm,
                endpoint_id: endpoint.id,
                remote_model: "m".into(),
                native_tools: None,
            })
            .await
            .expect("model");
        service
            .set_default_model(ModelType::Llm, model_id)
            .await
            .expect("default model");
    }

    async fn interpret(
        base_url: &str,
        turns: &[TranscriptTurn],
    ) -> (anyhow::Result<super::InterpretationOutcome>, Vec<String>) {
        // `ensure_db_init` (inside the perspective setup) replaces the
        // in-memory database the first time this process calls it. Register
        // the model after that, or the prompt resolves `default` against an
        // empty database.
        let (mut perspective, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        install_llama(base_url).await;
        let outcome = run_interpretation_with_strategy_and_model(
            &mut perspective,
            &shapes,
            turns,
            "ad4m://empty-retry/",
            &ctx,
            &DedupStrategy::default(),
            None,
            None,
            None,
            false,
            None,
            None,
        )
        .await;
        let titles = graph_titles_lower(&perspective, &shapes).await;
        (outcome, titles)
    }

    pub(super) fn said(text: &str) -> Vec<TranscriptTurn> {
        vec![TranscriptTurn::from_speaker_text("Ada", text)]
    }

    /// `[]`, then a Task. The record is stored and the model is called twice.
    /// Both calls leave thinking on: this retry is not the thinking-off retry.
    #[tokio::test]
    async fn empty_answer_then_a_record_is_stored_and_the_model_is_called_twice() {
        let mut upstream = mockito::Server::new_async().await;
        // mockito 1.7.2 serves the oldest mock that still needs hits.
        let first = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_on)
            .with_body(reply("[]", "stop"))
            .expect(1)
            .create_async()
            .await;
        let second = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_on)
            .with_body(reply(RECORD, "stop"))
            .expect(1)
            .create_async()
            .await;
        let thinking_off_call = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_off)
            .expect(0)
            .create_async()
            .await;

        let (outcome, titles) =
            interpret(&upstream.url(), &said("Please write the spec by Friday")).await;
        assert!(
            outcome.is_ok(),
            "the retry's record must be applied, got {outcome:?}"
        );
        assert!(
            titles.iter().any(|title| title == "write the spec"),
            "the record from the second answer must be stored, got {titles:?}"
        );
        first.assert_async().await;
        second.assert_async().await;
        thinking_off_call.assert_async().await;
    }

    /// Small talk: transcript items, and both answers are `[]`. One retry,
    /// then nothing is stored. The model is called exactly twice.
    #[tokio::test]
    async fn empty_answer_on_small_talk_retries_once_and_stores_nothing() {
        let mut upstream = mockito::Server::new_async().await;
        let calls = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_on)
            .with_body(reply("[]", "stop"))
            .expect(2)
            .create_async()
            .await;
        let thinking_off_call = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_off)
            .expect(0)
            .create_async()
            .await;

        let (outcome, titles) = interpret(&upstream.url(), &said("hey")).await;
        assert!(
            outcome.is_ok(),
            "a second empty answer is a successful pass, got {outcome:?}"
        );
        assert!(
            titles.is_empty(),
            "small talk stores nothing, got {titles:?}"
        );
        assert!(
            outcome.unwrap().bases.is_empty(),
            "the pass writes no bases"
        );
        calls.assert_async().await;
        thinking_off_call.assert_async().await;
    }

    /// No transcript items: a parsed `[]` is not a miss. One call.
    #[tokio::test]
    async fn empty_answer_with_no_transcript_items_is_not_retried() {
        let mut upstream = mockito::Server::new_async().await;
        let only = upstream
            .mock("POST", "/v1/chat/completions")
            .with_body(reply("[]", "stop"))
            .expect(1)
            .create_async()
            .await;

        let (outcome, titles) = interpret(&upstream.url(), &[]).await;
        assert!(outcome.is_ok(), "{outcome:?}");
        assert!(titles.is_empty(), "{titles:?}");
        only.assert_async().await;
    }

    /// The first answer already has an instance. One call, and it is stored.
    #[tokio::test]
    async fn empty_answer_is_not_retried_when_the_first_answer_has_instances() {
        let mut upstream = mockito::Server::new_async().await;
        let only = upstream
            .mock("POST", "/v1/chat/completions")
            .with_body(reply(RECORD, "stop"))
            .expect(1)
            .create_async()
            .await;

        let (outcome, titles) =
            interpret(&upstream.url(), &said("Please write the spec by Friday")).await;
        assert!(outcome.is_ok(), "{outcome:?}");
        assert!(
            titles.iter().any(|title| title == "write the spec"),
            "{titles:?}"
        );
        only.assert_async().await;
    }

    /// The first answer has a flow proposal and no instances. One call.
    #[tokio::test]
    async fn empty_answer_is_not_retried_when_the_first_answer_has_flow_proposals() {
        let mut upstream = mockito::Server::new_async().await;
        let only = upstream
            .mock("POST", "/v1/chat/completions")
            .with_body(reply(FLOW_ONLY, "stop"))
            .expect(1)
            .create_async()
            .await;

        let (outcome, titles) = interpret(&upstream.url(), &said("Move the spec to scoped")).await;
        assert!(outcome.is_ok(), "{outcome:?}");
        assert!(
            titles.is_empty(),
            "a proposal alone writes no Task, got {titles:?}"
        );
        only.assert_async().await;
    }

    /// The empty-answer retry is one call with thinking still on. A cut or
    /// empty reply on that call does not add the thinking-off retry, and the
    /// zero-base ask does not run while thinking is still on.
    #[tokio::test]
    async fn empty_answer_retry_does_not_add_a_thinking_off_call() {
        let mut upstream = mockito::Server::new_async().await;
        // Oldest mock that still needs hits is served first.
        let first = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_on)
            .with_body(reply("[]", "stop"))
            .expect(1)
            .create_async()
            .await;
        let second = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_on)
            .with_body(reply("", "length"))
            .expect(1)
            .create_async()
            .await;
        let thinking_off_call = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_off)
            .expect(0)
            .create_async()
            .await;

        let (outcome, titles) =
            interpret(&upstream.url(), &said("Please write the spec by Friday")).await;
        assert!(
            outcome.is_ok(),
            "a retry that does not parse keeps the first empty answer, got {outcome:?}"
        );
        assert!(titles.is_empty(), "{titles:?}");
        first.assert_async().await;
        second.assert_async().await;
        thinking_off_call.assert_async().await;
    }

    /// An empty first reply spends the thinking-off retry, and that retry
    /// parses as no ops. A non-empty transcript that would write no bases is
    /// asked once more. The third reply is a Task and the base is stored.
    /// The third call is the nudged thinking-off one.
    #[tokio::test]
    async fn empty_then_no_ops_on_a_non_empty_transcript_is_asked_once_more() {
        let mut upstream = mockito::Server::new_async().await;
        let first = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_on)
            .with_body(reply("", "stop"))
            .expect(1)
            .create_async()
            .await;
        let second = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_off_plain)
            .with_body(reply("[]", "stop"))
            .expect(1)
            .create_async()
            .await;
        let third = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_off_nudged)
            .with_body(reply(RECORD, "stop"))
            .expect(1)
            .create_async()
            .await;

        let (outcome, titles) =
            interpret(&upstream.url(), &said("Please write the spec by Friday")).await;
        let outcome = outcome.expect("the nudged reply is applied");
        assert!(
            !outcome.bases.is_empty(),
            "the third answer must write a base, got {outcome:?}"
        );
        assert!(
            titles.iter().any(|title| title == "write the spec"),
            "the record from the nudged answer must be stored, got {titles:?}"
        );
        first.assert_async().await;
        second.assert_async().await;
        third.assert_async().await;
    }

    /// The same empty-then-`[]` shape, and the extra attempt is empty too.
    /// Exactly one extra attempt: no fourth call, and nothing is stored.
    #[tokio::test]
    async fn a_second_empty_answer_ends_after_exactly_one_extra_attempt() {
        let mut upstream = mockito::Server::new_async().await;
        let first = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_on)
            .with_body(reply("", "stop"))
            .expect(1)
            .create_async()
            .await;
        let second = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_off_plain)
            .with_body(reply("[]", "stop"))
            .expect(1)
            .create_async()
            .await;
        let third = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_off_nudged)
            .with_body(reply("[]", "stop"))
            .expect(1)
            .create_async()
            .await;
        // A fourth call has no mock left. mockito would answer 501 and the
        // pass would fail; the expects above are the bound.
        let (outcome, titles) =
            interpret(&upstream.url(), &said("Please write the spec by Friday")).await;
        let outcome = outcome.expect("a second empty answer still finishes the pass");
        assert!(
            outcome.bases.is_empty(),
            "the extra attempt proposed nothing, got {outcome:?}"
        );
        assert!(titles.is_empty(), "{titles:?}");
        first.assert_async().await;
        second.assert_async().await;
        third.assert_async().await;
    }

    /// Ops that `resolve_already_present` drops are a real answer. An empty
    /// first reply still takes the thinking-off retry, and that reply names
    /// a Task the graph already holds. bases stay 0, and the nudged call
    /// does not run.
    #[tokio::test]
    async fn already_present_answer_does_not_trigger_the_extra_retry() {
        let mut upstream = mockito::Server::new_async().await;
        let first = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_on)
            .with_body(reply("", "stop"))
            .expect(1)
            .create_async()
            .await;
        let already = r#"[{"class":"Task","title":"Write the spec"}]"#;
        let second = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_off_plain)
            .with_body(reply(already, "stop"))
            .expect(1)
            .create_async()
            .await;
        let nudged = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_off_nudged)
            .expect(0)
            .create_async()
            .await;

        let (mut perspective, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        seed_instance(
            &mut perspective,
            &ctx,
            &shapes[0],
            "soa://zero-base/existing",
            "Write the spec",
        )
        .await;
        install_llama(&upstream.url()).await;
        let outcome = run_interpretation_with_strategy_and_model(
            &mut perspective,
            &shapes,
            &said("Please write the spec by Friday"),
            "ad4m://empty-retry/",
            &ctx,
            &DedupStrategy::default(),
            None,
            None,
            None,
            false,
            None,
            None,
        )
        .await;
        let outcome = outcome.expect("an already-present answer finishes the pass");
        assert!(
            outcome.bases.is_empty(),
            "a duplicate create writes no base, got {outcome:?}"
        );
        let titles = graph_titles_lower(&perspective, &shapes).await;
        assert_eq!(
            titles,
            vec!["write the spec".to_string()],
            "the seeded task stays the only one, got {titles:?}"
        );
        first.assert_async().await;
        second.assert_async().await;
        nudged.assert_async().await;
    }

    /// The retry's request fails. The pass returns that error and does not
    /// mint a run, so the cursor does not name the item. A later pass still
    /// processes it.
    #[tokio::test]
    async fn empty_answer_retry_transport_failure_does_not_commit_the_cursor() {
        let mut upstream = mockito::Server::new_async().await;
        // Oldest mock that still needs hits is served first.
        let first = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_on)
            .with_body(reply("[]", "stop"))
            .expect(1)
            .create_async()
            .await;
        let failed = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_on)
            .with_status(500)
            .with_body("upstream unavailable")
            .expect(1)
            .create_async()
            .await;
        let later = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_on)
            .with_body(reply(RECORD, "stop"))
            .expect(1)
            .create_async()
            .await;
        let thinking_off_call = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_off)
            .expect(0)
            .create_async()
            .await;

        let (mut perspective, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        install_llama(&upstream.url()).await;
        let cursor = InterpretationRunCursor {
            processor: processor_node("empty-retry-transport"),
            sources: vec!["turn-missed".into()],
        };
        let turns = said("Please write the spec by Friday");
        let outcome = run_interpretation_with_strategy_and_model(
            &mut perspective,
            &shapes,
            &turns,
            "ad4m://empty-retry/",
            &ctx,
            &DedupStrategy::default(),
            None,
            None,
            Some(&cursor),
            false,
            None,
            None,
        )
        .await;
        let message = format!(
            "{:#}",
            outcome.expect_err("the retry's transport error fails the pass")
        );
        assert!(
            message.contains("500"),
            "the pass must surface the upstream status, got {message}"
        );
        let titles = graph_titles_lower(&perspective, &shapes).await;
        assert!(
            titles.is_empty(),
            "a failed retry stores nothing, got {titles:?}"
        );
        // The failure wrote no run. Register the class so the cursor query
        // is a read of an empty set, not a missing-class error.
        crate::perspectives::interpretation::ensure_interpretation_overlay_classes(
            &mut perspective,
            &ctx,
        )
        .await
        .expect("overlay classes");
        let now = chrono::Utc::now().timestamp_millis();
        let processed = load_processed_source_ids(&perspective, "empty-retry-transport", now, None)
            .await
            .expect("cursor");
        assert!(
            !processed.contains("turn-missed"),
            "a failed retry must not commit the cursor, got {processed:?}"
        );

        let outcome = run_interpretation_with_strategy_and_model(
            &mut perspective,
            &shapes,
            &turns,
            "ad4m://empty-retry/",
            &ctx,
            &DedupStrategy::default(),
            None,
            None,
            Some(&cursor),
            false,
            None,
            None,
        )
        .await;
        assert!(
            outcome.is_ok(),
            "a later pass processes the item, got {outcome:?}"
        );
        let processed = load_processed_source_ids(
            &perspective,
            "empty-retry-transport",
            chrono::Utc::now().timestamp_millis(),
            None,
        )
        .await
        .expect("cursor");
        assert!(
            processed.contains("turn-missed"),
            "the later pass commits the cursor, got {processed:?}"
        );
        let titles = graph_titles_lower(&perspective, &shapes).await;
        assert!(
            titles.iter().any(|title| title == "write the spec"),
            "the later pass stores the record, got {titles:?}"
        );
        first.assert_async().await;
        failed.assert_async().await;
        later.assert_async().await;
        thinking_off_call.assert_async().await;
    }

    /// The retry's text does not parse. The pass keeps the first empty
    /// answer, and the debug capture is that first answer, not the text
    /// that failed to parse.
    #[tokio::test]
    async fn empty_answer_retry_that_does_not_parse_restores_the_debug_capture() {
        let mut upstream = mockito::Server::new_async().await;
        let first = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_on)
            .with_body(reply("[]", "stop"))
            .expect(1)
            .create_async()
            .await;
        let second = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_on)
            .with_body(reply("NOT-JSON-RETRY", "stop"))
            .expect(1)
            .create_async()
            .await;
        let thinking_off_call = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_off)
            .expect(0)
            .create_async()
            .await;

        let (mut perspective, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        install_llama(&upstream.url()).await;
        let outcome = run_interpretation_with_strategy_and_model(
            &mut perspective,
            &shapes,
            &said("Please write the spec by Friday"),
            "ad4m://empty-retry/",
            &ctx,
            &DedupStrategy::default(),
            None,
            None,
            None,
            true,
            None,
            None,
        )
        .await;
        let outcome = outcome.expect("an unparseable retry keeps the first answer");
        assert!(
            outcome.bases.is_empty(),
            "the first answer was empty, got {outcome:?}"
        );
        let debug = outcome.debug.expect("emit_debug_events keeps the capture");
        assert_eq!(
            debug.response, "[]",
            "the capture must be the first answer, not the unparseable retry"
        );
        assert!(
            debug.prompt.contains("Please write the spec by Friday"),
            "the capture is this pass's prompt"
        );
        let titles = graph_titles_lower(&perspective, &shapes).await;
        assert!(titles.is_empty(), "{titles:?}");
        first.assert_async().await;
        second.assert_async().await;
        thinking_off_call.assert_async().await;
    }

    fn has_parse_feedback(request: &mockito::Request) -> bool {
        body(request)
            .get("messages")
            .and_then(|messages| messages.as_array())
            .is_some_and(|messages| {
                messages.iter().any(|message| {
                    message
                        .get("content")
                        .and_then(|content| content.as_str())
                        .is_some_and(|text| text.contains("Your previous answer was rejected"))
                })
            })
    }

    /// The first answer has no `class`, so the parse fails; the retry carries
    /// the error, and its answer parses. The stored prompt is the one the kept
    /// answer was sampled from: the retry prompt with the line, not the first.
    #[tokio::test]
    async fn a_retry_after_a_parse_error_stores_the_prompt_that_carried_the_error() {
        let mut upstream = mockito::Server::new_async().await;
        let first = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(|request| !has_parse_feedback(request))
            .with_body(reply(r#"[{"title":"Write the spec"}]"#, "stop"))
            .expect(1)
            .create_async()
            .await;
        let second = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(has_parse_feedback)
            .with_body(reply(RECORD, "stop"))
            .expect(1)
            .create_async()
            .await;

        let (mut perspective, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        install_llama(&upstream.url()).await;
        let outcome = run_interpretation_with_strategy_and_model(
            &mut perspective,
            &shapes,
            &said("Please write the spec by Friday"),
            "ad4m://parse-feedback/",
            &ctx,
            &DedupStrategy::default(),
            None,
            None,
            None,
            true,
            None,
            None,
        )
        .await;
        let outcome = outcome.expect("the retry that names the error is applied");
        assert!(!outcome.bases.is_empty(), "{outcome:?}");
        let debug = outcome.debug.expect("emit_debug_events keeps the capture");
        assert!(
            debug.prompt.contains("Your previous answer was rejected")
                && debug.prompt.contains("missing field `class`"),
            "the stored prompt is the retry prompt, got {}",
            debug.prompt
        );
        assert!(
            debug.response.contains("Write the spec"),
            "the stored response is the reply that parsed, got {}",
            debug.response
        );
        first.assert_async().await;
        second.assert_async().await;
    }

    /// A data error can quote a long value of the answer: the feedback is cut
    /// to a fixed length, on a character boundary, and a short one is kept.
    #[test]
    fn the_parse_feedback_is_cut_to_a_fixed_length_on_a_character_boundary() {
        let short = "interpretation JSON parse failed: missing field `class`";
        assert_eq!(super::cap_feedback(short), short);
        let exact = "x".repeat(super::PARSE_FEEDBACK_CHARS);
        assert_eq!(super::cap_feedback(&exact), exact);

        let long = format!(
            "invalid type: string \"{}\", expected an object",
            "é😀".repeat(400)
        );
        let cut = super::cap_feedback(&long);
        assert_eq!(
            cut.chars().count(),
            super::PARSE_FEEDBACK_CHARS + 1,
            "{cut}"
        );
        assert!(cut.ends_with('…'), "{cut}");
        assert!(
            long.starts_with(cut.trim_end_matches('…')),
            "the cut is a prefix"
        );
    }

    /// The nudged reply parses. The stored prompt is that ask, including
    /// the line that the transcript contains items to classify, and the
    /// stored response is the reply that parsed.
    #[tokio::test]
    async fn a_parsed_nudged_reply_is_stored_as_the_debug_prompt() {
        let mut upstream = mockito::Server::new_async().await;
        let first = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_on)
            .with_body(reply("", "stop"))
            .expect(1)
            .create_async()
            .await;
        let second = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_off_plain)
            .with_body(reply("[]", "stop"))
            .expect(1)
            .create_async()
            .await;
        let third = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_off_nudged)
            .with_body(reply(RECORD, "stop"))
            .expect(1)
            .create_async()
            .await;

        let (mut perspective, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        install_llama(&upstream.url()).await;
        let outcome = run_interpretation_with_strategy_and_model(
            &mut perspective,
            &shapes,
            &said("Please write the spec by Friday"),
            "ad4m://empty-retry/",
            &ctx,
            &DedupStrategy::default(),
            None,
            None,
            None,
            true,
            None,
            None,
        )
        .await;
        let outcome = outcome.expect("the nudged reply is applied");
        assert!(!outcome.bases.is_empty(), "{outcome:?}");
        let debug = outcome.debug.expect("emit_debug_events keeps the capture");
        assert!(
            debug.prompt.contains(super::ZERO_BASE_NUDGE),
            "the stored prompt is the nudged ask, got {}",
            debug.prompt
        );
        assert!(
            debug.response.contains("Write the spec"),
            "the stored response is the reply that parsed, got {}",
            debug.response
        );
        first.assert_async().await;
        second.assert_async().await;
        third.assert_async().await;
    }

    /// The nudged call does not fit the window. The pass keeps the empty
    /// answer instead of failing, so a single item is not retired as
    /// oversized. A transport error would still fail the pass.
    #[tokio::test]
    async fn a_nudged_call_that_does_not_fit_keeps_the_empty_answer() {
        let mut upstream = mockito::Server::new_async().await;
        let first = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_on)
            .with_body(reply("", "stop"))
            .expect(1)
            .create_async()
            .await;
        let second = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_off_plain)
            .with_body(reply("[]", "stop"))
            .expect(1)
            .create_async()
            .await;
        let third = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(thinking_off_nudged)
            .with_status(400)
            .with_body("context window exceeded")
            .expect(1)
            .create_async()
            .await;

        let (outcome, titles) =
            interpret(&upstream.url(), &said("Please write the spec by Friday")).await;
        let outcome = outcome.expect("a nudge that does not fit keeps the empty answer");
        assert!(
            outcome.bases.is_empty(),
            "nothing new was parsed, got {outcome:?}"
        );
        assert!(titles.is_empty(), "{titles:?}");
        first.assert_async().await;
        second.assert_async().await;
        third.assert_async().await;
    }
}

/// A class that declares a property or collection `Local` cannot be interpreted: the pass
/// reads and writes shared links only. It is refused by name before the model is called.
#[cfg(test)]
mod local_class_tests {
    use super::empty_answer_retry_tests::{install_llama, reply, said};
    use super::*;
    use crate::perspectives::interpretation_test_support::{
        graph_titles_lower, setup_perspective_no_llm,
    };

    /// `owner` is a Local property.
    const LOCAL_OWNER_SDNA: &str = r#"{
      "target_class":"ns://Task",
      "constructor_actions":[{"action":"addLink","source":"this","predicate":"ns://type","target":"ns://task"}],
      "properties":[
        {"path":"ns://type","name":"type","has_value":"ns://task","min_count":1,"max_count":1},
        {"path":"ns://title","name":"title","identity":true,"min_count":1,"max_count":1,"resolve_language":"literal","setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://title","target":"value"}]},
        {"path":"ns://owner","name":"owner","local":true,"min_count":0,"max_count":1,"resolve_language":"literal","setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://owner","target":"value"}]}
      ]
    }"#;

    /// `blocks` is a Local collection.
    const LOCAL_BLOCKS_SDNA: &str = r#"{
      "target_class":"ns://Task",
      "constructor_actions":[{"action":"addLink","source":"this","predicate":"ns://type","target":"ns://task"}],
      "properties":[
        {"path":"ns://type","name":"type","has_value":"ns://task","min_count":1,"max_count":1},
        {"path":"ns://title","name":"title","identity":true,"min_count":1,"max_count":1,"resolve_language":"literal","setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://title","target":"value"}]},
        {"path":"ns://blocks","name":"blocks","local":true,"relation_kind":"hasMany","target_class_name":"Task","class":"ns://TaskShape"}
      ]
    }"#;

    const RECORD: &str = r#"[{"class":"Task","title":"Write the spec","owner":"Ada"}]"#;

    /// An LLM that must not be called.
    async fn uncalled_llm() -> (mockito::ServerGuard, mockito::Mock) {
        let mut upstream = mockito::Server::new_async().await;
        let call = upstream
            .mock("POST", "/v1/chat/completions")
            .with_body(reply(RECORD, "stop"))
            .expect(0)
            .create_async()
            .await;
        (upstream, call)
    }

    fn assert_refused(outcome: anyhow::Result<InterpretationOutcome>, property: &str) {
        let error = outcome.expect_err("a class with a Local property is refused");
        assert_eq!(
            error.to_string(),
            format!(
                "interpretation refuses class `Task`: its property `{property}` is Local, \
                 and interpretation reads and writes shared links only"
            )
        );
    }

    #[tokio::test]
    async fn a_class_with_a_local_property_is_refused_before_the_model_is_called() {
        let (upstream, call) = uncalled_llm().await;
        let (mut perspective, shapes, ctx) =
            setup_perspective_no_llm(&[("Task", LOCAL_OWNER_SDNA)]).await;
        install_llama(&upstream.url()).await;

        let outcome = run_interpretation_with_strategy_and_model(
            &mut perspective,
            &shapes,
            &said("Ada, write the spec"),
            "ad4m://local-class/",
            &ctx,
            &DedupStrategy::default(),
            None,
            None,
            None,
            false,
            None,
            None,
        )
        .await;

        call.assert_async().await;
        assert_refused(outcome, "owner");
        let titles = graph_titles_lower(&perspective, &shapes).await;
        assert!(titles.is_empty(), "nothing is written, got {titles:?}");
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn a_harness_pass_refuses_a_class_with_a_local_collection() {
        let (upstream, call) = uncalled_llm().await;
        let (mut perspective, shapes, ctx) =
            setup_perspective_no_llm(&[("Task", LOCAL_BLOCKS_SDNA)]).await;
        install_llama(&upstream.url()).await;

        let outcome = run_interpretation_with_harness_and_model(
            &mut perspective,
            &shapes,
            &said("Ada, write the spec"),
            "ad4m://local-class/",
            &ctx,
            None,
            None,
            None,
            4,
            None,
            None,
            false,
            None,
            None,
            &[],
        )
        .await;

        call.assert_async().await;
        assert_refused(outcome, "blocks");
    }
}
