//! `mutate`: the one way a client writes links. An ordered list of typed ops written in one
//! batch and committed once: instance ops (create, update, delete), the planner over
//! [`super::write`] where each op runs the validated write of its kind, and raw link ops
//! (addLink, addLinkExpression, removeLink, updateLink), which no shape checks.
//!
//! - A later op sees the earlier ones: an instance an earlier op created is found, one it
//!   removed is not (see [`Pending`]), and the link reads of the writes see the batch's staged
//!   links.
//! - The call applies all its graph writes or none. Without a `batch` the ops stage into a batch of
//!   their own that is committed at the end and discarded on failure. With a caller's `batch`
//!   they stage into a private copy of it, merged into the caller's batch in one step when the
//!   call succeeds and dropped when it fails; nothing is committed. A caller's batch that is
//!   gone by the merge (committed or discarded meanwhile) fails the call, and so does one that
//!   changed since the copy (a raw add, a raw update, another call's merge): the copy's result
//!   may no longer follow from it, so nothing is merged (`BatchConflict`, retryable).
//! - A call that only adds links of one status is written as one signed diff, with no batch
//!   of its own.
//! - An update op writes its `set` properties, then its `remove` items, then its `add` items.
//! - `removeLink` and `updateLink` name a link the store holds, not one an earlier op of the
//!   call adds. The commit checks that the store still holds it, and that no link is replaced
//!   twice.
//! - The links a call signs and the ones it was given signed are one store write. Each link
//!   result is the link its op wrote.
//!
//! Shape language interactions execute as the writer after each op stages, except
//! constructors whose ids are needed to stage. They execute outside link staging. Their
//! language effects cannot be rolled back on a later failure. Caller-owned batches refuse
//! them; the write core's own batch only makes the graph writes atomic.
//!
//! ## Why there is more here than a loop over ops: interaction commands
//!
//! A shape action can invoke a language interaction (`interact`) instead of only writing
//! links. Links stage in the batch and can be discarded; a language interaction takes effect
//! at once and cannot. Most of this module exists to keep "the call fails as a whole" true
//! in that world, by refusing before the first interaction whatever would make the call
//! fail after it:
//!
//! - Admission (the caller-batch refusal in `perspective_instance::interaction_commands`,
//!   and the caller's `expression:update` capability, which the API boundary requires of a
//!   write that can invoke an interaction — `write_runs_interactions` tells it whether one
//!   can) runs before any value of an interaction-bearing op is resolved, since custom
//!   resolvers can already create expressions.
//! - A constructor backed by a language interaction mints the new instance's id, so it has to
//!   run before the op can stage, and before the parent link exists. [`preflight_parent`]
//!   therefore checks that parent write (parent exists, relation declared,
//!   setter/collection/container rules) with a stand-in child id first; the real parent
//!   write still goes through the write core.
//! - Later ops may name a created instance by the id the client gave it before the language
//!   minted the real one (a provisional id, e.g. `test://temporary`). [`rewrite_aliases`] swaps
//!   it for the minted id, in reference positions only.
//! - [`parent_class`] and [`collection_targets`] resolve which class a parent relation or an
//!   `add`/`remove` writes to, including classes created or removed earlier in this call, so the
//!   checks above see the same state the writes will.
//! - If something still fails after an interaction ran, the error names the effects that
//!   happened (partial effects) instead of saying nothing was written.
//!
//! Without interaction commands all of this reduces to: stage each op, commit once.

use super::write::{
    add_to_collection_with, create_with, remove_from_collection_with, remove_with,
    require_members_left, update_with,
};
use super::{
    class_properties, find_property, instance_uri, link_target, resolve_class,
    InstanceAddToCollection, InstanceCreate, InstanceError, InstanceRemove,
    InstanceRemoveFromCollection, InstanceUpdate, Pending, WriteStep,
};
use crate::agent::AgentContext;
use crate::perspectives::model_query::builtin_classes::CONTAINER_URI;
use crate::perspectives::perspective_instance::{
    LinksChanged, MergeOutcome, PerspectiveInstance, Staged,
};
use crate::perspectives::shacl_parser::check_consensus_rule_links;
use crate::types::prefixes;
use crate::types::{
    DecoratedLinkExpression, Link, LinkExpression, LinkExpressionInput, LinkInput, LinkStatus,
};
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};
use std::collections::{BTreeMap, HashMap};
use ts_rs::TS;

/// One write of a `mutate` call.
#[derive(Debug, Clone, Deserialize, Serialize, TS)]
#[serde(tag = "op", rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub enum MutateOp {
    /// Create an instance of `class`.
    Create {
        /// The subject class, as the perspective names it.
        class: String,
        /// The new instance's URI. A random `ad4m://obj/...` one when absent.
        #[serde(default)]
        #[ts(optional)]
        id: Option<String>,
        /// Values by property name; an array of item URIs per collection. Required properties
        /// must be present.
        #[serde(default)]
        #[ts(optional, type = "Record<string, unknown>")]
        values: Map<String, Value>,
        /// Where to put the new instance.
        #[serde(default)]
        #[ts(optional)]
        parent: Option<ParentRef>,
    },
    /// Change an instance that exists, or that an earlier op of the call created.
    Update {
        class: String,
        id: String,
        /// Properties to set; the others stay. `null` or `""` clears one; an array on a
        /// relation sets its members.
        #[serde(default)]
        #[ts(optional, type = "Record<string, unknown>")]
        set: Map<String, Value>,
        /// Items to add, by collection name.
        #[serde(default)]
        #[ts(optional, type = "Record<string, string[]>")]
        add: BTreeMap<String, Vec<String>>,
        /// Items to remove, by collection name.
        #[serde(default)]
        #[ts(optional, type = "Record<string, string[]>")]
        remove: BTreeMap<String, Vec<String>>,
    },
    /// Remove an instance: the links on every predicate its class declares (or the class's
    /// Language call), then every link that points at it.
    Delete { class: String, id: String },
    /// Sign a link as the caller and add it. `status` is `shared` when absent.
    AddLink {
        link: LinkInput,
        #[serde(default)]
        #[ts(optional)]
        status: Option<LinkStatus>,
    },
    /// Add a link signed elsewhere: it keeps its author and proof and is judged as a peer's.
    AddLinkExpression {
        link: LinkExpression,
        #[serde(default)]
        #[ts(optional)]
        status: Option<LinkStatus>,
    },
    /// Remove the stored link with this source, predicate, target, author and timestamp.
    RemoveLink { link: LinkExpressionInput },
    /// Replace a stored link with one the caller signs; the status stays.
    #[serde(rename_all = "camelCase")]
    UpdateLink {
        old_link: LinkExpressionInput,
        new_link: LinkInput,
    },
}

/// Where a created instance goes.
#[derive(Debug, Clone, Deserialize, Serialize, TS)]
#[serde(untagged, rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub enum ParentRef {
    /// Into the `relation` collection of the parent, an instance of `model`. Without `model`,
    /// the one class of the parent instance that declares `relation`.
    Relation {
        id: String,
        relation: String,
        #[serde(default)]
        #[ts(optional)]
        model: Option<String>,
    },
    /// One plain link `parent --predicate--> child`.
    Predicate { id: String, predicate: String },
    /// Under the parent's own `children` relation, else `ad4m://has_child`.
    Contained { id: String },
}

/// What a `mutate` call returns besides the ids.
#[derive(Debug, Clone, Deserialize, Serialize, TS)]
#[serde(tag = "kind", rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub enum Returns {
    // Struct variants, not unit ones: serde's `deny_unknown_fields` does not reach a unit
    // variant of a tagged enum.
    /// The ids only.
    None {},
    /// The ids only; the default.
    Ids {},
    /// Also each created or updated instance as a read shows it after the commit, with only
    /// `properties` of it when given. Needs a call without `batch`: a caller's batch is not
    /// committed yet.
    Rows {
        #[serde(default)]
        #[ts(optional)]
        properties: Option<Vec<String>>,
    },
}

/// What a `mutate` call did.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[ts(export)]
pub struct PerspectiveMutateResult {
    /// One id per op, in order: the new instance's id for a create, the link's source for a
    /// link op, the id the op named else.
    pub ids: Vec<String>,
    /// With `returns: rows`: one entry per op, `null` for a delete or a link op.
    #[ts(optional, type = "Array<Record<string, unknown> | null>")]
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub rows: Option<Vec<Option<Value>>>,
    /// When the call has link ops: one entry per op, the link it added or removed (the new
    /// one for an update), `null` for an instance op. In a caller's batch, an added link is
    /// signed again by the commit.
    #[ts(optional)]
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub links: Option<Vec<Option<DecoratedLinkExpression>>>,
}

/// An op of a `mutate` call that was refused or failed. No staged graph writes were kept.
#[derive(Debug)]
pub struct MutateError {
    /// The op that failed; `None` for the call (an unknown `batch`, a failed commit).
    pub op_index: Option<usize>,
    pub error: InstanceError,
}

/// What one op wrote.
pub(crate) struct Mutated {
    /// Empty for a link op.
    pub class_name: String,
    pub id: String,
    pub deleted: bool,
    /// What a link op added or removed.
    pub link: Option<DecoratedLinkExpression>,
    pub details: WriteDetails,
}

impl Mutated {
    fn instance(class_name: String, id: String) -> Self {
        Mutated {
            class_name,
            id,
            deleted: false,
            link: None,
            details: WriteDetails::default(),
        }
    }

    fn link(link: DecoratedLinkExpression) -> Self {
        Mutated {
            class_name: String::new(),
            id: link.data.source.clone(),
            deleted: false,
            link: Some(link),
            details: WriteDetails::default(),
        }
    }
}

/// Validated write results retained for the single-op tool adapters.
#[derive(Default)]
pub(crate) struct WriteDetails {
    pub properties: Vec<String>,
    pub collections: Vec<super::CollectionItems>,
    pub parent: Option<String>,
    pub links_added: usize,
    pub links_removed: usize,
    pub already_member: bool,
}

fn call_error(error: InstanceError) -> MutateError {
    MutateError {
        op_index: None,
        error,
    }
}

/// Run `ops` in order with atomic graph writes; see the module doc.
pub(crate) async fn mutate(
    perspective: &mut PerspectiveInstance,
    agent: &AgentContext,
    ops: Vec<MutateOp>,
    batch: Option<String>,
) -> Result<Vec<Mutated>, MutateError> {
    mutate_validated(perspective, agent, ops, batch, true).await
}

/// Shared boundary; the SDK accepts object-valued string fields, while prose tools do not.
pub(super) async fn mutate_validated(
    perspective: &mut PerspectiveInstance,
    agent: &AgentContext,
    ops: Vec<MutateOp>,
    batch: Option<String>,
    json_objects: bool,
) -> Result<Vec<Mutated>, MutateError> {
    let (result, effects) =
        crate::perspectives::perspective_instance::track_language_interaction_effects(
            mutate_tracked(perspective, agent, ops, batch, json_objects),
        )
        .await;
    result.map_err(|mut failure| {
        if effects.attempted {
            failure.error = InstanceError::PartialEffects {
                minted_ids: effects.minted_ids,
                cause: Box::new(failure.error),
            };
        }
        failure
    })
}

async fn mutate_tracked(
    perspective: &mut PerspectiveInstance,
    agent: &AgentContext,
    ops: Vec<MutateOp>,
    batch: Option<String>,
    json_objects: bool,
) -> Result<Vec<Mutated>, MutateError> {
    if ops.is_empty() {
        return Ok(Vec::new());
    }
    if let Some((links, status)) = plain_additions(&ops) {
        return add_all(perspective, agent, links, status, batch).await;
    }
    match batch {
        Some(batch_id) => {
            // The ops stage into a private batch that starts as a copy of the caller's; a
            // success merges what they changed into the caller's batch in one step, a failure
            // drops the private batch. The caller's batch is touched only by that merge.
            let Some((private, base)) = perspective.fork_batch(&batch_id).await else {
                return Err(call_error(InstanceError::BatchNotFound { batch_id }));
            };
            let guard = DropDiscard::new(perspective, &private);
            match run_ops(perspective, agent, ops, &private, json_objects).await {
                Ok(done) => {
                    // Disarmed only once the merge has returned: a call cancelled while
                    // the merge waits for the batch store still discards the fork.
                    let outcome = perspective.merge_batch(&batch_id, &private, base).await;
                    guard.disarm();
                    match outcome {
                        MergeOutcome::Merged => Ok(done),
                        MergeOutcome::Gone => {
                            Err(call_error(InstanceError::BatchNotFound { batch_id }))
                        }
                        MergeOutcome::Conflict => {
                            Err(call_error(InstanceError::BatchConflict { batch_id }))
                        }
                    }
                }
                Err(error) => {
                    perspective.discard_batch(&private).await;
                    guard.disarm();
                    Err(error)
                }
            }
        }
        None => {
            let batch_id = perspective.create_batch().await;
            let guard = DropDiscard::new(perspective, &batch_id);
            match crate::perspectives::perspective_instance::with_owned_language_interaction_batch(
                batch_id.clone(),
                run_ops(perspective, agent, ops, &batch_id, json_objects),
            )
            .await
            {
                Ok(mut done) => {
                    let class_name = done.first().map(|m| m.class_name.clone());
                    // Disarmed once the commit has returned, whatever it answered: a
                    // cancel while it waits for the batch store still discards the batch.
                    // What the ops replaced must still be what they read (an empty property
                    // included), or two calls setting one single-valued property would both
                    // commit and leave two values: the commit checks it under the store's
                    // write lock. Link ops replace nothing they read, so a call of them alone
                    // expects nothing: writers of different links never refuse each other. The
                    // commit still checks that each link they remove is stored.
                    let expected = if done.iter().all(|m| m.link.is_some()) {
                        Ok(Some(Vec::new()))
                    } else {
                        perspective.expected_by_batch(&batch_id).await
                    };
                    let committed = match expected {
                        Ok(Some(expected)) => {
                            perspective
                                .commit_batch_if(batch_id.clone(), agent, &expected)
                                .await
                        }
                        Ok(None) => Err(anyhow::anyhow!("No batch found with given UUID")),
                        Err(error) => {
                            perspective.discard_batch(&batch_id).await;
                            Err(error)
                        }
                    };
                    guard.disarm();
                    let committed = committed.map_err(|error| {
                        if error.is::<LinksChanged>() {
                            return call_error(InstanceError::ConcurrentWrite);
                        }
                        call_error(InstanceError::Failed {
                            class_name: class_name.unwrap_or_default(),
                            step: WriteStep::Commit,
                            error,
                        })
                    })?;
                    let (committed, signed_again) = committed;
                    as_committed(&mut done, committed.additions, signed_again);
                    Ok(done)
                }
                Err(error) => {
                    perspective.discard_batch(&batch_id).await;
                    guard.disarm();
                    Err(error)
                }
            }
        }
    }
}

/// The links and status of a call that only adds links of one status, else `None`.
fn plain_additions(ops: &[MutateOp]) -> Option<(Vec<Link>, LinkStatus)> {
    let mut links = Vec::with_capacity(ops.len());
    let mut common = None;
    for op in ops {
        let MutateOp::AddLink { link, status } = op else {
            return None;
        };
        let status = status.clone().unwrap_or_default();
        if *common.get_or_insert_with(|| status.clone()) != status {
            return None;
        }
        links.push(Link::from(link.clone()));
    }
    common.map(|status| (links, status))
}

/// [`mutate`] for [`plain_additions`]: one signed diff, with nothing to stage first.
/// Staging them link by link signs each twice and accounts for each on its own.
async fn add_all(
    perspective: &mut PerspectiveInstance,
    agent: &AgentContext,
    links: Vec<Link>,
    status: LinkStatus,
    batch: Option<String>,
) -> Result<Vec<Mutated>, MutateError> {
    // Checked one by one, so a refusal names its op.
    for (index, link) in links.iter().enumerate() {
        let link = prefixes::expand_link(link.clone());
        link.validate()
            .and_then(|()| check_consensus_rule_links([&link]))
            .map_err(|error| MutateError {
                op_index: Some(index),
                error: link_error(error),
            })?;
    }
    if let Some(batch_id) = &batch {
        if !perspective.has_batch(batch_id).await {
            return Err(call_error(InstanceError::BatchNotFound {
                batch_id: batch_id.clone(),
            }));
        }
    }
    let added = perspective
        .add_links(links, status, batch, agent)
        .await
        .map_err(|error| call_error(link_error(error)))?;
    Ok(added.into_iter().map(Mutated::link).collect())
}

/// Report each link an op added as the commit stored it, with the judgement the store wrote.
/// The commit signs again the links the ops signed (`signed_again`: the staged signature, then
/// the stored one); a supplied link and an update's new half keep their signature. A result is
/// found by its signature alone, so a removed link is never taken for an added one.
fn as_committed(
    done: &mut [Mutated],
    added: Vec<DecoratedLinkExpression>,
    signed_again: Vec<(String, String)>,
) {
    let signed_again: HashMap<String, String> = signed_again.into_iter().collect();
    let mut stored: HashMap<String, DecoratedLinkExpression> = added
        .into_iter()
        .map(|link| (link.proof.signature.clone(), link))
        .collect();
    for link in done.iter_mut().filter_map(|m| m.link.as_mut()) {
        let signature = signed_again
            .get(&link.proof.signature)
            .unwrap_or(&link.proof.signature);
        if let Some(committed) = stored.remove(signature) {
            *link = committed;
        }
    }
}

/// Discards a batch when it is dropped still armed: a call the client cancels drops the
/// handler's future between two awaits, and the private batch it worked in must not stay
/// open (the caller's own batch is untouched until the merge, so nothing else needs undoing).
struct DropDiscard {
    perspective: PerspectiveInstance,
    batch_id: String,
    armed: bool,
}

impl DropDiscard {
    fn new(perspective: &PerspectiveInstance, batch_id: &str) -> Self {
        DropDiscard {
            perspective: perspective.clone(),
            batch_id: batch_id.to_string(),
            armed: true,
        }
    }

    /// The call ends the batch itself from here on.
    fn disarm(mut self) {
        self.armed = false;
    }
}

impl Drop for DropDiscard {
    fn drop(&mut self) {
        if !self.armed {
            return;
        }
        let perspective = self.perspective.clone();
        let batch_id = std::mem::take(&mut self.batch_id);
        // Native: only when a tokio runtime is running (Drop during shutdown has none).
        // wasm32 has no runtime handle; the task goes on `crate::rt` instead.
        #[cfg(not(target_arch = "wasm32"))]
        if let Ok(runtime) = tokio::runtime::Handle::try_current() {
            runtime.spawn(async move {
                perspective.discard_batch(&batch_id).await;
            });
        }
        #[cfg(target_arch = "wasm32")]
        {
            crate::rt::spawn(async move {
                perspective.discard_batch(&batch_id).await;
            });
        }
    }
}

async fn run_ops(
    perspective: &mut PerspectiveInstance,
    agent: &AgentContext,
    ops: Vec<MutateOp>,
    batch_id: &str,
    json_objects: bool,
) -> Result<Vec<Mutated>, MutateError> {
    let mut pending = Pending {
        json_objects,
        ..Pending::default()
    };
    let mut done = Vec::with_capacity(ops.len());
    let mut aliases = BTreeMap::new();
    for (index, mut op) in ops.into_iter().enumerate() {
        if let MutateOp::Create { class, .. } = &op {
            Box::pin(super::write::prepare_create_class(
                perspective,
                agent,
                class,
            ))
            .await
            .map_err(|error| MutateError {
                op_index: Some(index),
                error,
            })?;
        }
        rewrite_aliases(perspective, &mut op, &aliases)
            .await
            .map_err(|error| MutateError {
                op_index: Some(index),
                error,
            })?;
        let provisional = match &op {
            MutateOp::Create { id, .. } => id.clone(),
            _ => None,
        };
        // What the id's classes were before the op: a delete through an abstract class removes
        // the classes it reads, which only the state before it can name.
        let before = match &op {
            MutateOp::Delete { id, .. } => instance_uri("base_uri", id)
                .ok()
                .map(|id| pending.staged(&id)),
            _ => None,
        };
        let at = |error| MutateError {
            op_index: Some(index),
            error,
        };
        let interaction_step = match &op {
            MutateOp::Create { .. } => WriteStep::CreateSubject,
            MutateOp::Update { .. } => WriteStep::UpdateSubject,
            MutateOp::Delete { .. } => WriteStep::RemoveSubject,
            // A link op invokes no language: nothing is deferred for it.
            MutateOp::AddLink { .. }
            | MutateOp::AddLinkExpression { .. }
            | MutateOp::RemoveLink { .. }
            | MutateOp::UpdateLink { .. } => WriteStep::UpdateSubject,
        };
        // An op holds the large class-resolution and language futures. Keep that state
        // off the enclosing mutate's inline frame, including when mutations nest.
        let (mutated, interactions) =
            crate::perspectives::perspective_instance::defer_interaction_commands(Box::pin(
                run_op(perspective, agent, op, batch_id, &mut pending),
            ))
            .await;
        let mutated = mutated.map_err(at)?;
        interactions
            .run(perspective, batch_id, agent)
            .await
            .map_err(|error| {
                at(InstanceError::Failed {
                    class_name: mutated.class_name.clone(),
                    step: interaction_step,
                    error,
                })
            })?;
        if mutated.deleted {
            let at = |error| MutateError {
                op_index: Some(index),
                error,
            };
            let (class_name, shape) = resolve_class(perspective, &mutated.class_name)
                .await
                .map_err(at)?;
            let is_abstract = perspective
                .is_abstract_class(&class_name)
                .map_err(|error| {
                    at(InstanceError::Failed {
                        class_name: class_name.clone(),
                        step: WriteStep::ReadShape,
                        error,
                    })
                })?;
            if is_abstract {
                // The classes the abstract class reached, each as gone.
                let reached = perspective
                    .write_targets(
                        &class_name,
                        &link_target(&mutated.id),
                        &before.unwrap_or_default(),
                    )
                    .map_err(|error| {
                        at(InstanceError::Failed {
                            class_name: class_name.clone(),
                            step: WriteStep::RemoveSubject,
                            error,
                        })
                    })?;
                for target in &reached {
                    pending.removed(target, &mutated.id);
                }
            }
            pending.removed(&shape.target_class, &mutated.id);
        }
        if let Some(provisional) = provisional.filter(|id| !id.trim().is_empty()) {
            let given = link_target(provisional.trim());
            // Only an interaction constructor mints a different id. An identity alias
            // rewrites nothing, and under a reused id it would hide the minted id an
            // earlier create recorded.
            if given != mutated.id {
                aliases.insert(given, mutated.id.clone());
            }
        }
        done.push(mutated);
        #[cfg(test)]
        if index == 0 {
            let hook = perspective.mutate_gap_hook.lock().unwrap().take();
            if let Some(hook) = hook {
                hook().await;
            }
        }
    }
    Ok(done)
}

/// Replace provisional ids with the ids constructors minted earlier in this call.
///
/// A client cannot know the id a language constructor will mint, so it names the new
/// instance by an id of its own in the create and in later ops; `run_ops` records
/// provisional -> minted. Rewrite only typed reference positions (parent ids, relation values,
/// relation members): a scalar string such as a tag can equal a provisional id without
/// denoting that instance.
async fn rewrite_aliases(
    perspective: &PerspectiveInstance,
    op: &mut MutateOp,
    aliases: &BTreeMap<String, String>,
) -> Result<(), InstanceError> {
    if aliases.is_empty() {
        return Ok(());
    }
    let rewrite = |id: &mut String| {
        if id.trim().is_empty() {
            return;
        }
        if let Some(minted) = aliases.get(&link_target(id.trim())) {
            *id = minted.clone();
        }
    };
    let (class, values) = match op {
        MutateOp::Create {
            class,
            values,
            parent,
            ..
        } => {
            if let Some(parent) = parent {
                match parent {
                    ParentRef::Relation { id, .. }
                    | ParentRef::Predicate { id, .. }
                    | ParentRef::Contained { id } => rewrite(id),
                }
            }
            (class, values)
        }
        MutateOp::Update {
            class,
            id,
            set,
            add,
            remove,
        } => {
            rewrite(id);
            let (_, shape) = resolve_class(perspective, class).await?;
            let infos = class_properties(&shape);
            for (name, members) in add.iter_mut().chain(remove.iter_mut()) {
                if find_property(&infos, name).is_some_and(|info| info.relation().is_some()) {
                    for member in members {
                        rewrite(member);
                    }
                }
            }
            (class, set)
        }
        MutateOp::Delete { id, .. } => {
            rewrite(id);
            return Ok(());
        }
        // A link names its ends in full: no id of an instance is rewritten in it.
        MutateOp::AddLink { .. }
        | MutateOp::AddLinkExpression { .. }
        | MutateOp::RemoveLink { .. }
        | MutateOp::UpdateLink { .. } => return Ok(()),
    };
    let (_, shape) = resolve_class(perspective, class).await?;
    let infos = class_properties(&shape);
    for (name, value) in values {
        if find_property(&infos, name).is_some_and(|info| info.relation().is_some()) {
            match value {
                Value::String(id) => rewrite(id),
                Value::Array(members) => {
                    for member in members {
                        if let Value::String(id) = member {
                            rewrite(id);
                        }
                    }
                }
                _ => {}
            }
        }
    }
    Ok(())
}

/// The class of the instance `id` that declares `relation`; one class must, or the caller
/// names it. The classes of `id` are those the store shows plus those this call created it as,
/// less those it deleted it from.
fn parent_class(
    perspective: &PerspectiveInstance,
    id: &str,
    relation: &str,
    pending: &Pending,
) -> Result<String, InstanceError> {
    let parent_id = instance_uri("parent", id)?;
    let parent = link_target(&parent_id);
    let mut candidates = perspective
        .classes_declaring(&parent, relation, &pending.staged(&parent_id))
        .map_err(|error| InstanceError::Failed {
            class_name: String::new(),
            step: WriteStep::ReadShape,
            error,
        })?;
    if candidates.len() == 1 {
        return Ok(candidates.remove(0));
    }
    Err(InstanceError::ParentClassUnresolved {
        parent: id.to_string(),
        relation: relation.to_string(),
        candidates,
    })
}

/// The `(class, collection)` pairs an `add` or `remove` on `class` writes. A concrete class is
/// itself. Through an abstract class (#1435) it is each of the record's classes it reads that
/// has the collection, under its own name for it.
fn collection_targets(
    perspective: &PerspectiveInstance,
    class: &str,
    id: &str,
    collection: &str,
    pending: &Pending,
) -> Result<Vec<(String, String)>, InstanceError> {
    let failed = |error| InstanceError::Failed {
        class_name: class.to_string(),
        step: WriteStep::ResolveCollection {
            collection: collection.to_string(),
        },
        error,
    };
    if !perspective.is_abstract_class(class).map_err(failed)? {
        return Ok(vec![(class.to_string(), collection.to_string())]);
    }
    let base = link_target(&instance_uri("base_uri", id)?);
    let targets = perspective
        .collection_targets(class, &base, collection, &pending.staged(&base))
        .map_err(failed)?;
    if targets.is_empty() {
        return Err(failed(anyhow::anyhow!(
            "none of the record's classes read through '{class}' has '{collection}'"
        )));
    }
    Ok(targets)
}

fn link_error(error: anyhow::Error) -> InstanceError {
    InstanceError::Link {
        error: format!("{error:#}"),
    }
}

/// The `(class, base)` pairs whose shapes decide whether a `mutate` of `ops` can run
/// language interactions, as `PerspectiveInstance::write_runs_interactions` takes them at
/// the API boundary: each op's class with the record it writes (`base` `None` for a
/// create), plus the class a create's `parent` writes through — the `model` of a `Relation`
/// parent, or every class declaring `relation` when no `model` is given and the store does
/// not show the parent (an earlier op of the call may mint it). A `Contained` parent is
/// written through `Container`; a `Predicate` parent writes a raw link and runs no actions.
/// `base` is in the store's link-target form.
pub(crate) fn interaction_targets(
    perspective: &PerspectiveInstance,
    ops: &[MutateOp],
) -> Result<Vec<(String, Option<String>)>, MutateError> {
    let mut targets = Vec::new();
    for (op_index, op) in ops.iter().enumerate() {
        let failed = |error| MutateError {
            op_index: Some(op_index),
            error: InstanceError::Failed {
                class_name: String::new(),
                step: WriteStep::ReadShape,
                error,
            },
        };
        match op {
            MutateOp::Create { class, parent, .. } => {
                targets.push((class.clone(), None));
                match parent {
                    Some(ParentRef::Relation {
                        id,
                        relation,
                        model,
                    }) => {
                        let base = link_target(&instance_uri("parent", id).map_err(|error| {
                            MutateError {
                                op_index: Some(op_index),
                                error,
                            }
                        })?);
                        match model {
                            Some(model) => targets.push((model.clone(), Some(base))),
                            None => {
                                let mut classes = perspective
                                    .classes_declaring(&base, relation, &Staged::none())
                                    .map_err(failed)?;
                                if classes.is_empty() {
                                    // The parent may be minted by an earlier op of this
                                    // call: every class declaring `relation` decides.
                                    classes = perspective
                                        .shape_registry()
                                        .map_err(failed)?
                                        .iter()
                                        .filter(|s| {
                                            s.shape.properties.iter().any(|p| {
                                                p.name.as_deref() == Some(relation.as_str())
                                            })
                                        })
                                        .map(|s| s.shape.target_class.clone())
                                        .collect();
                                }
                                targets.extend(
                                    classes.into_iter().map(|class| (class, Some(base.clone()))),
                                );
                            }
                        }
                    }
                    Some(ParentRef::Contained { id }) => {
                        targets.push((CONTAINER_URI.to_string(), Some(link_target(id.trim()))))
                    }
                    Some(ParentRef::Predicate { .. }) | None => {}
                }
            }
            MutateOp::Update { class, id, .. } | MutateOp::Delete { class, id } => {
                let base =
                    link_target(&instance_uri("base_uri", id).map_err(|error| MutateError {
                        op_index: Some(op_index),
                        error,
                    })?);
                targets.push((class.clone(), Some(base)));
            }
            // A link op runs no language action.
            MutateOp::AddLink { .. }
            | MutateOp::AddLinkExpression { .. }
            | MutateOp::RemoveLink { .. }
            | MutateOp::UpdateLink { .. } => {}
        }
    }
    Ok(targets)
}

/// Check a create's parent write before a language constructor runs.
///
/// The constructor's language effect cannot be undone, and the parent link can only be
/// written once the constructor returned the id. So the checks the parent write would make
/// (parent exists, relation declared, setter / collection / container rules) run here first,
/// with a stand-in child id; a failure refuses the op before anything happened. The real
/// parent write still uses the shared write core.
async fn preflight_parent(
    perspective: &PerspectiveInstance,
    parent: &ParentRef,
    pending: &Pending,
) -> Result<(), InstanceError> {
    let (id, relation, model) = match parent {
        ParentRef::Predicate { id, .. } => {
            instance_uri("parent", id)?;
            return Ok(());
        }
        ParentRef::Contained { id } => {
            let parent = link_target(id.trim());
            return perspective
                .validate_container_actions(&parent, &pending.staged(&parent))
                .await
                .map_err(|error| InstanceError::Failed {
                    class_name: String::new(),
                    step: WriteStep::AddToParent { parent },
                    error,
                });
        }
        ParentRef::Relation {
            id,
            relation,
            model,
        } => (id, relation, model),
    };
    let model = match model {
        Some(model) => model.clone(),
        None => parent_class(perspective, id, relation, pending)?,
    };
    let (class_name, shape) = resolve_class(perspective, &model).await?;
    let infos = class_properties(&shape);
    let base = instance_uri("parent", id)?;
    // Any minted child is a reference. Its actual id is filled in after the constructor.
    let child = "ad4m://obj/child";
    if find_property(&infos, relation)
        .is_some_and(|info| info.relation().is_some() && !info.collection())
    {
        super::require_instance(
            perspective,
            &class_name,
            &shape.target_class,
            &base,
            pending,
        )
        .await?;
        let values = Map::from_iter([(relation.clone(), Value::String(child.into()))]);
        super::validate_properties(
            &shape,
            &values,
            super::WriteMode::Update,
            pending.json_objects,
        )
        .map_err(|errors| InstanceError::Validation {
            class_name: class_name.clone(),
            errors,
        })?;
        let errors = super::check_setters(&shape, &values);
        if !errors.is_empty() {
            return Err(InstanceError::Validation { class_name, errors });
        }
        perspective
            .validate_property_actions(&class_name, relation, "ad4m://setter", &base)
            .await
            .map_err(|error| InstanceError::Failed {
                class_name,
                step: WriteStep::UpdateSubject,
                error,
            })?;
    } else {
        super::language_interactions::prepare_collections(
            perspective,
            &[(model, relation.clone(), vec![child.into()])],
            &base,
            false,
            pending,
        )
        .await?;
    }
    Ok(())
}

async fn run_op(
    perspective: &mut PerspectiveInstance,
    agent: &AgentContext,
    op: MutateOp,
    batch_id: &str,
    pending: &mut Pending,
) -> Result<Mutated, InstanceError> {
    let batch = Some(batch_id.to_string());
    match op {
        MutateOp::Create {
            class,
            id,
            values,
            parent,
        } => {
            let (class, _) = resolve_class(perspective, &class).await?;
            if let Some(parent) = &parent {
                if perspective
                    .has_language_interaction_constructor(&class)
                    .await
                    .map_err(|error| InstanceError::Failed {
                        class_name: class.clone(),
                        step: WriteStep::CreateSubject,
                        error,
                    })?
                {
                    preflight_parent(perspective, parent, pending).await?;
                }
            }
            let contained = match &parent {
                Some(ParentRef::Contained { id }) => Some(id.clone()),
                _ => None,
            };
            let created = create_with(
                perspective,
                agent,
                InstanceCreate {
                    class_name: class,
                    properties: Some(values),
                    base_uri: id,
                    parent: contained,
                    batch_id: batch.clone(),
                },
                pending,
            )
            .await?;
            // The new instance is known to the parent writes below.
            let (_, shape) = resolve_class(perspective, &created.class_name).await?;
            pending.created(&shape.target_class, &created.class_name, &created.base_uri);
            match parent {
                Some(ParentRef::Relation {
                    id,
                    relation,
                    model,
                }) => {
                    let model = match model {
                        Some(model) => model,
                        None => parent_class(perspective, &id, &relation, pending)?,
                    };
                    // A single-valued relation (`@HasOne`) has one member: the child is what
                    // it points at now, a `set`, not an addition to a collection.
                    let (_, parent_shape) = resolve_class(perspective, &model).await?;
                    let single = find_property(&class_properties(&parent_shape), &relation)
                        .is_some_and(|info| info.relation().is_some() && !info.collection());
                    if single {
                        let mut properties = Map::new();
                        properties.insert(relation, Value::String(created.base_uri.clone()));
                        update_with(
                            perspective,
                            agent,
                            InstanceUpdate {
                                class_name: model,
                                base_uri: id,
                                properties,
                                batch_id: batch,
                            },
                            pending,
                        )
                        .await?;
                    } else {
                        add_to_collection_with(
                            perspective,
                            agent,
                            InstanceAddToCollection {
                                class_name: model,
                                base_uri: id,
                                collection: relation,
                                item_uri: created.base_uri.clone(),
                                batch_id: batch,
                            },
                            pending,
                        )
                        .await?;
                    }
                }
                Some(ParentRef::Predicate { id, predicate }) => {
                    let parent_uri = instance_uri("parent", &id)?;
                    let link = Link {
                        source: link_target(&parent_uri),
                        predicate: Some(predicate),
                        target: created.base_uri.clone(),
                    };
                    perspective
                        .add_link(link, LinkStatus::Shared, batch, agent)
                        .await
                        .map_err(|error| InstanceError::Failed {
                            class_name: created.class_name.clone(),
                            step: WriteStep::AddToParent { parent: id },
                            error,
                        })?;
                }
                Some(ParentRef::Contained { .. }) | None => {}
            }
            Ok(Mutated {
                details: WriteDetails {
                    properties: created.properties_set,
                    collections: created.collections_set,
                    parent: created.parent,
                    ..Default::default()
                },
                ..Mutated::instance(created.class_name, created.base_uri)
            })
        }
        MutateOp::Update {
            class,
            id,
            set,
            add,
            remove,
        } => {
            if set.is_empty()
                && add.values().all(Vec::is_empty)
                && remove.values().all(Vec::is_empty)
            {
                return Err(InstanceError::EmptyProperties);
            }
            let (mut class_name, _) = resolve_class(perspective, &class).await?;
            let mut base_uri = instance_uri("base_uri", &id)?;
            let mut removals = Vec::new();
            let mut additions = Vec::new();
            for (groups, targets) in [(&remove, &mut removals), (&add, &mut additions)] {
                for (collection, items) in groups {
                    for (target, own) in
                        collection_targets(perspective, &class, &id, collection, pending)?
                    {
                        targets.push((target, own, items.clone()));
                    }
                }
            }
            let remove_interactions = super::language_interactions::prepare_collections(
                perspective,
                &removals,
                &base_uri,
                true,
                pending,
            )
            .await?;
            let add_interactions = super::language_interactions::prepare_collections(
                perspective,
                &additions,
                &base_uri,
                false,
                pending,
            )
            .await?;
            let mut details = WriteDetails::default();
            if !set.is_empty() {
                let updated = update_with(
                    perspective,
                    agent,
                    InstanceUpdate {
                        class_name: class.clone(),
                        base_uri: id.clone(),
                        properties: set.clone(),
                        batch_id: batch.clone(),
                    },
                    pending,
                )
                .await?;
                class_name = updated.class_name;
                base_uri = updated.base_uri;
                details.properties = updated.updated_properties;
            }
            let mut emptied = Vec::new();
            let interacted = remove_interactions
                .run(perspective, agent, batch.as_deref())
                .await?;
            for (target_class, own, items) in removals {
                if !items.is_empty() {
                    let interaction_remove =
                        interacted.contains(&(target_class.clone(), own.clone()));
                    emptied.push((
                        target_class.clone(),
                        own.clone(),
                        items.clone(),
                        interaction_remove,
                    ));
                }
                if interacted.contains(&(target_class.clone(), own.clone())) {
                    continue;
                }
                for item in &items {
                    let removed = remove_from_collection_with(
                        perspective,
                        agent,
                        InstanceRemoveFromCollection {
                            class_name: target_class.clone(),
                            base_uri: id.clone(),
                            collection: own.clone(),
                            item_uri: item.clone(),
                            batch_id: batch.clone(),
                        },
                        pending,
                    )
                    .await?;
                    if target_class == class {
                        class_name = removed.class_name;
                    }
                    details.links_removed += removed.links_removed;
                    base_uri = removed.base_uri;
                }
            }
            let interacted = add_interactions
                .run(perspective, agent, batch.as_deref())
                .await?;
            for (target_class, own, items) in additions.clone() {
                if interacted.contains(&(target_class.clone(), own.clone())) {
                    continue;
                }
                for item in &items {
                    let added = add_to_collection_with(
                        perspective,
                        agent,
                        InstanceAddToCollection {
                            class_name: target_class.clone(),
                            base_uri: id.clone(),
                            collection: own.clone(),
                            item_uri: item.clone(),
                            batch_id: batch.clone(),
                        },
                        pending,
                    )
                    .await?;
                    if target_class == class {
                        class_name = added.class_name;
                    }
                    details.links_added += added.links_added;
                    // One flag for the whole `add` map: any item already a member
                    // makes it true, as `links_added` counts them all.
                    details.already_member |= added.already_member;
                    base_uri = added.base_uri;
                }
            }
            // After the additions: replacing the last member in one update is not emptying.
            for (target_class, own, removed, interaction_remove) in emptied {
                let interaction_members =
                    interaction_remove || interacted.contains(&(target_class.clone(), own.clone()));
                let added: Vec<String> = additions
                    .iter()
                    .filter(|(target, name, _)| {
                        target == &target_class && name.eq_ignore_ascii_case(&own)
                    })
                    .flat_map(|(_, _, items)| items.clone())
                    .collect();
                let set_members = set.iter().find_map(|(name, value)| {
                    collection_targets(perspective, &class, &id, name, pending)
                        .ok()
                        .filter(|targets| {
                            targets.iter().any(|(target, property)| {
                                target == &target_class && property.eq_ignore_ascii_case(&own)
                            })
                        })
                        .map(|_| value)
                });
                let interaction_set = if set_members.is_some() {
                    perspective
                        .has_interaction_command(&target_class, &own, "ad4m://setter")
                        .await
                        .map_err(|error| InstanceError::Failed {
                            class_name: target_class.clone(),
                            step: WriteStep::UpdateSubject,
                            error,
                        })?
                } else {
                    false
                };
                require_members_left(
                    perspective,
                    &target_class,
                    &own,
                    &id,
                    batch.as_deref(),
                    pending,
                    (interaction_members || interaction_set).then_some((
                        removed.as_slice(),
                        added.as_slice(),
                        set_members,
                    )),
                )
                .await?;
            }
            Ok(Mutated {
                details,
                ..Mutated::instance(class_name, base_uri)
            })
        }
        MutateOp::Delete { class, id } => {
            let removed = remove_with(
                perspective,
                agent,
                InstanceRemove {
                    class_name: class,
                    base_uri: id,
                    batch_id: batch,
                },
                pending,
            )
            .await?;
            Ok(Mutated {
                deleted: true,
                details: WriteDetails {
                    links_removed: removed.links_removed,
                    ..Default::default()
                },
                ..Mutated::instance(removed.class_name, removed.base_uri)
            })
        }
        MutateOp::AddLink { link, status } => perspective
            .add_link(link.into(), status.unwrap_or_default(), batch, agent)
            .await
            .map(Mutated::link)
            .map_err(link_error),
        MutateOp::AddLinkExpression { link, status } => perspective
            .add_link_expression(link, status.unwrap_or_default(), batch)
            .await
            .map(Mutated::link)
            .map_err(link_error),
        MutateOp::RemoveLink { link } => perspective
            .remove_link(LinkExpression::from_input_without_proof(link), batch)
            .await
            .map(Mutated::link)
            .map_err(link_error),
        MutateOp::UpdateLink { old_link, new_link } => perspective
            .update_link(
                LinkExpression::from_input_without_proof(old_link),
                Link::from(new_link),
                batch,
                agent,
            )
            .await
            .map(Mutated::link)
            .map_err(link_error),
    }
}
