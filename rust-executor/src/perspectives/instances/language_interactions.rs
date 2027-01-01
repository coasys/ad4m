//! Validated collection language interactions shared by mutate and the single writes.
use super::{
    class_properties, coerce_scalar, require_instance, resolve_writable_class,
    validate::resolve_collection, InstanceError, Pending, WriteStep,
};
use crate::agent::AgentContext;
use crate::perspectives::perspective_instance::PerspectiveInstance;
use serde_json::Value;
use std::collections::HashSet;

/// Validate every interaction-backed collection first, then group and run its
/// language interactions. The returned keys are handled; the remaining
/// collections use links.
pub(super) async fn collection_language_interactions(
    perspective: &PerspectiveInstance,
    agent: &AgentContext,
    targets: &[(String, String, Vec<String>)],
    id: &str,
    remove: bool,
    batch: Option<&str>,
    pending: &Pending,
) -> Result<HashSet<(String, String)>, InstanceError> {
    prepare_collections(perspective, targets, id, remove, pending)
        .await?
        .run(perspective, agent, batch)
        .await
}

pub(super) struct PreparedCollections {
    handled: HashSet<(String, String)>,
    interactions: Vec<(String, String, Vec<Value>)>,
    stored: String,
    action: &'static str,
    class_name: String,
}

impl PreparedCollections {
    /// The refusal `run` applies at dispatch, run early: before the op
    /// resolves link values, so an unheld call does not leave behind
    /// expressions a custom `resolve_language` created (they cannot be
    /// rolled back). `run` groups and authorises again.
    pub(super) async fn authorise(
        &self,
        perspective: &PerspectiveInstance,
        batch: Option<&str>,
    ) -> Result<(), InstanceError> {
        perspective
            .authorise_collection_language_interactions(
                self.interactions.clone(),
                self.action,
                &self.stored,
                batch,
            )
            .await
            .map_err(|error| InstanceError::Failed {
                class_name: self.class_name.clone(),
                step: WriteStep::UpdateSubject,
                error,
            })
    }

    pub(super) async fn run(
        self,
        perspective: &PerspectiveInstance,
        agent: &AgentContext,
        batch: Option<&str>,
    ) -> Result<HashSet<(String, String)>, InstanceError> {
        if !self.interactions.is_empty() {
            super::write::check_batch(perspective, batch).await?;
            #[cfg(test)]
            {
                let hook = perspective.read_gap_hook.lock().unwrap().take();
                if let Some(hook) = hook {
                    hook().await;
                }
            }
            perspective
                .run_collection_language_interactions(
                    self.interactions,
                    self.action,
                    &self.stored,
                    batch,
                    agent,
                )
                .await
                .map_err(|error| InstanceError::Failed {
                    class_name: self.class_name,
                    step: WriteStep::UpdateSubject,
                    error,
                })?;
        }
        Ok(self.handled)
    }
}

/// Resolve all targets, values and action lists without interacting with a language.
pub(super) async fn prepare_collections(
    perspective: &PerspectiveInstance,
    targets: &[(String, String, Vec<String>)],
    id: &str,
    remove: bool,
    pending: &Pending,
) -> Result<PreparedCollections, InstanceError> {
    let action = if remove {
        "ad4m://remover"
    } else {
        "ad4m://adder"
    };
    let mut handled = HashSet::new();
    let mut interactions = Vec::new();
    let mut stored = id.to_string();
    for (class, collection, items) in targets {
        let failed = |error| InstanceError::Failed {
            class_name: class.clone(),
            step: WriteStep::ResolveCollection {
                collection: collection.clone(),
            },
            error,
        };
        let (class_name, shape) = resolve_writable_class(perspective, class).await?;
        let infos = class_properties(&shape);
        let invalid = |e| InstanceError::Validation {
            class_name: class_name.clone(),
            errors: vec![e],
        };
        // Empty member lists still have to name a writable collection.
        let info =
            resolve_collection(&class_name, &infos, collection, "", remove).map_err(invalid)?;
        let property = info.name();
        perspective
            .validate_property_actions(&class_name, property, action, id)
            .await
            .map_err(failed)?;
        let has_language_interaction = perspective
            .has_interaction_command(&shape.target_class, property, action)
            .await
            .map_err(failed)?;
        let mut values = Vec::with_capacity(items.len());
        for item in items {
            let value = Value::String(item.clone());
            values.push(if remove && !has_language_interaction {
                value
            } else {
                coerce_scalar(info, &value).map_err(invalid)?
            });
        }
        stored =
            require_instance(perspective, &class_name, &shape.target_class, id, pending).await?;
        if !has_language_interaction {
            continue;
        }
        handled.insert((class.clone(), collection.clone()));
        interactions.push((class_name, property.to_string(), values));
    }
    Ok(PreparedCollections {
        handled,
        interactions,
        stored,
        action,
        class_name: targets.first().map(|t| t.0.clone()).unwrap_or_default(),
    })
}
