//! Validated collection call actions shared by mutate and the single writes.
use super::{
    class_properties, coerce_scalar, require_instance, resolve_writable_class,
    validate::resolve_collection, InstanceError, Pending, WriteStep,
};
use crate::agent::AgentContext;
use crate::perspectives::perspective_instance::PerspectiveInstance;
use serde_json::Value;
use std::collections::HashSet;

/// Validate every call-backed collection first, then group and run its language
/// calls. The returned keys are handled; the remaining collections use links.
pub(super) async fn collection_calls(
    perspective: &PerspectiveInstance,
    agent: &AgentContext,
    targets: &[(String, String, Vec<String>)],
    id: &str,
    remove: bool,
    batch: Option<&str>,
    pending: &Pending,
) -> Result<HashSet<(String, String)>, InstanceError> {
    let action = if remove {
        "ad4m://remover"
    } else {
        "ad4m://adder"
    };
    let mut handled = HashSet::new();
    let mut calls = Vec::new();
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
        if !perspective
            .has_call_action(&shape.target_class, collection, action)
            .await
            .map_err(failed)?
        {
            continue;
        }
        let infos = class_properties(&shape);
        let invalid = |e| InstanceError::Validation {
            class_name: class_name.clone(),
            errors: vec![e],
        };
        let mut values = Vec::with_capacity(items.len());
        for item in items {
            let info = resolve_collection(&class_name, &infos, collection, item, remove)
                .map_err(invalid)?;
            let value = Value::String(item.clone());
            values.push(if remove {
                value
            } else {
                coerce_scalar(info, &value).map_err(invalid)?
            });
        }
        stored =
            require_instance(perspective, &class_name, &shape.target_class, id, pending).await?;
        handled.insert((class.clone(), collection.clone()));
        calls.push((class_name, collection.clone(), values));
    }
    if !calls.is_empty() {
        super::write::check_batch(perspective, batch).await?;
        perspective
            .run_collection_calls(calls, action, &stored, batch, agent)
            .await
            .map_err(|error| InstanceError::Failed {
                class_name: targets[0].0.clone(),
                step: WriteStep::UpdateSubject,
                error,
            })?;
    }
    Ok(handled)
}
