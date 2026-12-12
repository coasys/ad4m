//! The writes of a subject class, derived from its shape. A shape holds no write programs:
//! what a create, set, add, remove and delete do to the links follows from what the shape
//! declares about each property (`sh:path`, `sh:hasValue`, `sh:defaultValue`, whether it is a
//! collection, `ad4m://writable`, `ad4m://local`).
//!
//! A language may write a mounted class itself. Its shape declares that as a `call` action,
//! and the executor derives no link write for what a `call` covers.

use anyhow::anyhow;
use anyhow::Error as AnyError;
use serde_json::{Map, Value};

use super::abstract_classes::Op;
use super::{Action, Command, PerspectiveInstance};
use crate::perspectives::model_query::shape::{declares_call, find_class};
use crate::perspectives::model_query::types::{ModelShape, ShapeProperty};

/// `action` on `property`'s predicate of the instance, with the property's link status.
fn command(property: &ShapeProperty, action: Action, target: &str) -> Command {
    Command {
        source: Some("this".to_string()),
        predicate: Some(property.predicate.clone()),
        target: Some(target.to_string()),
        local: property.local.then_some(true),
        action,
    }
}

/// The command that does `op` to the property `name`: replace the value of a single-valued
/// property, or set, add or remove members of a collection. `None` when the shape has no such
/// writable property, or `op` does not apply to it.
pub(super) fn write_command(shape: &ModelShape, name: &str, op: Op) -> Option<Command> {
    let property = shape
        .properties
        .iter()
        .find(|p| p.name == name && p.writable)?;
    let action = match (op, property.is_collection) {
        (Op::Set, false) => Action::SetSingleTarget,
        (Op::Set, true) => Action::CollectionSetter,
        (Op::Add, true) => Action::AddLink,
        (Op::Remove, true) => Action::RemoveLink,
        (Op::Add | Op::Remove, false) => return None,
    };
    Some(command(property, action, "value"))
}

/// The links a new instance gets without being named: each flag, and the default of each
/// property the create gives no value in `given`.
pub(super) fn constructor_commands(shape: &ModelShape, given: &Map<String, Value>) -> Vec<Command> {
    shape
        .properties
        .iter()
        .filter(|p| !(p.writable && given.contains_key(&p.name)))
        .filter_map(|p| {
            let value = p.initial_value.as_deref()?;
            Some(command(p, Action::AddLink, value))
        })
        .collect()
}

/// Removes the links of every declared predicate. A reverse property is stored on the other
/// node: its predicate here may be another class's outgoing link, and the incoming cascade
/// removes the links that point at this node.
pub(super) fn destructor_commands(shape: &ModelShape) -> Vec<Command> {
    shape
        .properties
        .iter()
        .filter(|p| p.direction.as_deref() != Some("reverse"))
        .map(|p| command(p, Action::RemoveLink, "*"))
        .collect()
}

impl PerspectiveInstance {
    /// Refuse a create (`ad4m://constructor`) or a delete (`ad4m://destructor`) the class's
    /// language makes itself.
    pub(super) fn refuse_language_write(
        &self,
        class_name: &str,
        predicate: &str,
    ) -> Result<(), AnyError> {
        let Some(class) = find_class(&self.sparql_store, class_name)? else {
            return Ok(());
        };
        if self
            .first_target(&class.shape_uri, predicate)?
            .is_some_and(|actions| declares_call(&actions))
        {
            return Err(anyhow!(
                "Class `{class_name}` is written by its language (`{predicate}` declares a call)"
            ));
        }
        Ok(())
    }
}
