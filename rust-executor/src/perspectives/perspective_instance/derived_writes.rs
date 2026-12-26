//! The writes of a subject class, derived from its shape. A shape holds no write programs:
//! what a create, set, add, remove and delete do to the links follows from what the shape
//! declares about each property (`sh:path`, `sh:hasValue`, `sh:defaultValue`, whether it is a
//! collection, `ad4m://writable`, `ad4m://local`).
//!
//! A language may write a mounted class itself. Its shape declares that as an `interact`
//! action (`call` is the older name): the executor invokes the language and derives no link
//! write for what the action covers.

use anyhow::anyhow;
use anyhow::Error as AnyError;
use serde_json::{Map, Value};

use super::abstract_classes::Op;
use super::{Action, Command, PerspectiveInstance};
use crate::perspectives::model_query::shape::find_class;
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
    /// Parse a stored action list (`literal:string:` JSON).
    fn parse_actions_from_literal(target: &str) -> Result<Vec<Command>, AnyError> {
        let json_str = if let Some(rest) = target.strip_prefix("literal://string:") {
            rest
        } else if let Some(rest) = target.strip_prefix("literal:string:") {
            rest
        } else {
            return Err(anyhow!("Invalid literal format: {}", target));
        };
        let decoded = urlencoding::decode(json_str)
            .map(|s| s.to_string())
            .unwrap_or_else(|_| json_str.to_string());
        serde_json::from_str(&decoded)
            .map_err(|e| anyhow!("Failed to parse actions JSON: {} - input: {}", e, decoded))
    }

    /// The actions the shape of `class_name` declares under `predicate`
    /// (`ad4m://constructor`, `ad4m://destructor`): language interactions only, since the
    /// executor derives every link write.
    pub(super) async fn get_shape_actions_from_shacl(
        &self,
        class_name: &str,
        predicate: &str,
    ) -> Result<Option<Vec<Command>>, AnyError> {
        let Some(class) = find_class(&self.sparql_store, class_name)? else {
            return Ok(None);
        };
        self.first_target(&class.shape_uri, predicate)?
            .map(|target| Self::parse_actions_from_literal(&target))
            .transpose()
    }

    /// The actions `property` of `class_name` declares under `predicate`
    /// (`ad4m://setter`, `ad4m://adder`, `ad4m://remover`).
    pub(super) async fn get_property_actions_from_shacl(
        &self,
        class_name: &str,
        property: &str,
        predicate: &str,
    ) -> Result<Option<Vec<Command>>, AnyError> {
        let Some(node) = self.property_node(class_name, property)? else {
            return Ok(None);
        };
        self.first_target(&node, predicate)?
            .map(|target| Self::parse_actions_from_literal(&target))
            .transpose()
    }

    /// The actions the constructor of `class_name` declares: none unless the class is created
    /// by a language interaction.
    pub(super) async fn get_constructor_actions(
        &self,
        class_name: &str,
    ) -> Result<Vec<Command>, AnyError> {
        Ok(self
            .get_shape_actions_from_shacl(class_name, "ad4m://constructor")
            .await?
            .unwrap_or_default())
    }

    /// The actions `property` declares for `op`: the language interactions that write it.
    pub(super) async fn declared_actions(
        &self,
        class: &str,
        property: &str,
        op: Op,
    ) -> Result<Option<Vec<Command>>, AnyError> {
        let predicate = match op {
            Op::Set => "ad4m://setter",
            Op::Add => "ad4m://adder",
            Op::Remove => "ad4m://remover",
        };
        self.get_property_actions_from_shacl(class, property, predicate)
            .await
    }

    /// The actions that set `property`, as declared.
    pub(crate) async fn get_property_setter_actions(
        &self,
        class_name: &str,
        property: &str,
    ) -> Result<Option<Vec<Command>>, AnyError> {
        self.declared_actions(class_name, property, Op::Set).await
    }
}
