//! Dynamic SHACL-based tool generation
//!
//! Generates MCP tools dynamically from Subject Class (SHACL SDNA) definitions.
//! This enables AI agents to work with any data model defined in a perspective,
//! not just hardcoded tool sets.

use super::side_effects::generated_verb_writes;
use super::Ad4mMcpHandler;
use crate::mcp::shacl::{self, ShaclProperty};
use crate::perspectives::all_perspectives;
use crate::types::Link;
use crate::types::{LinkQuery, LinkStatus};
use rmcp::model::{CallToolResult, Content, Tool};
use rmcp::ErrorData;
use serde_json::json;
use std::sync::Arc;

impl Ad4mMcpHandler {
    /// Generate dynamic MCP tools from the SHACL subject classes of every perspective the
    /// caller may read, or of the context's `perspective_scope` only when it is set.
    pub(crate) async fn generate_dynamic_tools(&self) -> Vec<Tool> {
        let uuids = match &self.context.perspective_scope {
            Some(uuid) => vec![uuid.clone()],
            None => {
                let mut uuids = Vec::new();
                for p in all_perspectives() {
                    uuids.push(p.persisted.load().uuid.clone());
                }
                uuids
            }
        };
        let mut tools = Vec::new();
        let mut seen_writes = std::collections::HashSet::new();
        let mut seen_classes = std::collections::HashSet::new();

        for uuid in uuids {
            if !self.may_read_perspective(&uuid).await {
                continue;
            }

            let perspective = match self.get_readable_perspective(&uuid).await {
                Ok(p) => p,
                Err(_) => continue,
            };

            let classes = shacl::load_classes(&perspective).await;

            // A name two classes share is no key: `class_keys` names those
            // classes by their target class IRI, and an IRI cannot name a
            // tool — the instance_* tools take one. A `task_*` tool generated
            // for the shared name could only ever dispatch to one of them.
            let class_keys: std::collections::HashSet<String> = perspective
                .class_keys()
                .unwrap_or_default()
                .into_iter()
                .collect();

            // Writes dispatch against the base, never the scoped view.
            let mut writes = std::collections::HashMap::new();
            if let Ok((base, _)) = self
                .admitted_perspective(&uuid, super::perspective_query_capability)
                .await
            {
                let keys = base.class_keys().unwrap_or_default();
                for class in shacl::load_classes(&base).await {
                    if keys.contains(&class.name)
                        && !base.is_abstract_class(&class.name).unwrap_or(true)
                    {
                        writes.insert(class.name.clone(), class);
                    }
                }
            }

            for class in &classes {
                if !class_keys.contains(&class.name) {
                    continue;
                }
                if seen_classes.insert(class.name_lower.clone()) {
                    tools.extend(Self::class_tools(class, false));
                }
                if let Some(base) = writes.get(&class.name) {
                    if base.shape_uri == class.shape_uri
                        && !perspective.is_abstract_class(&class.name).unwrap_or(true)
                        && seen_writes.insert(class.name_lower.clone())
                    {
                        tools.extend(Self::class_tools(base, true).into_iter().filter(|tool| {
                            tool.name
                                .strip_prefix(&format!("{}_", base.name_lower))
                                .and_then(|rest| rest.split('_').next())
                                .and_then(generated_verb_writes)
                                == Some(true)
                        }));
                    }
                }
            }
        }

        tools
    }

    /// The dynamic tools of `class`. An abstract class (#1435) is not `writable`: it gets
    /// only its reads (see `handle_dynamic_tool`).
    pub(crate) fn class_tools(class: &shacl::ShaclClass, writable: bool) -> Vec<Tool> {
        let mut tools = Vec::new();
        if writable {
            tools.push(Self::make_create_tool(&class.name, &class.properties));
        }
        tools.push(Self::make_query_tool(&class.name));
        tools.push(Self::make_list_tool(&class.name));
        tools.push(Self::make_get_tool(&class.name));
        if writable {
            tools.push(Self::make_delete_tool(&class.name));
        }
        for prop in &class.properties {
            if prop.is_collection {
                tools.push(Self::make_collection_get_tool(&class.name, &prop.name));
                if writable {
                    tools.push(Self::make_collection_add_tool(&class.name, &prop.name));
                    tools.push(Self::make_collection_remove_tool(&class.name, &prop.name));
                }
            } else if writable {
                tools.push(Self::make_set_property_tool(&class.name, &prop.name));
            }
        }
        tools
    }

    /// The names of the dynamic tools of `classes` that are theirs alone: a generated name
    /// that a static tool also has (a class named `Instance` generates `instance_query`)
    /// dispatches to the static tool, so it is left out.
    pub(crate) fn class_tool_names(
        classes: &[shacl::ShaclClass],
    ) -> std::collections::HashSet<String> {
        let statics: std::collections::HashSet<String> =
            Self::static_tool_names().into_iter().collect();
        classes
            .iter()
            .flat_map(|class| Self::class_tools(class, true))
            .map(|t| t.name.to_string())
            .filter(|name| !statics.contains(name))
            .collect()
    }

    /// Extract property information from a SHACL shape
    fn make_tool_schema(
        properties: Vec<(&str, &str)>,
        required: Vec<&str>,
    ) -> Arc<serde_json::Map<String, serde_json::Value>> {
        let mut props = serde_json::Map::new();
        for (name, desc) in properties {
            props.insert(
                name.to_string(),
                json!({ "type": "string", "description": desc }),
            );
        }
        let mut schema = serde_json::Map::new();
        schema.insert("type".to_string(), json!("object"));
        schema.insert("properties".to_string(), serde_json::Value::Object(props));
        schema.insert("required".to_string(), json!(required));
        Arc::new(schema)
    }

    fn make_create_tool(class_name: &str, properties: &[ShaclProperty]) -> Tool {
        let name_lower = class_name.to_lowercase();
        let mut prop_entries: Vec<(String, String)> = vec![
            ("perspective_id".to_string(), "Perspective UUID".to_string()),
            (
                "expression_address".to_string(),
                format!("Optional unique address for the new {} instance. If not provided, a random address is generated.", class_name),
            ),
            (
                "parent".to_string(),
                "Optional parent expression address to add this instance as a child of (e.g., channel ID). If not provided, use add_child separately.".to_string(),
            ),
        ];
        for p in properties {
            if !p.is_collection {
                let required_marker = if p.is_required() { " (required)" } else { "" };
                prop_entries.push((
                    p.name.clone(),
                    format!("{}{} ({})", p.name, required_marker, p.type_description()),
                ));
            }
        }
        let props: Vec<(&str, &str)> = prop_entries
            .iter()
            .map(|(k, v)| (k.as_str(), v.as_str()))
            .collect();
        let prop_descs: Vec<String> = properties
            .iter()
            .filter(|p| !p.is_collection)
            .map(|p| {
                if p.is_required() {
                    format!("{}* ({})", p.name, p.type_description())
                } else {
                    format!("{} ({})", p.name, p.type_description())
                }
            })
            .collect();

        Tool::new(
            format!("{}_create", name_lower),
            format!(
                "Create a new {} instance. Properties: {} (* = required). Optionally add as child of a parent by providing the parent parameter. Leave expression_address empty to auto-generate a random address.",
                class_name,
                prop_descs.join(", ")
            ),
            Self::make_tool_schema(props, vec!["perspective_id"]),
        )
    }

    fn make_query_tool(class_name: &str) -> Tool {
        let name_lower = class_name.to_lowercase();
        Tool::new(
            format!("{}_query", name_lower),
            format!(
                "Query all {} instances in a perspective. Returns expression addresses.",
                class_name
            ),
            Self::make_tool_schema(
                vec![("perspective_id", "Perspective UUID")],
                vec!["perspective_id"],
            ),
        )
    }

    fn make_list_tool(class_name: &str) -> Tool {
        let name_lower = class_name.to_lowercase();
        Tool::new(
            format!("{}_list", name_lower),
            format!(
                "List all {} instances that are children of a given parent (e.g., all messages in a channel). Returns expression addresses sorted by timestamp. Use this instead of query when you want items in a specific channel/parent.",
                class_name
            ),
            Self::make_tool_schema(
                vec![
                    ("perspective_id", "Perspective UUID"),
                    ("parent", "Parent expression address (e.g., channel ID) to list children from"),
                ],
                vec!["perspective_id", "parent"],
            ),
        )
    }

    fn make_get_tool(class_name: &str) -> Tool {
        let name_lower = class_name.to_lowercase();
        Tool::new(
            format!("{}_get", name_lower),
            format!(
                "Get all properties and values of a {} instance. Returns a JSON object with property names as keys. Scalar properties return single values; collections return arrays.",
                class_name
            ),
            Self::make_tool_schema(
                vec![
                    ("perspective_id", "Perspective UUID"),
                    ("expression_address", "Expression address of the instance"),
                ],
                vec!["perspective_id", "expression_address"],
            ),
        )
    }

    fn make_set_property_tool(class_name: &str, property_name: &str) -> Tool {
        let name_lower = class_name.to_lowercase();
        let prop_lower = property_name.to_lowercase();
        let value_desc = format!("New value for {}", property_name);
        Tool::new(
            format!("{}_set_{}", name_lower, prop_lower),
            format!(
                "Set the '{}' property on a {} instance.",
                property_name, class_name
            ),
            Self::make_tool_schema(
                vec![
                    ("perspective_id", "Perspective UUID"),
                    ("expression_address", "Expression address of the instance"),
                    ("value", &value_desc),
                ],
                vec!["perspective_id", "expression_address", "value"],
            ),
        )
    }

    fn make_collection_get_tool(class_name: &str, collection_name: &str) -> Tool {
        let name_lower = class_name.to_lowercase();
        let coll_lower = collection_name.to_lowercase();
        Tool::new(
            format!("{}_get_{}", name_lower, coll_lower),
            format!(
                "Get all items in the '{}' collection of a {} instance.",
                collection_name, class_name
            ),
            Self::make_tool_schema(
                vec![
                    ("perspective_id", "Perspective UUID"),
                    ("expression_address", "Expression address of the instance"),
                ],
                vec!["perspective_id", "expression_address"],
            ),
        )
    }

    fn make_collection_add_tool(class_name: &str, collection_name: &str) -> Tool {
        let name_lower = class_name.to_lowercase();
        let coll_lower = collection_name.to_lowercase();
        Tool::new(
            format!("{}_add_{}", name_lower, coll_lower),
            format!(
                "Add an item to the '{}' collection of a {} instance.",
                collection_name, class_name
            ),
            Self::make_tool_schema(
                vec![
                    ("perspective_id", "Perspective UUID"),
                    ("expression_address", "Expression address of the instance"),
                    ("value", "Value to add to the collection"),
                ],
                vec!["perspective_id", "expression_address", "value"],
            ),
        )
    }

    fn make_collection_remove_tool(class_name: &str, collection_name: &str) -> Tool {
        let name_lower = class_name.to_lowercase();
        let coll_lower = collection_name.to_lowercase();
        Tool::new(
            format!("{}_remove_{}", name_lower, coll_lower),
            format!(
                "Remove an item from the '{}' collection of a {} instance.",
                collection_name, class_name
            ),
            Self::make_tool_schema(
                vec![
                    ("perspective_id", "Perspective UUID"),
                    ("expression_address", "Expression address of the instance"),
                    ("value", "Value to remove from the collection"),
                ],
                vec!["perspective_id", "expression_address", "value"],
            ),
        )
    }

    fn make_delete_tool(class_name: &str) -> Tool {
        let name_lower = class_name.to_lowercase();
        Tool::new(
            format!("{}_delete", name_lower),
            format!(
                "Delete a {} instance and all its associated links.",
                class_name
            ),
            Self::make_tool_schema(
                vec![
                    ("perspective_id", "Perspective UUID"),
                    (
                        "expression_address",
                        "Expression address of the instance to delete",
                    ),
                ],
                vec!["perspective_id", "expression_address"],
            ),
        )
    }

    /// Handle a dynamic SHACL tool call
    pub(crate) async fn handle_dynamic_tool(
        &self,
        tool_name: &str,
        arguments: Option<serde_json::Map<String, serde_json::Value>>,
    ) -> Result<CallToolResult, ErrorData> {
        let args = arguments.unwrap_or_default();

        // Parse tool name: {class_name}_{operation} or {class_name}_{operation}_{property}
        let (class_name_lower, rest) = match tool_name.split_once('_') {
            Some((cls, rest)) => (cls, rest),
            None => {
                return Ok(CallToolResult::error(vec![Content::text(format!(
                    "Unknown tool: {}",
                    tool_name
                ))]));
            }
        };

        // rest could be "create", "query", "list", "get", "update", "delete",
        // "set_propname", "add_propname", "remove_propname", "get_propname".
        let (operation, property_name) = if let Some((op, prop)) = rest.split_once('_') {
            (op, Some(prop.to_string()))
        } else {
            (rest, None)
        };

        // The same lists the classifier uses, so a write verb cannot be a
        // read on one side and a write on the other.
        let Some(writes) = generated_verb_writes(operation) else {
            return Ok(CallToolResult::error(vec![Content::text(format!(
                "Unknown tool: {}",
                tool_name
            ))]));
        };

        let perspective_id = match args.get("perspective_id").and_then(|v| v.as_str()) {
            Some(id) => id.to_string(),
            None => {
                return Ok(CallToolResult::error(vec![Content::text(
                    "Missing required parameter: perspective_id",
                )]));
            }
        };

        // Find the class the tool name's class part resolves to (a tool name is
        // lowercased), through the same lookup the instance_* tools use: a name
        // two registered classes share is refused as ambiguous rather than
        // resolved to one of them. A write checks the write guard here already,
        // so a caller who may not write is refused as the write would refuse it.
        let class_name = {
            let perspective = if writes {
                self.get_writable_perspective(&perspective_id)
                    .await
                    .map(|(p, _)| p)
            } else {
                self.get_readable_perspective(&perspective_id).await
            };
            let perspective = match perspective {
                Ok(p) => p,
                Err(e) => return Ok(CallToolResult::error(vec![Content::text(e)])),
            };
            let (name, _shape) =
                match super::instances::resolve_class(&perspective, class_name_lower).await {
                    Ok(resolved) => resolved,
                    Err(e) => return Ok(CallToolResult::error(vec![Content::text(e)])),
                };
            // The generated tools of an abstract class (#1435) only read: the
            // write tools write links at one class's predicates.
            let refusal = match writes.then(|| perspective.is_abstract_class(&name)) {
                Some(Ok(true)) => Some(format!(
                    "'{name}' is an abstract class: its generated tools only read, and it \
                     cannot be created. instance_update and instance_remove write a record \
                     through it, to the record's own classes."
                )),
                Some(Err(e)) => Some(e.to_string()),
                _ => None,
            };
            if let Some(refusal) = refusal {
                return Ok(CallToolResult::error(vec![Content::text(format!(
                    "Error: {refusal}"
                ))]));
            }
            // A create is the one generated write that runs the class's
            // actions — every other generated write puts raw links — so only
            // it can invoke a language interaction.
            if operation == "create" {
                if let Err(e) = self
                    .admit_interaction_write(&perspective, &[(name.clone(), None)])
                    .await
                {
                    return Ok(CallToolResult::error(vec![Content::text(e)]));
                }
            }
            name
        };

        let result = match operation {
            "create" => {
                self.handle_dynamic_create(&perspective_id, &class_name, &args)
                    .await
            }
            "query" => {
                self.handle_dynamic_query(&perspective_id, &class_name)
                    .await
            }
            "list" => {
                self.handle_dynamic_list(&perspective_id, &class_name, &args)
                    .await
            }
            "get" => {
                if let Some(ref prop) = property_name {
                    // {class}_get_{collection} — get collection items
                    self.handle_dynamic_get_collection(&perspective_id, &class_name, prop, &args)
                        .await
                } else {
                    self.handle_dynamic_get(&perspective_id, &class_name, &args)
                        .await
                }
            }
            "set" => {
                // {class}_set_{property}
                let prop = property_name.as_deref().unwrap_or("");
                self.handle_dynamic_set_property(&perspective_id, &class_name, prop, &args)
                    .await
            }
            "add" => {
                // {class}_add_{collection}
                let prop = property_name.as_deref().unwrap_or("");
                self.handle_dynamic_add_collection(&perspective_id, &class_name, prop, &args)
                    .await
            }
            "remove" => {
                // {class}_remove_{collection}
                let prop = property_name.as_deref().unwrap_or("");
                self.handle_dynamic_remove_collection(&perspective_id, &class_name, prop, &args)
                    .await
            }
            "update" => {
                self.handle_dynamic_update(&perspective_id, &class_name, &args)
                    .await
            }
            "delete" => {
                self.handle_dynamic_delete(&perspective_id, &class_name, &args)
                    .await
            }
            _ => unreachable!(),
        };

        Ok(CallToolResult::success(vec![Content::text(result)]))
    }

    async fn handle_dynamic_create(
        &self,
        perspective_id: &str,
        class_name: &str,
        args: &serde_json::Map<String, serde_json::Value>,
    ) -> String {
        // expression_address is optional - generate random if not provided
        let expression_address = match args.get("expression_address").and_then(|v| v.as_str()) {
            Some(addr) if !addr.is_empty() => addr.to_string(),
            _ => super::instances::generate_instance_uri(),
        };

        // Check for optional parent parameter
        let parent: Option<String> = args
            .get("parent")
            .and_then(|v| v.as_str())
            .map(|s| s.to_string());

        // Build initial_values from non-system property args.
        // Values are parsed from their JSON-string representation to recover
        // native types (booleans, numbers) so that resolve_property_value can
        // hand them to the language controller with the correct JSON type.
        let initial_values: Option<serde_json::Value> = {
            let props: serde_json::Map<String, serde_json::Value> = args
                .iter()
                .filter(|(k, _)| {
                    k.as_str() != "perspective_id"
                        && k.as_str() != "expression_address"
                        && k.as_str() != "parent"
                })
                .map(|(k, v)| {
                    let parsed = match v.as_str() {
                        Some(s) => serde_json::from_str(s).unwrap_or_else(|_| json!(s)),
                        None => v.clone(),
                    };
                    (k.clone(), parsed)
                })
                .collect();
            if props.is_empty() {
                None
            } else {
                Some(serde_json::Value::Object(props))
            }
        };

        let (mut perspective, agent_context) =
            match self.get_writable_perspective(perspective_id).await {
                Ok(p) => p,
                Err(e) => return e,
            };

        let properties = match initial_values {
            Some(serde_json::Value::Object(values)) => Some(values),
            _ => None,
        };
        match crate::perspectives::instances::create(
            &mut perspective,
            &agent_context,
            crate::perspectives::instances::InstanceCreate {
                class_name: class_name.to_string(),
                properties,
                base_uri: Some(expression_address.clone()),
                parent: None,
                batch_id: None,
            },
        )
        .await
        {
            Ok(created) => {
                let expression_address = created.base_uri;
                // If parent is provided, add as child
                if let Some(parent_addr) = parent {
                    let parent_encoded = Self::wrap_bare_as_literal(&parent_addr);
                    let child_encoded = Self::wrap_bare_as_literal(&expression_address);

                    let link = Link {
                        source: parent_encoded,
                        predicate: Some("ad4m://has_child".to_string()),
                        target: child_encoded,
                    };

                    if let Err(e) = perspective
                        .add_link(link, LinkStatus::Shared, None, &agent_context)
                        .await
                    {
                        return serde_json::to_string_pretty(&json!({
                            "created": true,
                            "added_to_parent": false,
                            "parent_error": format!("Created subject but failed to add as child: {}", e),
                            "perspective_id": perspective_id,
                            "class_name": class_name,
                            "expression_address": expression_address,
                            "parent": parent_addr,
                        }))
                        .unwrap_or_else(|e| format!("Error: {}", e));
                    }

                    serde_json::to_string_pretty(&json!({
                        "created": true,
                        "added_to_parent": true,
                        "perspective_id": perspective_id,
                        "class_name": class_name,
                        "expression_address": expression_address,
                        "parent": parent_addr,
                    }))
                    .unwrap_or_else(|e| format!("Error: {}", e))
                } else {
                    serde_json::to_string_pretty(&json!({
                        "created": true,
                        "perspective_id": perspective_id,
                        "class_name": class_name,
                        "expression_address": expression_address
                    }))
                    .unwrap_or_else(|e| format!("Error: {}", e))
                }
            }
            Err(e) => format!("Error creating subject: {:#}", e.into_anyhow()),
        }
    }

    async fn handle_dynamic_query(&self, perspective_id: &str, class_name: &str) -> String {
        let perspective = match self.get_readable_perspective(perspective_id).await {
            Ok(p) => p,
            Err(e) => return e,
        };

        // Strategy 1: Find instances via SHACL constructor "type marker" link pattern.
        // The constructor's first addLink action typically defines the type marker
        // (e.g., flux://entry_type → flux://has_message for Message class).
        if let Some(shape_uri) = Self::class_shape_uri(&perspective, class_name) {
            // Get constructor actions
            let constructor_links = perspective
                .get_links(&LinkQuery {
                    source: Some(shape_uri.clone()),
                    predicate: Some("ad4m://constructor".to_string()),
                    ..Default::default()
                })
                .await
                .unwrap_or_default();

            if let Some(constructor_link) = constructor_links.first() {
                let actions_str = Self::resolve_literal_value(&constructor_link.data.target);
                if let Ok(actions) = serde_json::from_str::<Vec<serde_json::Value>>(&actions_str) {
                    // Find the type marker action (first addLink with source="this")
                    if let Some(type_action) = actions.iter().find(|a| {
                        a.get("action").and_then(|v| v.as_str()) == Some("addLink")
                            && a.get("source").and_then(|v| v.as_str()) == Some("this")
                    }) {
                        let predicate = type_action
                            .get("predicate")
                            .and_then(|v| v.as_str())
                            .unwrap_or("");
                        let target = type_action
                            .get("target")
                            .and_then(|v| v.as_str())
                            .unwrap_or("");

                        if !predicate.is_empty() && !target.is_empty() {
                            // Query for all links matching this type marker pattern
                            let instance_links = match perspective
                                .get_links(&LinkQuery {
                                    predicate: Some(predicate.to_string()),
                                    target: Some(target.to_string()),
                                    ..Default::default()
                                })
                                .await
                            {
                                Ok(links) => links,
                                Err(e) => return format!("Error: {}", e),
                            };

                            let instances: Vec<String> = instance_links
                                .iter()
                                .map(|l| l.data.source.clone())
                                .collect();
                            return serde_json::to_string_pretty(&instances)
                                .unwrap_or_else(|e| format!("Error: {}", e));
                        }
                    }
                }
            }
        }

        // Strategy 2: rdf://type matching on the resolved class's IRI (for
        // classes that use standard RDF typing). The class was resolved from
        // the shape registry already; its shape names the IRI instances type
        // against.
        let target_class = match perspective.get_shape(class_name) {
            Ok(shape) => shape.target_class.clone(),
            Err(_) => return format!("Subject class '{}' not found", class_name),
        };

        let instance_links = match perspective
            .get_links(&LinkQuery {
                predicate: Some("rdf://type".to_string()),
                target: Some(target_class),
                ..Default::default()
            })
            .await
        {
            Ok(links) => links,
            Err(e) => return format!("Error: {}", e),
        };

        let instances: Vec<String> = instance_links
            .iter()
            .map(|l| l.data.source.clone())
            .collect();
        serde_json::to_string_pretty(&instances).unwrap_or_else(|e| format!("Error: {}", e))
    }

    async fn handle_dynamic_list(
        &self,
        perspective_id: &str,
        class_name: &str,
        args: &serde_json::Map<String, serde_json::Value>,
    ) -> String {
        let parent = match Self::require_arg(args, "parent") {
            Ok(v) => v.to_string(),
            Err(e) => return e,
        };

        let perspective = match self.get_readable_perspective(perspective_id).await {
            Ok(p) => p,
            Err(e) => return e,
        };

        // First get all children of the parent via ad4m://has_child
        let parent_encoded = Self::wrap_bare_as_literal(&parent);
        let child_links = match perspective
            .get_links(&LinkQuery {
                source: Some(parent_encoded),
                predicate: Some("ad4m://has_child".to_string()),
                ..Default::default()
            })
            .await
        {
            Ok(links) => links,
            Err(e) => return format!("Error getting children: {}", e),
        };

        // Filter to only those children that are instances of the given class
        // We need to find the type marker for the class
        // Track which child addresses matched the SHACL type
        let mut matched_addrs: Vec<String> = Vec::new();

        if let Some(shape_uri) = Self::class_shape_uri(&perspective, class_name) {
            let constructor_links = perspective
                .get_links(&LinkQuery {
                    source: Some(shape_uri.clone()),
                    predicate: Some("ad4m://constructor".to_string()),
                    ..Default::default()
                })
                .await
                .unwrap_or_default();

            if let Some(constructor_link) = constructor_links.first() {
                let actions_str = Self::resolve_literal_value(&constructor_link.data.target);
                if let Ok(actions) = serde_json::from_str::<Vec<serde_json::Value>>(&actions_str) {
                    if let Some(type_action) = actions.iter().find(|a| {
                        a.get("action").and_then(|v| v.as_str()) == Some("addLink")
                            && a.get("source").and_then(|v| v.as_str()) == Some("this")
                    }) {
                        let predicate = type_action
                            .get("predicate")
                            .and_then(|v| v.as_str())
                            .unwrap_or("");
                        let target = type_action
                            .get("target")
                            .and_then(|v| v.as_str())
                            .unwrap_or("");

                        if !predicate.is_empty() && !target.is_empty() {
                            // For each child, check if it has a link with this type marker
                            for child_link in &child_links {
                                let child_addr = &child_link.data.target;
                                let type_links = perspective
                                    .get_links(&LinkQuery {
                                        source: Some(child_addr.clone()),
                                        predicate: Some(predicate.to_string()),
                                        target: Some(target.to_string()),
                                        ..Default::default()
                                    })
                                    .await
                                    .unwrap_or_default();

                                if !type_links.is_empty() {
                                    matched_addrs.push(child_addr.clone());
                                }
                            }
                        }
                    }
                }
            }
        }

        // Build rich instances from child_links, filtered by matched addresses
        // If no SHACL match, include all children (fallback)
        let use_all = matched_addrs.is_empty();
        let mut instances: Vec<serde_json::Value> = child_links
            .iter()
            .filter(|l| use_all || matched_addrs.contains(&l.data.target))
            .map(|l| {
                json!({
                    "address": l.data.target,
                    "timestamp": l.timestamp,
                    "author": l.author,
                })
            })
            .collect();

        // Sort by timestamp
        instances.sort_by(|a, b| {
            let ta = a.get("timestamp").and_then(|v| v.as_str()).unwrap_or("");
            let tb = b.get("timestamp").and_then(|v| v.as_str()).unwrap_or("");
            ta.cmp(tb)
        });

        serde_json::to_string_pretty(&json!({
            "parent": parent,
            "class_name": class_name,
            "instances": instances,
            "count": instances.len(),
        }))
        .unwrap_or_else(|e| format!("Error: {}", e))
    }

    async fn handle_dynamic_get(
        &self,
        perspective_id: &str,
        class_name: &str,
        args: &serde_json::Map<String, serde_json::Value>,
    ) -> String {
        let expression_address = match Self::require_arg(args, "expression_address") {
            Ok(v) => v.to_string(),
            Err(e) => return e,
        };

        let perspective = match self.get_readable_perspective(perspective_id).await {
            Ok(p) => p,
            Err(e) => return e,
        };

        let Some(shape_uri) = Self::class_shape_uri(&perspective, class_name) else {
            return format!("No SHACL shape found for class '{}'", class_name);
        };
        let prop_links = match perspective
            .get_links(&LinkQuery {
                source: Some(shape_uri.clone()),
                predicate: Some("sh://property".to_string()),
                ..Default::default()
            })
            .await
        {
            Ok(links) => links,
            Err(e) => return format!("Error: {}", e),
        };

        let mut data = serde_json::Map::new();
        for prop_link in &prop_links {
            let prop_uri = &prop_link.data.target;
            let prop_name = prop_uri
                .rsplit_once('.')
                .map(|(_, name)| name.to_string())
                .unwrap_or_else(|| prop_uri.clone());

            let path_links = match perspective
                .get_links(&LinkQuery {
                    source: Some(prop_uri.clone()),
                    predicate: Some("sh://path".to_string()),
                    ..Default::default()
                })
                .await
            {
                Ok(links) => links,
                Err(_) => continue,
            };

            if let Some(path_link) = path_links.first() {
                let predicate = &path_link.data.target;

                let is_collection = match perspective
                    .get_links(&LinkQuery {
                        source: Some(prop_uri.clone()),
                        predicate: Some("rdf://type".to_string()),
                        target: Some("ad4m://CollectionShape".to_string()),
                        ..Default::default()
                    })
                    .await
                {
                    Ok(links) => !links.is_empty(),
                    Err(_) => false,
                };

                // Check for a conformance getter (ad4m://getter)
                let getter = match perspective
                    .get_links(&LinkQuery {
                        source: Some(prop_uri.clone()),
                        predicate: Some("ad4m://getter".to_string()),
                        ..Default::default()
                    })
                    .await
                {
                    Ok(links) if !links.is_empty() => {
                        let raw = links[0].data.target.clone();
                        Some(
                            raw.strip_prefix("literal://string:")
                                .or_else(|| raw.strip_prefix("literal:string:"))
                                .unwrap_or(&raw)
                                .to_string(),
                        )
                    }
                    _ => None,
                };

                // If a getter exists, execute it as SPARQL
                if let Some(getter_query) = getter {
                    let sparql =
                        getter_query.replace("<Base>", &format!("<{}>", expression_address));
                    match perspective.sparql_query(sparql) {
                        Ok(result_json) => {
                            if let Ok(rows) = serde_json::from_str::<
                                Vec<serde_json::Map<String, serde_json::Value>>,
                            >(&result_json)
                            {
                                let values: Vec<String> = rows
                                    .iter()
                                    .filter_map(|r| {
                                        r.get("target")
                                            .and_then(|v| v.as_str())
                                            .map(|s| s.to_string())
                                    })
                                    .collect();
                                if is_collection {
                                    data.insert(
                                        prop_name,
                                        serde_json::Value::Array(
                                            values
                                                .into_iter()
                                                .map(serde_json::Value::String)
                                                .collect(),
                                        ),
                                    );
                                } else if let Some(val) = values.first() {
                                    data.insert(
                                        prop_name,
                                        serde_json::Value::String(Self::resolve_literal_value(val)),
                                    );
                                }
                            }
                        }
                        Err(e) => {
                            log::warn!("Failed to execute getter SPARQL for {}: {}", prop_name, e);
                        }
                    }
                } else if is_collection {
                    {
                        let value_links = match perspective
                            .get_links(&LinkQuery {
                                source: Some(expression_address.clone()),
                                predicate: Some(predicate.clone()),
                                ..Default::default()
                            })
                            .await
                        {
                            Ok(links) => links,
                            Err(_) => continue,
                        };
                        let items: Vec<String> =
                            value_links.iter().map(|l| l.data.target.clone()).collect();
                        data.insert(
                            prop_name,
                            serde_json::Value::Array(
                                items.into_iter().map(serde_json::Value::String).collect(),
                            ),
                        );
                    }
                } else {
                    let value_links = match perspective
                        .get_links(&LinkQuery {
                            source: Some(expression_address.clone()),
                            predicate: Some(predicate.clone()),
                            ..Default::default()
                        })
                        .await
                    {
                        Ok(links) => links,
                        Err(_) => continue,
                    };
                    if let Some(link) = value_links.first() {
                        let value = Self::resolve_literal_value(&link.data.target);
                        data.insert(prop_name, serde_json::Value::String(value));
                    }
                }
            }
        }

        serde_json::to_string_pretty(&serde_json::Value::Object(data))
            .unwrap_or_else(|e| format!("Error: {}", e))
    }

    async fn handle_dynamic_update(
        &self,
        perspective_id: &str,
        class_name: &str,
        args: &serde_json::Map<String, serde_json::Value>,
    ) -> String {
        let expression_address = match Self::require_arg(args, "expression_address") {
            Ok(v) => v.to_string(),
            Err(e) => return e,
        };

        let (mut perspective, agent_context) =
            match self.get_writable_perspective(perspective_id).await {
                Ok(p) => p,
                Err(e) => return e,
            };

        let mut updated = Vec::new();
        for (key, value) in args {
            if key == "perspective_id" || key == "expression_address" {
                continue;
            }
            let value_str = match value.as_str() {
                Some(s) => s.to_string(),
                None => value.to_string(),
            };

            let predicate = match self
                .resolve_property_predicate(&perspective, class_name, key)
                .await
            {
                Ok(pred) => pred,
                Err(e) => return format!("Error resolving property '{}': {}", key, e),
            };

            // Use batch to atomically remove old + add new for this property.
            // Without batching, the remove can propagate to other nodes before the add,
            // causing the property to appear as "uninitialized" temporarily.
            let batch_id = perspective.create_batch().await;

            // Remove old values
            if let Ok(links) = perspective
                .get_links(&LinkQuery {
                    source: Some(expression_address.clone()),
                    predicate: Some(predicate.clone()),
                    ..Default::default()
                })
                .await
            {
                for link in links {
                    if let Err(e) = perspective
                        .remove_link(link.into(), Some(batch_id.clone()))
                        .await
                    {
                        return format!(
                            "Error removing existing '{}' link (batch abandoned): {}",
                            key, e
                        );
                    }
                }
            }

            let target = Self::create_property_expression(
                &perspective,
                class_name,
                key,
                &value_str,
                &agent_context,
            )
            .await;

            let link = Link {
                source: expression_address.clone(),
                predicate: Some(predicate),
                target,
            };

            // Written directly, not through the property's setter action, so
            // `ad4m://local` has to be resolved from the shape here.
            let status =
                crate::mcp::shacl::resolve_property_link_status(&perspective, class_name, key)
                    .await;

            if let Err(e) = perspective
                .add_link(link, status, Some(batch_id.clone()), &agent_context)
                .await
            {
                return format!("Error adding '{}' link (batch abandoned): {}", key, e);
            }

            match perspective.commit_batch(batch_id, &agent_context).await {
                Ok(_) => updated.push(key.clone()),
                Err(e) => return format!("Error setting property '{}': {}", key, e),
            }
        }

        serde_json::to_string_pretty(&json!({
            "success": true,
            "updated_properties": updated,
        }))
        .unwrap_or_else(|e| format!("Error: {}", e))
    }

    async fn handle_dynamic_delete(
        &self,
        perspective_id: &str,
        _class_name: &str,
        args: &serde_json::Map<String, serde_json::Value>,
    ) -> String {
        let expression_address = match Self::require_arg(args, "expression_address") {
            Ok(v) => v.to_string(),
            Err(e) => return e,
        };

        let (mut perspective, _agent_ctx) =
            match self.get_writable_perspective(perspective_id).await {
                Ok(p) => p,
                Err(e) => return e,
            };

        let mut removed = 0;
        if let Ok(links) = perspective
            .get_links(&LinkQuery {
                source: Some(expression_address.clone()),
                ..Default::default()
            })
            .await
        {
            for link in links {
                if perspective.remove_link(link.into(), None).await.is_ok() {
                    removed += 1;
                }
            }
        }

        if let Ok(links) = perspective
            .get_links(&LinkQuery {
                target: Some(expression_address.clone()),
                ..Default::default()
            })
            .await
        {
            for link in links {
                if perspective.remove_link(link.into(), None).await.is_ok() {
                    removed += 1;
                }
            }
        }

        serde_json::to_string_pretty(&json!({
            "success": true,
            "deleted": expression_address,
            "links_removed": removed,
        }))
        .unwrap_or_else(|e| format!("Error: {}", e))
    }

    /// Handle {class}_set_{property} — set a single property on a subject instance
    async fn handle_dynamic_set_property(
        &self,
        perspective_id: &str,
        class_name: &str,
        property_name: &str,
        args: &serde_json::Map<String, serde_json::Value>,
    ) -> String {
        let expression_address = match Self::require_arg(args, "expression_address") {
            Ok(v) => v.to_string(),
            Err(e) => return e,
        };
        let value = match Self::require_arg(args, "value") {
            Ok(v) => v.to_string(),
            Err(e) => return e,
        };

        let (mut perspective, agent_context) =
            match self.get_writable_perspective(perspective_id).await {
                Ok(p) => p,
                Err(e) => return e,
            };

        // Resolve property predicate via SHACL
        let predicate = match self
            .resolve_property_predicate(&perspective, class_name, property_name)
            .await
        {
            Ok(pred) => pred,
            Err(e) => return format!("Error resolving property '{}': {}", property_name, e),
        };

        let target = Self::create_property_expression(
            &perspective,
            class_name,
            property_name,
            &value,
            &agent_context,
        )
        .await;

        // Use batch to atomically remove old + add new (setSingleTarget pattern).
        // Without batching, the remove can propagate to other nodes before the add,
        // causing the property to appear as "uninitialized" temporarily.
        let batch_id = perspective.create_batch().await;

        // Remove existing links with this predicate
        let existing = perspective
            .get_links(&LinkQuery {
                source: Some(expression_address.clone()),
                predicate: Some(predicate.clone()),
                ..Default::default()
            })
            .await;

        if let Ok(links) = existing {
            for link in links {
                if let Err(e) = perspective
                    .remove_link(link.into(), Some(batch_id.clone()))
                    .await
                {
                    return format!(
                        "Error removing existing '{}' link (batch abandoned): {}",
                        property_name, e
                    );
                }
            }
        }

        let link = Link {
            source: expression_address.clone(),
            predicate: Some(predicate),
            target,
        };

        let status = crate::mcp::shacl::resolve_property_link_status(
            &perspective,
            class_name,
            property_name,
        )
        .await;

        if let Err(e) = perspective
            .add_link(link, status, Some(batch_id.clone()), &agent_context)
            .await
        {
            return format!(
                "Error adding '{}' link (batch abandoned): {}",
                property_name, e
            );
        }

        match perspective.commit_batch(batch_id, &agent_context).await {
            Ok(_) => serde_json::to_string_pretty(&json!({
                "success": true,
                "expression_address": expression_address,
                "property": property_name,
                "value": value,
            }))
            .unwrap_or_else(|e| format!("Error: {}", e)),
            Err(e) => format!("Error setting property '{}': {}", property_name, e),
        }
    }

    /// Handle {class}_get_{collection} — get items in a collection
    async fn handle_dynamic_get_collection(
        &self,
        perspective_id: &str,
        class_name: &str,
        collection_name: &str,
        args: &serde_json::Map<String, serde_json::Value>,
    ) -> String {
        let expression_address = match Self::require_arg(args, "expression_address") {
            Ok(v) => v.to_string(),
            Err(e) => return e,
        };

        let perspective = match self.get_readable_perspective(perspective_id).await {
            Ok(p) => p,
            Err(e) => return e,
        };

        let predicate = match self
            .resolve_property_predicate(&perspective, class_name, collection_name)
            .await
        {
            Ok(pred) => pred,
            Err(e) => return format!("Error resolving collection '{}': {}", collection_name, e),
        };

        // Query all links with this predicate from the expression
        match perspective
            .get_links(&LinkQuery {
                source: Some(expression_address.clone()),
                predicate: Some(predicate),
                ..Default::default()
            })
            .await
        {
            Ok(links) => {
                let items: Vec<String> = links.iter().map(|l| l.data.target.clone()).collect();
                serde_json::to_string_pretty(&json!({
                    "expression_address": expression_address,
                    "collection": collection_name,
                    "items": items,
                }))
                .unwrap_or_else(|e| format!("Error: {}", e))
            }
            Err(e) => format!("Error getting collection '{}': {}", collection_name, e),
        }
    }

    /// Handle {class}_add_{collection} — add item to a collection
    async fn handle_dynamic_add_collection(
        &self,
        perspective_id: &str,
        class_name: &str,
        collection_name: &str,
        args: &serde_json::Map<String, serde_json::Value>,
    ) -> String {
        let expression_address = match Self::require_arg(args, "expression_address") {
            Ok(v) => v.to_string(),
            Err(e) => return e,
        };
        let value = match Self::require_arg(args, "value") {
            Ok(v) => v.to_string(),
            Err(e) => return e,
        };

        let (mut perspective, agent_context) =
            match self.get_writable_perspective(perspective_id).await {
                Ok(p) => p,
                Err(e) => return e,
            };

        // Resolve collection predicate via SHACL
        let predicate = match self
            .resolve_property_predicate(&perspective, class_name, collection_name)
            .await
        {
            Ok(pred) => pred,
            Err(e) => return format!("Error resolving collection '{}': {}", collection_name, e),
        };

        let target = Self::create_property_expression(
            &perspective,
            class_name,
            collection_name,
            &value,
            &agent_context,
        )
        .await;

        let link = Link {
            source: expression_address.clone(),
            predicate: Some(predicate),
            target,
        };

        let status = crate::mcp::shacl::resolve_property_link_status(
            &perspective,
            class_name,
            collection_name,
        )
        .await;

        match perspective
            .add_link(link, status, None, &agent_context)
            .await
        {
            Ok(_) => serde_json::to_string_pretty(&json!({
                "success": true,
                "expression_address": expression_address,
                "collection": collection_name,
                "added": value,
            }))
            .unwrap_or_else(|e| format!("Error: {}", e)),
            Err(e) => format!("Error adding to collection '{}': {}", collection_name, e),
        }
    }

    /// Handle {class}_remove_{collection} — remove item from a collection
    async fn handle_dynamic_remove_collection(
        &self,
        perspective_id: &str,
        class_name: &str,
        collection_name: &str,
        args: &serde_json::Map<String, serde_json::Value>,
    ) -> String {
        let expression_address = match Self::require_arg(args, "expression_address") {
            Ok(v) => v.to_string(),
            Err(e) => return e,
        };
        let value = match Self::require_arg(args, "value") {
            Ok(v) => v.to_string(),
            Err(e) => return e,
        };

        let (mut perspective, _agent_ctx) =
            match self.get_writable_perspective(perspective_id).await {
                Ok(p) => p,
                Err(e) => return e,
            };

        // Resolve collection predicate via SHACL
        let predicate = match self
            .resolve_property_predicate(&perspective, class_name, collection_name)
            .await
        {
            Ok(pred) => pred,
            Err(e) => return format!("Error resolving collection '{}': {}", collection_name, e),
        };

        // Find and remove the link with matching target
        let target = Self::wrap_bare_as_literal(&value);

        match perspective
            .get_links(&LinkQuery {
                source: Some(expression_address.clone()),
                predicate: Some(predicate),
                target: Some(target),
                ..Default::default()
            })
            .await
        {
            Ok(links) => {
                let mut removed = 0;
                for link in links {
                    if perspective.remove_link(link.into(), None).await.is_ok() {
                        removed += 1;
                    }
                }
                serde_json::to_string_pretty(&json!({
                    "success": true,
                    "expression_address": expression_address,
                    "collection": collection_name,
                    "removed": value,
                    "links_removed": removed,
                }))
                .unwrap_or_else(|e| format!("Error: {}", e))
            }
            Err(e) => format!(
                "Error removing from collection '{}': {}",
                collection_name, e
            ),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    // The MCP session's caller is tested in `mcp::caller` and `mcp::tools`
    // (`agent_context_tests`), and `auth_status` in `mcp::tools::auth`.

    // Integration tests for full login flow would need the database initialized
    // See tests/js/tests/mcp-auth.test.ts for full integration tests

    /// What one class costs in the tools[] JSON: 16 tools, ~8.3 KB. The #1713
    /// TS repro registers 100 of these (≈ 1,600 tools, ~837 KB — several times
    /// a 49152-token context); this pins the per-class weight that number is
    /// computed from, so a slimmer generator updates the test's class count.
    #[test]
    fn generated_class_tools_json_size() {
        // One class with 8 scalar properties + 1 collection, the shape the
        // #1713 repro test registers in a loop.
        let scalars: Vec<ShaclProperty> = (0..8)
            .map(|i| ShaclProperty {
                name: format!("property{i}"),
                is_collection: false,
                predicate: Some(format!("repro://class/property{i}")),
                datatype: Some("xsd://string".into()),
                min_count: None,
                max_count: Some(1),
                node_kind: None,
                getter: None,
                class: None,
                resolve_language: None,
                interpretation_hint: None,
                local: false,
            })
            .collect();
        let collection = ShaclProperty {
            name: "members".into(),
            is_collection: true,
            predicate: Some("repro://class/member".into()),
            datatype: None,
            min_count: None,
            max_count: None,
            node_kind: Some("sh://IRI".into()),
            getter: None,
            class: None,
            resolve_language: None,
            interpretation_hint: None,
            local: false,
        };
        let class = shacl::ShaclClass {
            name: "ReproClass00".into(),
            name_lower: "reproclass00".into(),
            properties: [scalars, vec![collection]].concat(),
            shape_uri: Some("repro://ReproClass00Shape".into()),
            all_predicates: vec![],
        };
        let tools = Ad4mMcpHandler::class_tools(&class, true);
        assert_eq!(
            tools.len(),
            16,
            "5 class ops + 8 setters + 3 collection ops"
        );
        let bytes: usize = tools
            .iter()
            .map(|t| {
                serde_json::to_string(&json!({
                    "type": "function",
                    "function": {
                        "name": t.name,
                        "description": t.description,
                        "parameters": t.input_schema,
                    }
                }))
                .unwrap()
                .len()
            })
            .sum();
        // The class count the #1713 repro registers times this per-class cost
        // must clear the model's context several times over. 8.3 KB × 100
        // classes ≈ 837 KB ≈ ~210,000 tokens at ~4 chars/token, over 4× a
        // num_ctx of 49152 — the We failure was ~1,500 tools / ~750 KB.
        assert!(
            bytes > 8_000,
            "a repro class's tools[] JSON shrank to {bytes} bytes — the TS repro needs more classes"
        );
    }
}
