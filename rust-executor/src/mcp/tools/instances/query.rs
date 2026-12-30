//! `instance_query` + `instance_get` — read instances of any subject class.

use super::{
    error_json, instance_uri, link_target, normalize_filter, not_found, pretty, resolve_class,
    Ad4mMcpHandler, DEFAULT_QUERY_LIMIT, MAX_QUERY_LIMIT,
};
use crate::perspectives::instances::{fetch_instance_stopped, run_model_query_stopped};
use crate::perspectives::model_query::types::{ModelShape, WhereCondition};
use crate::perspectives::model_query::{ContainedScope, ModelQueryInput, Scope};
use rmcp::{handler::server::wrapper::Parameters, tool};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use serde_json::{json, Map, Value};
use std::collections::BTreeMap;

/// Parameters for querying instances of a class
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct InstanceQueryParams {
    pub include_unverified: Option<bool>,
    /// Perspective UUID
    pub perspective_id: String,
    /// Subject class name as listed by describe_perspective
    pub class_name: String,
    /// Optional filter on property values (a model-query `where` clause).
    /// Keys are property names. Values: an exact match (`{"status": "open"}`),
    /// an array for IN (`{"status": ["open", "doing"]}`), or an operator object
    /// (`{"count": {"gt": 5}}`, `{"title": {"contains": "mcp"}}`,
    /// `{"owner": {"not": "did:key:…"}}`). Combine with `"OR": [..]` /
    /// `"AND": [..]` / `"NOT": {..}`. `id` filters on the instance URI.
    pub filter: Option<Map<String, Value>>,
    /// Optional parent URI: only return instances contained in this node (e.g.
    /// the messages of one channel): its `ad4m://has_child` children, and the
    /// children of its own `children` relation when its class has one (a
    /// block over `we://child`).
    pub parent: Option<String>,
    /// Maximum number of instances to return (default 100).
    pub limit: Option<usize>,
    /// Number of instances to skip, for pagination.
    pub offset: Option<usize>,
}

/// The tool's `filter` as a model-query `where` clause: its keys checked
/// against the class, its values read as the wire type reads them.
fn typed_filter(
    shape: &ModelShape,
    filter: &Map<String, Value>,
) -> Result<BTreeMap<String, WhereCondition>, String> {
    let clause = Value::Object(normalize_filter(shape, filter)?);
    BTreeMap::deserialize(clause).map_err(|e| format!("invalid filter: {e}"))
}

/// Parameters for reading one instance
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct InstanceGetParams {
    pub include_unverified: Option<bool>,
    /// Perspective UUID
    pub perspective_id: String,
    /// Subject class name as listed by describe_perspective
    pub class_name: String,
    /// URI of the instance (the `id` returned by instance_create / instance_query)
    pub base_uri: String,
}

impl Ad4mMcpHandler {
    /// Query instances of any subject class, with typed property values.
    #[tool(
        description = "List instances of a subject class with their property values. class_name is one of the class names from describe_perspective. Optional filter is a where clause on property values: exact match {\"status\": \"open\"}, IN {\"status\": [\"open\", \"doing\"]}, operators {\"count\": {\"gt\": 5}} / {\"title\": {\"contains\": \"mcp\"}} / {\"owner\": {\"not\": \"…\"}}, combinators \"OR\" / \"AND\" / \"NOT\"; \"id\" filters on the instance URI. Optional parent restricts to what one node contains (e.g. messages of a channel): its ad4m://has_child children, plus the children of its class's own children relation (e.g. a block's we://child), whatever the node is. Paginate with limit (default 100) and offset; total_count reports the full match count. Each instance has id (its base_uri), author, timestamp, and one key per property."
    )]
    pub async fn instance_query(&self, params: Parameters<InstanceQueryParams>) -> String {
        let p = &params.0;
        let (perspective, gate) = match self.gated_readable_perspective(&p.perspective_id).await {
            Ok(v) => v,
            Err(e) => return e,
        };
        let perspective = perspective.admitting(p.include_unverified);
        let (class_name, shape) = match resolve_class(&perspective, &p.class_name).await {
            Ok(v) => v,
            Err(e) => return e,
        };

        let where_clause = match p.filter.as_ref().filter(|f| !f.is_empty()) {
            None => None,
            Some(filter) => match typed_filter(&shape, filter) {
                Ok(clause) => Some(clause),
                Err(e) => return error_json(e),
            },
        };
        let query = ModelQueryInput {
            limit: Some(p.limit.unwrap_or(DEFAULT_QUERY_LIMIT).min(MAX_QUERY_LIMIT)),
            offset: p.offset,
            count: Some(true),
            where_clause,
            parent: p
                .parent
                .as_deref()
                .map(str::trim)
                .filter(|s| !s.is_empty())
                .map(|parent| {
                    Scope::Contained(ContainedScope {
                        id: link_target(parent),
                    })
                }),
            ..Default::default()
        };

        match run_model_query_stopped(&gate.stop(), &perspective, &class_name, &query).await {
            Ok((instances, total)) => pretty(&json!({
                "class_name": class_name,
                "count": instances.len(),
                "total_count": total,
                "instances": instances,
            })),
            Err(e) => error_json(format!("Error querying {class_name} instances: {e}")),
        }
    }

    /// Read one instance of any subject class.
    #[tool(
        description = "Get one instance of a subject class by its base_uri, with all property values and collections resolved. class_name is one of the class names from describe_perspective. Returns an error if no instance of that class exists at the URI."
    )]
    pub async fn instance_get(&self, params: Parameters<InstanceGetParams>) -> String {
        let p = &params.0;
        let (perspective, gate) = match self.gated_readable_perspective(&p.perspective_id).await {
            Ok(v) => v,
            Err(e) => return e,
        };
        let perspective = perspective.admitting(p.include_unverified);
        let (class_name, _shape) = match resolve_class(&perspective, &p.class_name).await {
            Ok(v) => v,
            Err(e) => return e,
        };
        let base_uri = match instance_uri("base_uri", &p.base_uri) {
            Ok(uri) => uri,
            Err(e) => return e,
        };
        match fetch_instance_stopped(&gate.stop(), &perspective, &class_name, &base_uri).await {
            Ok(Some(instance)) => pretty(&instance),
            Ok(None) => not_found(&class_name, &base_uri),
            Err(e) => error_json(format!("Error reading {class_name} instance: {e}")),
        }
    }
}
