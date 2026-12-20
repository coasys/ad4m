//! `instance_query` + `instance_get` — read instances of any subject class.

use super::walk::{order_json, outline_properties, outline_row, Fields};
use super::{
    error_json, fetch_instance, instance_uri, link_target, normalize_filter, not_found, pretty,
    resolve_class, run_model_query, Ad4mMcpHandler, DEFAULT_QUERY_LIMIT, MAX_QUERY_LIMIT,
};
use rmcp::{handler::server::wrapper::Parameters, tool};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use serde_json::{json, Map, Value};

/// Parameters for querying instances of a class
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct InstanceQueryParams {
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
    /// Optional sort key. `@activity`: always the newest activity first
    /// (creation, last change, or a row that attached to it), even when the
    /// class declares a property named `activity`. `activity`: that property,
    /// ascending, when it is declared; otherwise the same newest-activity
    /// order. `createdAt`: the newest first. A property name: ascending by
    /// its value. Default: creation order, oldest first.
    pub order: Option<String>,
    /// How much of each instance to return. `full` (default): every
    /// property. `outline`: `id`, `title` and the forward relation values
    /// (the parent links), one short row each.
    pub fields: Option<String>,
}

/// Parameters for reading one instance
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct InstanceGetParams {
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
        description = "List instances of a subject class with their property values. class_name is one of the class names from describe_perspective. Optional filter is a where clause on property values: exact match {\"status\": \"open\"}, IN {\"status\": [\"open\", \"doing\"]}, operators {\"count\": {\"gt\": 5}} / {\"title\": {\"contains\": \"mcp\"}} / {\"owner\": {\"not\": \"…\"}}, combinators \"OR\" / \"AND\" / \"NOT\"; \"id\" filters on the instance URI. Optional parent restricts to what one node contains (e.g. messages of a channel): its ad4m://has_child children, plus the children of its class's own children relation (e.g. a block's we://child), whatever the node is. Paginate with limit (default 100) and offset; total_count reports the full match count. Optional order: @activity (always newest activity first, even when the class has a property named activity), activity (that property ascending when declared, otherwise newest activity first), createdAt (newest first), or a property name (ascending). Optional fields: full (default; each instance has id (its base_uri), author, timestamp, and one key per property) or outline (id, title and the forward relation values, one short row each)."
    )]
    pub async fn instance_query(&self, params: Parameters<InstanceQueryParams>) -> String {
        let p = &params.0;
        let perspective = match self.get_readable_perspective(&p.perspective_id).await {
            Ok(perspective) => perspective,
            Err(e) => return e,
        };
        let (class_name, shape) = match resolve_class(&perspective, &p.class_name).await {
            Ok(v) => v,
            Err(e) => return e,
        };

        let fields = match Fields::parse(p.fields.as_deref(), Fields::Full) {
            Ok(fields) => fields,
            Err(e) => return error_json(e),
        };
        let mut query = json!({
            "limit": p.limit.unwrap_or(DEFAULT_QUERY_LIMIT).min(MAX_QUERY_LIMIT),
            "count": true
        });
        if let Some(key) = p.order.as_deref().filter(|k| !k.trim().is_empty()) {
            match order_json(&shape, key) {
                Ok(order) => query["order"] = order,
                Err(e) => return error_json(e),
            }
        }
        if fields == Fields::Outline {
            query["properties"] = json!(outline_properties(&shape));
        }
        if let Some(offset) = p.offset {
            query["offset"] = json!(offset);
        }
        if let Some(filter) = &p.filter {
            if !filter.is_empty() {
                match normalize_filter(&shape, filter) {
                    Ok(f) => query["where"] = Value::Object(f),
                    Err(e) => return error_json(e),
                }
            }
        }
        if let Some(parent) = p.parent.as_deref().filter(|s| !s.trim().is_empty()) {
            query["parent"] = json!({ "id": link_target(parent.trim()) });
        }

        match run_model_query(&perspective, &class_name, &query).await {
            Ok((instances, total)) if fields == Fields::Outline => {
                let rows: Vec<Value> = instances
                    .iter()
                    .map(|instance| outline_row(&shape, instance))
                    .collect();
                pretty(&json!({
                    "class_name": class_name,
                    "count": rows.len(),
                    "total_count": total,
                    "instances": rows,
                }))
            }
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
        let perspective = match self.get_readable_perspective(&p.perspective_id).await {
            Ok(perspective) => perspective,
            Err(e) => return e,
        };
        let (class_name, _shape) = match resolve_class(&perspective, &p.class_name).await {
            Ok(v) => v,
            Err(e) => return e,
        };
        let base_uri = match instance_uri("base_uri", &p.base_uri) {
            Ok(uri) => uri,
            Err(e) => return e,
        };
        match fetch_instance(&perspective, &class_name, &base_uri).await {
            Ok(Some(instance)) => pretty(&instance),
            Ok(None) => not_found(&class_name, &base_uri),
            Err(e) => error_json(format!("Error reading {class_name} instance: {e}")),
        }
    }
}
