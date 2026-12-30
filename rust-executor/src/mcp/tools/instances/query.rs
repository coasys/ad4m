//! `instance_query` + `instance_get` — read instances of any subject class.

use super::{
    error_json, instance_uri, link_target, normalize_filter, not_found, pretty, resolve_class,
    Ad4mMcpHandler, DEFAULT_QUERY_LIMIT, MAX_QUERY_LIMIT,
};
use crate::perspectives::instances::{fetch_instance_stopped, run_model_query_stopped};
use rmcp::{handler::server::wrapper::Parameters, tool};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use serde_json::{json, Map, Value};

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
    /// block over a predicate of its app).
    pub parent: Option<String>,
    /// Maximum number of instances to return (default 100).
    pub limit: Option<usize>,
    /// Number of instances to skip, for pagination.
    pub offset: Option<usize>,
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
        description = "List instances of a subject class with their property values. class_name is one of the class names from describe_perspective. Optional filter is a where clause on property values: exact match {\"status\": \"open\"}, IN {\"status\": [\"open\", \"doing\"]}, operators {\"count\": {\"gt\": 5}} / {\"title\": {\"contains\": \"mcp\"}} / {\"owner\": {\"not\": \"…\"}}, combinators \"OR\" / \"AND\" / \"NOT\"; \"id\" filters on the instance URI. Optional parent restricts to what one node contains (e.g. messages of a channel): its ad4m://has_child children, plus the children of its class's own children relation (e.g. a block's own child predicate), whatever the node is. Paginate with limit (default 100) and offset; total_count reports the full match count. Each instance has id (its base_uri), author, timestamp, and one key per property. authors gives, by author DID, whose key it is: identity (the root identity, did:scid), bot, and same_identity_as_you (true, false or \"unknown\"); an author whose key has no known identity is not in it; \"unknown\" stands alone for a key no log could be read for; with a log read before, identity and bot stay."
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

        let mut query = json!({
            "limit": p.limit.unwrap_or(DEFAULT_QUERY_LIMIT).min(MAX_QUERY_LIMIT),
            "count": true
        });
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

        match run_model_query_stopped(&gate.stop(), &perspective, &class_name, &query).await {
            Ok((mut instances, total)) => {
                // `__author` is the executor's word on `instance_get`; a class's property of
                // that name never reads as it here either.
                for instance in instances.iter_mut().filter_map(Value::as_object_mut) {
                    instance.remove("__author");
                }
                // The query ends here: the author lookups are no query time.
                drop(gate);
                let answer = json!({
                    "class_name": class_name,
                    "count": instances.len(),
                    "total_count": total,
                    "instances": instances,
                });
                // An unverified read shows what links claim: it gets no author facts.
                if perspective.sparql_store.reads_unadmitted() {
                    return pretty(&answer);
                }
                pretty(&self.with_authors(answer, "instances").await)
            }
            Err(e) => error_json(format!("Error querying {class_name} instances: {e}")),
        }
    }

    /// Read one instance of any subject class.
    #[tool(
        description = "Get one instance of a subject class by its base_uri, with all property values and collections resolved. __author says whose key its author's is: identity (did:scid), bot, same_identity_as_you (true, false or \"unknown\"); absent when no identity is known; \"unknown\" stands alone for a key no log could be read for; with a log read before, identity and bot stay. class_name is one of the class names from describe_perspective. Returns an error if no instance of that class exists at the URI."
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
            Ok(Some(instance)) => {
                drop(gate);
                let verified = !perspective.sparql_store.reads_unadmitted();
                pretty(&self.with_instance_author(instance, verified).await)
            }
            Ok(None) => not_found(&class_name, &base_uri),
            Err(e) => error_json(format!("Error reading {class_name} instance: {e}")),
        }
    }
}
