use std::sync::Arc;

use crate::instances::{self, MutateOp};
use crate::query_subscription::QuerySubscription;
use crate::{
    subject_proxy::SubjectProxy,
    types::{LinkExpression, LinkInput},
    ws_rpc::WsRpcClient,
};
use anyhow::{anyhow, Result};
use chrono::naive::NaiveDateTime;
use serde_json::Value;
type DateTime = NaiveDateTime;

pub struct PerspectiveProxy {
    ws: Arc<WsRpcClient>,
    perspective_uuid: String,
}

impl PerspectiveProxy {
    pub fn new(ws: Arc<WsRpcClient>, perspective_uuid: String) -> Self {
        Self {
            ws,
            perspective_uuid,
        }
    }

    pub async fn add_link(
        &self,
        source: String,
        target: String,
        predicate: Option<String>,
        status: Option<String>,
    ) -> Result<LinkExpression> {
        let link = LinkInput {
            source,
            target,
            predicate,
        };
        instances::add_link(&self.ws, &self.perspective_uuid, link, status).await
    }

    pub async fn get(
        &self,
        source: Option<String>,
        target: Option<String>,
        predicate: Option<String>,
        from_date: Option<DateTime>,
        until_date: Option<DateTime>,
        limit: Option<f64>,
    ) -> Result<Vec<LinkExpression>> {
        let mut params = serde_json::json!({ "uuid": self.perspective_uuid });
        if let Some(v) = source {
            params["source"] = Value::String(v);
        }
        if let Some(v) = target {
            params["target"] = Value::String(v);
        }
        if let Some(v) = predicate {
            params["predicate"] = Value::String(v);
        }
        if let Some(v) = from_date {
            params["fromDate"] = Value::String(v.and_utc().to_rfc3339());
        }
        if let Some(v) = until_date {
            params["untilDate"] = Value::String(v.and_utc().to_rfc3339());
        }
        if let Some(v) = limit {
            params["limit"] = serde_json::json!(v as i64);
        }
        self.ws.call("perspective.queryLinks", params).await
    }

    pub async fn infer(&self, prolog_query: String) -> Result<Value> {
        self.ws
            .call(
                "perspective.queryProlog",
                serde_json::json!({
                    "uuid": self.perspective_uuid,
                    "query": prolog_query,
                }),
            )
            .await
    }

    /// A live SPARQL query: its result, then every later one.
    pub async fn subscribe(&self, sparql: &str) -> Result<QuerySubscription> {
        let query = ("sparql", sparql.into());
        QuerySubscription::open(self.ws.clone(), &self.perspective_uuid, query).await
    }

    pub async fn remove_link(&self, link: LinkExpression) -> Result<()> {
        self.mutate(MutateOp::RemoveLink { link: link.into() })
            .await
    }

    /// Register class shapes (each the SHACL shape JSON `perspective.shapes`
    /// answers) with `perspective.registerShapes`. Answers which classes were
    /// written and which were already stored as given, by target class IRI.
    pub async fn register_shapes(&self, shapes: Vec<Value>) -> Result<Value> {
        self.ws
            .call(
                "perspective.registerShapes",
                serde_json::json!({
                    "uuid": self.perspective_uuid,
                    "shapes": shapes,
                }),
            )
            .await
    }

    /// The registered classes (`perspective.shapes`): each `{ name, shape,
    /// hash }`, sorted by name. `names` keeps only the classes named.
    pub async fn shapes(&self, names: Option<Vec<String>>) -> Result<Vec<Value>> {
        let mut params = serde_json::json!({ "uuid": self.perspective_uuid });
        if let Some(names) = names {
            params["names"] = serde_json::json!(names);
        }
        self.ws.call("perspective.shapes", params).await
    }

    /// The perspective's shapes and flows as RDF (`perspective.getShacl`): one
    /// `{ subject, predicate, object }` of typed terms per link of a definition,
    /// the terms a `CONSTRUCT` answers.
    pub async fn get_shacl(&self) -> Result<Vec<Value>> {
        self.ws
            .call(
                "perspective.getShacl",
                serde_json::json!({ "uuid": self.perspective_uuid }),
            )
            .await
    }

    pub async fn get_single_target(&self, source: String, predicate: String) -> Result<String> {
        let links = self
            .get(Some(source), None, Some(predicate), None, None, None)
            .await?;
        if links.is_empty() {
            return Err(anyhow::anyhow!("No links found"));
        }
        if links.len() > 1 {
            return Err(anyhow::anyhow!("Multiple links found"));
        }
        Ok(links[0].data.target.clone())
    }

    /// Replace every `source --predicate-->` link by one to `target`, in one commit.
    pub async fn set_single_target(
        &self,
        source: String,
        predicate: String,
        target: String,
    ) -> Result<()> {
        let links = self
            .get(
                Some(source.clone()),
                None,
                Some(predicate.clone()),
                None,
                None,
                None,
            )
            .await?;

        let mut ops: Vec<MutateOp> = links
            .into_iter()
            .map(|link| MutateOp::RemoveLink { link: link.into() })
            .collect();
        ops.push(MutateOp::AddLink {
            link: LinkInput {
                source,
                target,
                predicate: Some(predicate),
            },
            status: None,
        });
        instances::mutate(&self.ws, &self.perspective_uuid, ops, None, None).await?;
        Ok(())
    }

    /// Every registered class (`perspective.shapes`), sorted by name then
    /// IRI: [`class_keys`] of the shapes.
    pub async fn subject_classes(&self) -> Result<Vec<String>> {
        Ok(class_keys(&self.shapes(None).await?))
    }

    pub async fn subject_class_properties(&self, class: &String) -> Result<Vec<String>> {
        let mut propertys = Vec::new();
        if let Value::Array(propertys_results) = self
            .infer(format!("subject_class(\"{}\", C), property(C, X)", class))
            .await?
        {
            for property in propertys_results {
                if let Some(Value::String(property_name)) = property.get("X") {
                    propertys.push(property_name.clone());
                }
            }
        }
        Ok(propertys)
    }

    pub async fn subject_class_collections(&self, class: &String) -> Result<Vec<String>> {
        let mut collections = Vec::new();
        if let Value::Array(collection_results) = self
            .infer(format!("subject_class(\"{}\", C), collection(C, X)", class))
            .await?
        {
            for colletion in collection_results {
                if let Some(Value::String(collection_name)) = colletion.get("X") {
                    collections.push(collection_name.clone());
                }
            }
        }
        Ok(collections)
    }

    /// Create an instance of `class` at `base`, with no values.
    pub async fn create_subject(&self, class: &str, base: &str) -> Result<()> {
        self.mutate(MutateOp::Create {
            class: class.to_string(),
            id: Some(base.to_string()),
            values: Default::default(),
            parent: None,
        })
        .await
    }

    /// One `perspective.mutate` op, committed on its own.
    pub(crate) async fn mutate(&self, op: MutateOp) -> Result<()> {
        instances::mutate(&self.ws, &self.perspective_uuid, vec![op], None, None).await?;
        Ok(())
    }

    pub async fn is_subject_instance(&self, class: &String, base: &String) -> Result<bool> {
        match self
            .infer(format!(
                r#"subject_class("{}", C), instance(C, "{}")"#,
                class, base
            ))
            .await?
        {
            Value::Array(results) => {
                if results.is_empty() {
                    Ok(false)
                } else {
                    Ok(true)
                }
            }
            Value::Bool(b) => Ok(b),
            _ => Ok(false),
        }
    }

    pub async fn get_subject(&self, class: &String, base: &String) -> Result<SubjectProxy<'_>> {
        if self.is_subject_instance(class, base).await? {
            Ok(SubjectProxy::new(self, class.clone(), base.clone()))
        } else {
            Err(anyhow!(
                "Expression {} is not a subject instance of class: {}",
                base,
                class
            ))
        }
    }

    pub async fn get_subject_classes(&self, base: &String) -> Result<Vec<String>> {
        let mut classes = Vec::new();
        if let Value::Array(classes_results) = self
            .infer(format!(
                r#"instance(C, "{}"), subject_class(Classname, C)"#,
                base
            ))
            .await?
        {
            for class in classes_results {
                if let Some(Value::String(class_name)) = class.get("Classname") {
                    classes.push(class_name.clone());
                }
            }
        }
        Ok(classes)
    }

    pub async fn get_neighbourhood_author(&self) -> Result<Option<String>> {
        Ok(None)
    }

    pub async fn get_local_agent_did(&self) -> Result<String> {
        Ok("local_agent".to_string())
    }
}

/// Each class of `shapes` (`perspective.shapes` entries, sorted by name then
/// IRI) by the key that reads it: its name, or its target class IRI when
/// another class shares the name (the bare name reads only the least IRI).
pub fn class_keys(shapes: &[Value]) -> Vec<String> {
    let name = |class: &Value| class["name"].as_str().unwrap_or_default().to_string();
    let shared = |n: &str| shapes.iter().filter(|c| name(c) == n).count() > 1;
    shapes
        .iter()
        .map(|class| match class["shape"]["target_class"].as_str() {
            Some(iri) if shared(&name(class)) => iri.to_string(),
            _ => name(class),
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::class_keys;
    use serde_json::json;

    #[test]
    fn class_keys_name_a_shared_name_by_iri() {
        let class = |name: &str, iri: &str| json!({"name": name, "shape": {"target_class": iri}});
        let shapes = [
            class("Note", "a://Note"),
            class("Task", "a://Task"),
            class("Task", "b://Task"),
        ];
        assert_eq!(class_keys(&shapes), vec!["Note", "a://Task", "b://Task"]);
    }
}
