use std::collections::BTreeMap;
use std::sync::Arc;

use crate::{
    instances::{mutate, MutateOp},
    model::{CreateOptions, Model},
    types::{LinkExpression, LinkExpressionInput, LinkInput},
    ws_rpc::WsRpcClient,
};
use anyhow::{bail, Result};
use chrono::naive::NaiveDateTime;
use serde_json::{Map, Value};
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
        _status: Option<String>,
    ) -> Result<LinkExpression> {
        let link = LinkInput {
            source,
            target,
            predicate,
        };
        self.ws
            .call(
                "perspective.addLink",
                serde_json::json!({
                    "uuid": self.perspective_uuid,
                    "link": link,
                }),
            )
            .await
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

    pub async fn remove_link(&self, link: LinkExpression) -> Result<bool> {
        let link_input: LinkExpressionInput = link.into();
        self.ws
            .call(
                "perspective.removeLink",
                serde_json::json!({
                    "uuid": self.perspective_uuid,
                    "link": link_input,
                }),
            )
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

        for link in links {
            self.remove_link(link).await?;
        }

        let link_input = LinkInput {
            source,
            target,
            predicate: Some(predicate),
        };
        self.ws
            .call::<LinkExpression>(
                "perspective.addLink",
                serde_json::json!({
                    "uuid": self.perspective_uuid,
                    "link": link_input,
                }),
            )
            .await?;
        Ok(())
    }

    /// Every registered class (`perspective.shapes`), sorted by name then
    /// IRI: [`class_keys`] of the shapes.
    pub async fn subject_classes(&self) -> Result<Vec<String>> {
        Ok(class_keys(&self.shapes(None).await?))
    }

    /// The classes the instance at `base` conforms to
    /// (`perspective.subjectClassesOf`), most specific first. Empty when no
    /// registered class matches.
    pub async fn subject_classes_of(&self, base: &str) -> Result<Vec<String>> {
        let mut classes: std::collections::HashMap<String, Vec<String>> = self
            .ws
            .call(
                "perspective.subjectClassesOf",
                serde_json::json!({ "uuid": self.perspective_uuid, "uris": [base] }),
            )
            .await?;
        Ok(classes.remove(base).unwrap_or_default())
    }

    /// Creates an instance of `class` at `base` with the class's initial values.
    pub async fn create_subject(&self, class: &str, base: &str) -> Result<()> {
        self.model(class)
            .create(
                Map::new(),
                CreateOptions {
                    base_uri: Some(base.to_string()),
                    ..Default::default()
                },
            )
            .await?;
        Ok(())
    }

    /// The instance at `base` as each of its classes reads it:
    /// `(class, instance)`, most specific class first.
    pub async fn subject_instances(&self, base: &str) -> Result<Vec<(String, Value)>> {
        let mut instances = Vec::new();
        for class in self.subject_classes_of(base).await? {
            if let Some(instance) = self.model(&class).get(base, None).await? {
                instances.push((class, instance));
            }
        }
        Ok(instances)
    }

    /// Sets `property` of the instance at `base`, through the first of its
    /// classes that takes the write.
    pub async fn set_subject_property(
        &self,
        base: &str,
        property: &str,
        value: &str,
    ) -> Result<()> {
        let set = Map::from_iter([(property.to_string(), Value::from(value))]);
        self.update_subject(base, set, BTreeMap::new()).await
    }

    /// Adds `item` to `collection` of the instance at `base`, through the first
    /// of its classes that takes the write.
    pub async fn add_to_subject_collection(
        &self,
        base: &str,
        collection: &str,
        item: &str,
    ) -> Result<()> {
        let add = BTreeMap::from([(collection.to_string(), vec![item.to_string()])]);
        self.update_subject(base, Map::new(), add).await
    }

    async fn update_subject(
        &self,
        base: &str,
        set: Map<String, Value>,
        add: BTreeMap<String, Vec<String>>,
    ) -> Result<()> {
        let mut refused = Vec::new();
        for class in self.subject_classes_of(base).await? {
            let op = MutateOp::Update {
                class: class.clone(),
                id: base.to_string(),
                set: set.clone(),
                add: add.clone(),
                remove: BTreeMap::new(),
            };
            match mutate(&self.ws, &self.perspective_uuid, vec![op], None, None).await {
                Ok(_) => return Ok(()),
                Err(e) => refused.push(format!("{class}: {e:#}")),
            }
        }
        if refused.is_empty() {
            bail!("No subject found at: {base}");
        }
        bail!(
            "No class of {base} takes the write:\n{}",
            refused.join("\n")
        )
    }

    fn model(&self, class: &str) -> Model {
        Model::new(&self.ws, self.perspective_uuid.clone(), class)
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
    use super::{class_keys, PerspectiveProxy};
    use crate::{testkit::FakeExecutor, ws_rpc::WsRpcClient};
    use serde_json::json;
    use std::sync::Arc;

    async fn proxy() -> (Arc<FakeExecutor>, PerspectiveProxy) {
        let fake = FakeExecutor::start().await;
        let ws = WsRpcClient::connect(fake.url(), "").await.unwrap();
        (fake, PerspectiveProxy::new(Arc::new(ws), "p1".into()))
    }

    #[tokio::test]
    async fn subject_instances_reads_the_instance_through_each_of_its_classes() {
        let (fake, proxy) = proxy().await;
        let call = tokio::spawn(async move { proxy.subject_instances("todo://1").await });

        let req = fake.next_request().await;
        assert_eq!(req["type"], "perspective.subjectClassesOf");
        assert_eq!(req["params"], json!({"uuid": "p1", "uris": ["todo://1"]}));
        fake.reply(&req, json!({"todo://1": ["Todo"]})).await;

        let req = fake.next_request().await;
        assert_eq!(req["type"], "perspective.modelQuery");
        assert_eq!(req["params"]["class_name"], "Todo");
        let query: serde_json::Value =
            serde_json::from_str(req["params"]["query_json"].as_str().unwrap()).unwrap();
        assert_eq!(query["where"], json!({"id": "todo://1"}));
        fake.reply(
            &req,
            json!(json!({"instances": [{"id": "todo://1", "title": "Write"}]}).to_string()),
        )
        .await;

        let instances = call.await.unwrap().unwrap();
        assert_eq!(
            instances,
            vec![(
                "Todo".to_string(),
                json!({"id": "todo://1", "title": "Write"})
            )]
        );
    }

    #[tokio::test]
    async fn a_property_write_goes_to_the_next_class_when_one_refuses_it() {
        let (fake, proxy) = proxy().await;
        let call = tokio::spawn(async move {
            proxy
                .set_subject_property("todo://1", "title", "Write")
                .await
        });

        let req = fake.next_request().await;
        fake.reply(&req, json!({"todo://1": ["Task", "Todo"]}))
            .await;
        for class in ["Task", "Todo"] {
            let req = fake.next_request().await;
            assert_eq!(req["type"], "perspective.mutate");
            assert_eq!(
                req["params"]["ops"],
                json!([{"op": "update", "class": class, "id": "todo://1",
                        "set": {"title": "Write"}}])
            );
            if class == "Task" {
                fake.reply_error(&req, 400, "unknown property").await;
            } else {
                fake.reply(&req, json!({"ids": ["todo://1"]})).await;
            }
        }
        call.await.unwrap().unwrap();
    }

    #[tokio::test]
    async fn a_collection_write_to_no_instance_is_an_error_and_writes_nothing() {
        let (fake, proxy) = proxy().await;
        let call = tokio::spawn(async move {
            proxy
                .add_to_subject_collection("todo://none", "tags", "tag://a")
                .await
        });

        let req = fake.next_request().await;
        fake.reply(&req, json!({})).await;

        let error = call.await.unwrap().unwrap_err();
        assert_eq!(error.to_string(), "No subject found at: todo://none");
    }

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
