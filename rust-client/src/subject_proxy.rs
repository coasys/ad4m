use anyhow::{anyhow, Result};
use serde_json::{Map, Value};
use std::collections::BTreeMap;

use crate::instances::MutateOp;
use crate::perspective_proxy::PerspectiveProxy;

fn prolog_list_to_array(list: &Value) -> Vec<String> {
    if let Some(Value::String(head)) = list.get("head") {
        let mut values = vec![head.clone()];
        if let Some(tail) = list.get("tail") {
            values.extend(prolog_list_to_array(tail));
        }
        values
    } else {
        vec![]
    }
}

pub struct SubjectProxy<'a> {
    perspective: &'a PerspectiveProxy,
    subject_class: String,
    base: String,
}

impl<'a> SubjectProxy<'a> {
    pub fn new(perspective: &'a PerspectiveProxy, subject_class: String, base: String) -> Self {
        Self {
            perspective,
            subject_class,
            base,
        }
    }

    async fn query_to_array(&self, query: String) -> Result<Vec<String>> {
        let result = self.perspective.infer(query.clone()).await?;
        let mut values = Vec::new();
        if let Some(result_array) = result.as_array() {
            for p in result_array {
                if let Some(Value::String(p)) = p.get("Value") {
                    values.push(p.clone());
                }
            }
            Ok(values)
        } else {
            Err(anyhow!("No results found running query: {}", query))
        }
    }

    pub async fn property_names(&self) -> Result<Vec<String>> {
        self.query_to_array(format!(
            r#"subject_class("{}", C), property(C, Value)"#,
            self.subject_class
        ))
        .await
        .or_else(|_| Ok(Vec::new()))
    }

    pub async fn get_property_values(&self) -> Result<BTreeMap<String, String>> {
        let mut values = BTreeMap::new();
        let properties = self.property_names().await?;
        for p in properties {
            let query = format!(
                r#"subject_class("{}", C), property_getter(C, "{}", "{}", Value)"#,
                self.subject_class, self.base, p
            );
            let result = self.perspective.infer(query).await?;

            if let Some(result_array) = result.as_array() {
                match result_array[0].get("Value") {
                    Some(Value::String(value)) => values.insert(p.clone(), value.clone()),
                    Some(Value::Number(value)) => values.insert(p.clone(), value.to_string()),
                    _ => None,
                };
            }
        }
        Ok(values)
    }

    pub async fn collection_names(&self) -> Result<Vec<String>> {
        self.query_to_array(format!(
            r#"subject_class("{}", C), collection(C, Value)"#,
            self.subject_class
        ))
        .await
        .or_else(|_| Ok(Vec::new()))
    }

    pub async fn get_collection_values(&self) -> Result<BTreeMap<String, Vec<String>>> {
        let mut values = BTreeMap::new();
        let collections = self.collection_names().await?;
        for c in collections {
            let query = format!(
                r#"subject_class("{}", C), collection_getter(C, "{}", "{}", Value)"#,
                self.subject_class, self.base, c
            );
            let result = self.perspective.infer(query).await?;

            if let Some(result_array) = result.as_array() {
                let mut collection_values = Vec::new();
                for p in result_array {
                    println!("{:?}", p.get("Value"));
                    let value = p.get("Value");
                    match value {
                        Some(Value::String(value)) => {
                            collection_values.push(value.clone());
                        }
                        Some(Value::Object(_)) => {
                            collection_values.extend(prolog_list_to_array(value.as_ref().unwrap()));
                        }
                        Some(Value::Array(value)) => {
                            collection_values.extend(
                                value
                                    .iter()
                                    .map(|v| v.as_str().unwrap().to_string())
                                    .collect::<Vec<String>>(),
                            );
                        }
                        _ => {}
                    }
                }
                values.insert(c, collection_values);
            }
        }
        Ok(values)
    }

    pub async fn set_property(&self, property: &str, value: &str) -> Result<()> {
        let mut set = Map::new();
        set.insert(property.to_string(), value.into());
        self.update(set, BTreeMap::new()).await
    }

    pub async fn add_collection(&self, collection: &str, new_element: &str) -> Result<()> {
        let add = BTreeMap::from([(collection.to_string(), vec![new_element.to_string()])]);
        self.update(Map::new(), add).await
    }

    async fn update(
        &self,
        set: Map<String, Value>,
        add: BTreeMap<String, Vec<String>>,
    ) -> Result<()> {
        self.perspective
            .mutate(MutateOp::Update {
                class: self.subject_class.clone(),
                id: self.base.clone(),
                set,
                add,
                remove: BTreeMap::new(),
            })
            .await
    }
}
