//! `perspective.flows`: the flow definitions of a perspective, each under
//! the name the SDK's `addFlow(name, flow)` gave it.
//!
//! The definitions come from [`load_shacl_flows`], so a malformed flow is
//! skipped here as it is there. The names come from the name mapping
//! (`<name literal> ad4m://flow_uri <flow URI>`) that `addFlow` writes.

use ad4m_literal::{Literal, LiteralValue};
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};
use std::collections::{BTreeMap, HashSet};
use ts_rs::TS;

use super::loader::load_shacl_flows;
use crate::perspectives::perspective_instance::PerspectiveInstance;
use crate::perspectives::shacl_parser::SHACLFlow;
use crate::perspectives::sparql_store::EvalStop;
use crate::types::LinkQuery;

/// A flow definition and its name.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct FlowSummary {
    pub name: String,
    /// The flow as `SHACLFlow.fromJSON` in the SDK reads it.
    #[ts(type = "Record<string, unknown>")]
    pub flow: Value,
}

const FLOW_URI_PREDICATE: &str = "ad4m://flow_uri";

/// `flow` as JSON in the form `SHACLFlow.fromJSON` reads. It differs from the
/// serde form of [`SHACLFlow`] (the form the receipts hash) in the transition
/// keys, which the SDK writes in camel case.
fn flow_json(flow: &SHACLFlow) -> anyhow::Result<Value> {
    let mut json = serde_json::to_value(flow)?;
    let transitions: Vec<Value> = flow
        .transitions
        .iter()
        .map(|t| {
            json!({
                "actionName": t.action_name,
                "fromState": t.from_state,
                "toState": t.to_state,
                "actions": t.actions,
            })
        })
        .collect();
    json["transitions"] = Value::Array(transitions);
    Ok(json)
}

impl PerspectiveInstance {
    /// The flows `names` names (all flows for `None`), sorted by name. A name
    /// finds the flow its `ad4m://flow_uri` link points to; a name no valid
    /// link maps, or that maps a flow that does not parse, is left out. With
    /// no names, a flow no name maps comes under its own name, unless that
    /// name maps another flow. Every store read runs under `stop`, the
    /// request's query gate.
    pub async fn flows(
        &self,
        stop: &EvalStop,
        names: Option<Vec<String>>,
    ) -> anyhow::Result<Vec<FlowSummary>> {
        let catalogue = load_shacl_flows(stop, self).await?;

        // name -> least flow URI its valid mapping links point to.
        let mut mapped: BTreeMap<String, String> = BTreeMap::new();
        let mut mapped_uris: HashSet<String> = HashSet::new();
        let sources: Vec<Option<String>> = match &names {
            None => vec![None],
            Some(names) => names
                .iter()
                .map(|n| Literal::from_string(n.clone()).to_url().map(Some))
                .collect::<anyhow::Result<_>>()?,
        };
        for source in sources {
            let query = LinkQuery {
                source,
                predicate: Some(FLOW_URI_PREDICATE.to_string()),
                ..Default::default()
            };
            for link in self.get_links_stopped(stop, &query).await? {
                if link.proof.valid != Some(true) {
                    continue;
                }
                let Ok(LiteralValue::String(name)) =
                    Literal::from_url(link.data.source.clone()).and_then(|l| l.get())
                else {
                    continue;
                };
                mapped_uris.insert(link.data.target.clone());
                let uri = mapped
                    .entry(name)
                    .or_insert_with(|| link.data.target.clone());
                if link.data.target < *uri {
                    *uri = link.data.target;
                }
            }
        }

        // A flow whose name maps another flow is one that name was moved off (`addFlow` at a new
        // namespace), so only a name nothing maps brings an unmapped flow in.
        let unmapped: Vec<(String, String)> = match names {
            Some(_) => Vec::new(),
            None => catalogue
                .iter()
                .filter(|(uri, flow)| {
                    !mapped_uris.contains(*uri) && !mapped.contains_key(&flow.name)
                })
                .map(|(uri, flow)| (flow.name.clone(), uri.clone()))
                .collect(),
        };
        let mut found: Vec<(String, String)> = mapped.into_iter().chain(unmapped).collect();
        found.sort();
        let mut flows = Vec::with_capacity(found.len());
        for (name, uri) in found {
            if let Some(flow) = catalogue.get(&uri) {
                flows.push(FlowSummary {
                    name,
                    flow: flow_json(flow)?,
                });
            }
        }
        Ok(flows)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::perspectives::interpretation_test_support::setup_perspective_no_llm;
    use crate::perspectives::shacl_parser::parse_flow_to_links;
    use crate::types::{Link, LinkStatus};

    fn flow_input(name: &str, namespace: &str) -> String {
        json!({
            "name": name,
            "namespace": namespace,
            "states": [
                { "name": "ready", "value": 0.0 },
                { "name": "done", "value": 1.0 }
            ],
            "transitions": [
                { "action_name": "Finish", "from_state": "ready", "to_state": "done", "actions": [] }
            ],
            "inputTypes": ["ad4m://Task"],
        })
        .to_string()
    }

    /// Store the flow's links and, when `mapped`, `addFlow`'s name mapping.
    async fn add_flow(
        perspective: &mut PerspectiveInstance,
        ctx: &crate::agent::AgentContext,
        name: &str,
        namespace: &str,
        mapped: bool,
    ) {
        let mut links = parse_flow_to_links(&flow_input(name, namespace), name).unwrap();
        if mapped {
            links.push(Link {
                source: Literal::from_string(name.to_string()).to_url().unwrap(),
                predicate: Some(FLOW_URI_PREDICATE.to_string()),
                target: format!("{namespace}{name}Flow"),
            });
        }
        for link in links {
            perspective
                .add_link(link, LinkStatus::Local, None, ctx)
                .await
                .unwrap();
        }
    }

    fn names(flows: &[FlowSummary]) -> Vec<&str> {
        flows.iter().map(|f| f.name.as_str()).collect()
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn flows_answers_all_or_the_named_flows() {
        let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
        add_flow(&mut perspective, &ctx, "Todo", "todo://", true).await;
        add_flow(&mut perspective, &ctx, "Review", "review://", true).await;

        let all = perspective.flows(&EvalStop::none(), None).await.unwrap();
        assert_eq!(names(&all), ["Review", "Todo"]);

        let one = perspective
            .flows(&EvalStop::none(), Some(vec!["Todo".into()]))
            .await
            .unwrap();
        assert_eq!(names(&one), ["Todo"]);
        let flow = &one[0].flow;
        assert_eq!(flow["name"], "Todo");
        assert_eq!(flow["namespace"], "todo://");
        assert_eq!(flow["inputTypes"], json!(["ad4m://Task"]));
        assert_eq!(flow["states"][0]["name"], "ready");
        assert_eq!(flow["states"][1]["name"], "done");
        assert_eq!(
            flow["transitions"],
            json!([{
                "actionName": "Finish",
                "fromState": "ready",
                "toState": "done",
                "actions": []
            }]),
            "the transition keys are the SDK's"
        );

        let two = perspective
            .flows(
                &EvalStop::none(),
                Some(vec!["Review".into(), "Todo".into(), "Todo".into()]),
            )
            .await
            .unwrap();
        assert_eq!(names(&two), ["Review", "Todo"]);
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn flows_leaves_out_an_unknown_name() {
        let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
        add_flow(&mut perspective, &ctx, "Todo", "todo://", true).await;

        let none = perspective
            .flows(&EvalStop::none(), Some(vec!["Missing".into()]))
            .await
            .unwrap();
        assert!(none.is_empty());
        // A flow's own name does not find it when it was added under another.
        let empty = setup_perspective_no_llm(&[]).await.0;
        assert!(empty
            .flows(&EvalStop::none(), None)
            .await
            .unwrap()
            .is_empty());
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn flows_skips_a_malformed_flow_as_the_loader_does() {
        let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
        add_flow(&mut perspective, &ctx, "Todo", "todo://", true).await;
        // A flow URI that does not end in `Flow` does not parse.
        for link in [
            Link {
                source: "bad://Broken".into(),
                predicate: Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type".into()),
                target: "ad4m://Flow".into(),
            },
            Link {
                source: Literal::from_string("Broken".into()).to_url().unwrap(),
                predicate: Some(FLOW_URI_PREDICATE.into()),
                target: "bad://Broken".into(),
            },
        ] {
            perspective
                .add_link(link, LinkStatus::Local, None, &ctx)
                .await
                .unwrap();
        }

        let all = perspective.flows(&EvalStop::none(), None).await.unwrap();
        assert_eq!(names(&all), ["Todo"]);
        let named = perspective
            .flows(&EvalStop::none(), Some(vec!["Broken".into()]))
            .await
            .unwrap();
        assert!(named.is_empty());
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn flows_names_an_unmapped_flow_by_its_own_name_only_without_names() {
        let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
        add_flow(&mut perspective, &ctx, "Todo", "todo://", false).await;

        assert_eq!(
            names(&perspective.flows(&EvalStop::none(), None).await.unwrap()),
            ["Todo"]
        );
        assert!(perspective
            .flows(&EvalStop::none(), Some(vec!["Todo".into()]))
            .await
            .unwrap()
            .is_empty());
    }

    /// The request's stop reaches the store reads: a cancelled one ends the call with the
    /// cancellation, which the handler answers as a cancelled query.
    #[tokio::test(flavor = "multi_thread")]
    async fn flows_reads_under_the_callers_stop() {
        let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
        add_flow(&mut perspective, &ctx, "Todo", "todo://", true).await;

        let err = perspective
            .flows(&EvalStop::cancelled(), None)
            .await
            .expect_err("a cancelled stop ends the read");
        assert!(format!("{err:#}").contains("query cancelled"), "{err:#}");
    }

    /// `addFlow` at a new namespace moves the name's mapping and leaves the old definition's
    /// links: the old one is not listed beside the new one, with or without names.
    #[tokio::test(flavor = "multi_thread")]
    async fn flows_leaves_out_a_flow_its_name_was_moved_off() {
        let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
        add_flow(&mut perspective, &ctx, "Todo", "a://", false).await;
        add_flow(&mut perspective, &ctx, "Todo", "z://", true).await;

        for flows in [
            perspective.flows(&EvalStop::none(), None).await.unwrap(),
            perspective
                .flows(&EvalStop::none(), Some(vec!["Todo".into()]))
                .await
                .unwrap(),
        ] {
            assert_eq!(names(&flows), ["Todo"]);
            assert_eq!(flows[0].flow["namespace"], "z://");
        }
    }
}
