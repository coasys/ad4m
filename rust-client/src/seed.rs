//! A test seed for embedders: one perspective with a subject class, a flow
//! over its instances, two instances, and a running flow on the first one.
//!
//! An embedder's test starts an executor, makes (or unlocks) its agent and
//! calls [`seed`]. From there it can query [`TASK_CLASS`], read the shape and
//! the flow as RDF ([`PerspectiveProxy::get_shacl`])
//! and ask which moves are open ([`FlowApi::flow_actions`]): from `Todo` the
//! executor offers `Doing` and nothing else.

use anyhow::Result;
use serde_json::{json, Value};

use crate::flow::{FlowApi, FlowInstance, FlowState, FlowTransition, ShaclFlow};
use crate::model::{CreateOptions, Model};
use crate::perspective_proxy::PerspectiveProxy;
use crate::Ad4mClient;

/// The subject class of the seeded instances.
pub const TASK_CLASS: &str = "test://seed/Task";
/// The name of the seeded flow.
pub const FLOW_NAME: &str = "SeedTask";

/// What [`seed`] made.
#[derive(Debug, Clone)]
pub struct Seed {
    /// The new perspective.
    pub uuid: String,
    /// The ids of the two [`TASK_CLASS`] instances.
    pub tasks: [String; 2],
    /// The running [`FLOW_NAME`] instance on `tasks[0]`, in state `Todo`.
    pub flow_instance: String,
}

fn task_shape() -> Value {
    json!({
        "target_class": TASK_CLASS,
        "properties": [{
            "path": "test://seed/title",
            "name": "title",
            "datatype": "http://www.w3.org/2001/XMLSchema#string",
            "min_count": 1,
            "max_count": 1,
            "writable": true,
            "default_value": "literal:string:"
        }]
    })
}

/// `Todo` to `Doing` to `Done`; one vote fires a transition.
fn task_flow() -> ShaclFlow {
    let mut flow = ShaclFlow::new(FLOW_NAME, "test://seed/");
    flow.states = ["Todo", "Doing", "Done"]
        .into_iter()
        .zip([0.0, 0.5, 1.0])
        .map(|(name, value)| FlowState {
            name: name.into(),
            value,
            ..Default::default()
        })
        .collect();
    flow.transitions = [("start", "Todo", "Doing"), ("finish", "Doing", "Done")]
        .into_iter()
        .map(|(action, from, to)| FlowTransition {
            action_name: action.into(),
            from_state: from.into(),
            to_state: to.into(),
            actions: Vec::new(),
        })
        .collect();
    flow
}

/// Make the seeded perspective with `client`'s agent.
pub async fn seed(client: &Ad4mClient) -> Result<Seed> {
    let uuid = client.perspectives.add("seed".into()).await?.uuid;
    PerspectiveProxy::new(client.ws().clone(), uuid.clone())
        .register_shapes(vec![task_shape()])
        .await?;
    let flows = FlowApi::new(client.ws(), uuid.clone());
    flows.add_flow(FLOW_NAME, &task_flow()).await?;

    let model = Model::new(client.ws(), uuid.clone(), TASK_CLASS);
    let tasks = ["test://seed/task-1", "test://seed/task-2"].map(String::from);
    for (id, title) in tasks.iter().zip(["Write the report", "Read the report"]) {
        let mut values = serde_json::Map::new();
        values.insert("title".into(), title.into());
        model
            .create(
                values,
                CreateOptions {
                    base_uri: Some(id.clone()),
                    ..Default::default()
                },
            )
            .await?;
    }
    let flow_instance = FlowInstance::start(&flows, FLOW_NAME, &tasks[0])
        .await?
        .uri()
        .to_string();
    Ok(Seed {
        uuid,
        tasks,
        flow_instance,
    })
}
