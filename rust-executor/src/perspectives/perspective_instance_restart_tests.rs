//! A perspective after an executor restart: its store is on disk, and
//! `initialize_from_db` opens it. Scope builds can briefly retain the first store.
//!
//! The type index is read without a model query: a test-build one would give a
//! store with no type rules its own and hide a missing install.

use super::*;
use crate::agent::signatures::TestSigner;
use crate::perspectives::interpretation_test_support::{ensure_db_init, TASK_SDNA};
use crate::perspectives::sparql_store::type_index::{types_of, ALL_GRAPH};
use crate::perspectives::{get_app_data_path, set_app_data_path, APP_DATA_PATH};
use serde_json::json;

/// A data path of its own, restored when dropped, and a perspective stored in it.
struct Persisted {
    _dir: tempfile::TempDir,
    previous_path: Option<String>,
    handle: PerspectiveHandle,
}

impl Persisted {
    fn new() -> Self {
        crate::test_utils::setup_wallet();
        ensure_db_init();
        crate::agent::AgentService::init_global_test_instance();
        let dir = tempfile::tempdir().unwrap();
        let previous_path = get_app_data_path();
        set_app_data_path(dir.path().to_str().unwrap().to_string());
        let handle = PerspectiveHandle::new_from_name("restarted".to_string());
        crate::db::Ad4mDb::with_global_instance(|db| db.add_perspective(&handle)).unwrap();
        Persisted {
            _dir: dir,
            previous_path,
            handle,
        }
    }

    /// The perspective as its first life has it, with the Task class and a
    /// Task at each of `tasks`.
    async fn with_tasks(&self, tasks: &[&str]) -> PerspectiveInstance {
        let mut p = PerspectiveInstance::new(self.handle.clone(), None);
        p.register_shape_json(TASK_SDNA, &AgentContext::main_agent())
            .await
            .expect("register Task");
        for base in tasks {
            create_task(&mut p, base).await;
        }
        p
    }

    /// Start the executor's perspectives again and return this one.
    async fn restart(&self) -> PerspectiveInstance {
        for task in crate::perspectives::initialize_from_db() {
            task.await.unwrap();
        }
        crate::perspectives::get_perspective(&self.handle.uuid).expect("the perspective opens")
    }
}

impl Drop for Persisted {
    fn drop(&mut self) {
        *APP_DATA_PATH.write().unwrap() = self.previous_path.take();
    }
}

async fn create_task(p: &mut PerspectiveInstance, base: &str) {
    let class = SubjectClassOption {
        class_name: Some("Task".to_string()),
        query: None,
    };
    let props = json!({"title": "t"});
    let ctx = AgentContext::main_agent();
    p.create_subject_raw(class, base.into(), Some(props), None, &ctx)
        .await
        .expect("create Task");
}

/// A shared link signed by a new key.
fn signed(source: &str, predicate: &str, target: &str) -> LinkExpression {
    let link = Link {
        source: source.to_string(),
        predicate: Some(predicate.to_string()),
        target: target.to_string(),
    };
    let mut expression = LinkExpression::from(TestSigner::generate().sign(link.normalize()));
    expression.status = Some(LinkStatus::Shared);
    expression
}

/// Which of `bases` `ad4m://derived/all` holds as a Task.
fn tasks_among<'a>(p: &PerspectiveInstance, bases: &[&'a str]) -> Vec<&'a str> {
    bases
        .iter()
        .filter(|b| types_of(&p.sparql_store, ALL_GRAPH, b).contains(&"ns://Task".to_string()))
        .copied()
        .collect()
}

/// Writes after a restart change the type index, though no shape changes: a
/// new instance is in it and a removed one is not.
#[tokio::test(flavor = "multi_thread")]
async fn writes_after_a_restart_change_the_type_index() {
    let persisted = Persisted::new();
    let bases = ["ad4m://t1", "ad4m://t2", "ad4m://t3"];
    let first = persisted.with_tasks(&bases[..2]).await;
    assert_eq!(tasks_among(&first, &bases), bases[..2]);
    drop(first);

    let mut p = persisted.restart().await;
    create_task(&mut p, bases[2]).await;
    let flag = p
        .get_links_local(&LinkQuery {
            source: Some(bases[0].into()),
            predicate: Some("ns://type".into()),
            ..Default::default()
        })
        .unwrap()
        .remove(0)
        .0;
    p.remove_link(flag, None).await.unwrap();

    assert_eq!(tasks_among(&p, &bases), bases[1..]);
    // A read that asks the rules which classes of the index are concrete ones.
    let classes = p.subject_classes_of(&[bases[1].to_string()]).unwrap();
    assert_eq!(
        classes.get(bases[1]),
        Some(&vec!["Task".to_string()]),
        "an instance written before the restart"
    );
    crate::perspectives::remove_perspective(&p.uuid).await;
}

/// The startup sweep removes a forged verdict, and with it the evidence the
/// type index took from it: the index is built from what the sweep leaves.
#[tokio::test(flavor = "multi_thread")]
async fn the_type_index_of_a_restarted_perspective_follows_the_startup_sweep() {
    sweep_case(false).await;
}

#[tokio::test]
async fn purge_updates_types_and_current_immediately() {
    sweep_case(true).await;
}

async fn sweep_case(direct: bool) {
    let persisted = Persisted::new();
    let bases = ["ad4m://genuine", "ad4m://forged"];
    let first = persisted.with_tasks(&bases[..1]).await;

    // A Task whose flag link carries another link's signature, and a link in
    // the metadata vocabulary, as an older executor stored them, calling it valid.
    let mut flag = signed(bases[1], "ns://type", "ns://task");
    flag.proof = signed("ad4m://other", "ns://type", "ns://task").proof;
    first.sparql_store.add_link(&flag).unwrap();
    let title = signed(bases[1], "ns://title", "literal:string:t");
    first.sparql_store.add_link(&title).unwrap();
    let rows = first
        .sparql_store
        .query(
            &EvalStop::none(),
            "SELECT ?r WHERE { ?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> \
             <<( <ad4m://forged> <ns://type> <ns://task> )>> }",
        )
        .unwrap();
    let reifier = serde_json::from_str::<serde_json::Value>(&rows).unwrap()[0]["r"]
        .as_str()
        .expect("the flag link has a reifier")
        .to_string();
    assert_eq!(tasks_among(&first, &bases), bases[..1], "unverified");
    let forged = signed(
        &reifier,
        "ad4m://ontology/proofValid",
        "literal:string:true",
    );
    first.sparql_store.add_link_unguarded(&forged).unwrap();
    // The index of the first life takes the forged verdict.
    first.refresh_type_index();
    assert_eq!(tasks_among(&first, &bases), bases);
    if direct {
        let current = || {
            first.sparql_store.query(&EvalStop::none(),"SELECT ?v WHERE { GRAPH <ad4m://derived/current> { <ad4m://forged> <ns://title> ?v } }").unwrap()
        };
        assert_ne!(current(), "[]");
        assert_eq!(first.sparql_store.purge_link_metadata_links().unwrap(), 1);
        assert_eq!(tasks_among(&first, &bases), bases[..1]);
        assert_eq!(current(), "[]");
        crate::perspectives::remove_perspective(&first.uuid).await;
        return;
    }
    drop(first);

    let p = persisted.restart().await;
    assert_eq!(tasks_among(&p, &bases), bases[..1]);
    crate::perspectives::remove_perspective(&p.uuid).await;
}

#[tokio::test]
async fn failed_shape_refresh_reads_new_membership() {
    let persisted = Persisted::new();
    let mut p = persisted.with_tasks(&["ad4m://old"]).await;
    for (pred, obj) in [
        ("ns://type", "ns://replacement"),
        ("ns://title", "literal:string:t"),
    ] {
        p.sparql_store
            .add_link(&signed("ad4m://new", pred, obj))
            .unwrap();
    }
    super::FAIL_REFRESH.with(|v| v.set(true));
    let result = p
        .register_shape_json(
            &TASK_SDNA.replace("ns://task", "ns://replacement"),
            &AgentContext::main_agent(),
        )
        .await;
    super::FAIL_REFRESH.with(|v| v.set(false));
    result.unwrap();
    assert!(p.sparql_store.types_dirty());
    let rows: serde_json::Value =
        serde_json::from_str(&p.model_query("ns://Task", "{}").await.unwrap()).unwrap();
    assert_eq!(rows["instances"].as_array().unwrap().len(), 1, "{rows}");
    assert_eq!(rows["instances"][0]["id"], "ad4m://new");
    crate::perspectives::remove_perspective(&p.uuid).await;
}

#[tokio::test(flavor = "multi_thread")]
async fn short_and_full_shape_terms_give_identical_reads() {
    use crate::perspectives::shacl_parser::SHACLShape;
    let short=json!({"target_class":"ns://Doc","properties":[
        {"path":"rdf:type","name":"kind","has_value":"ns://Doc","min_count":1,"max_count":1},
        {"path":"ns://title","name":"title","datatype":"xsd:string","max_count":1},
        {"path":"ns://copy","name":"copy","datatype":"xsd:string","max_count":1,"getter":"SELECT ?target WHERE { <Base> <ns://title> ?target . }"}
    ]}).to_string();
    let rdf = "http://www.w3.org/1999/02/22-rdf-syntax-ns#type";
    let full = short
        .replace("rdf:type", rdf)
        .replace("xsd:string", "http://www.w3.org/2001/XMLSchema#string");
    assert_eq!(
        serde_json::from_str::<SHACLShape>(&short).unwrap(),
        serde_json::from_str::<SHACLShape>(&full).unwrap()
    );
    let mut results = vec![];
    for shape in [short, full] {
        let persisted = Persisted::new();
        // Prefix expansion needs no disk store; avoid native teardown at process exit.
        *APP_DATA_PATH.write().unwrap() = None;
        let mut p = PerspectiveInstance::new(persisted.handle.clone(), None);
        p.register_shape_json(&shape, &AgentContext::main_agent())
            .await
            .unwrap();
        for (pred, target) in [(rdf, "ns://Doc"), ("ns://title", "literal:string:hello")] {
            p.sparql_store
                .add_link(&signed("ns://doc1", pred, target))
                .unwrap();
        }
        let read: serde_json::Value =
            serde_json::from_str(&p.model_query("ns://Doc", "{}").await.unwrap()).unwrap();
        let row = &read["instances"][0];
        assert_eq!(row["title"], "hello", "{read}");
        assert_eq!(row["copy"], "hello", "{read}");
        let mut class = crate::mcp::shacl::load_class(&p, "ns://Doc").await.unwrap();
        class.properties.sort_by_key(|p| p.name.clone());
        class.all_predicates.sort();
        results.push((row["title"].clone(), row["copy"].clone(), class));
        crate::perspectives::remove_perspective(&p.uuid).await;
    }
    assert_eq!(results[0], results[1]);
}

#[tokio::test(flavor = "multi_thread")]
async fn hardwired_string_datatypes_are_stored_as_full_iris() {
    let persisted = Persisted::new();
    let mut p = PerspectiveInstance::new(persisted.handle.clone(), None);
    for shape in [
        include_str!("hardwired_sdna/auto_processor.json"),
        include_str!("hardwired_sdna/flow_transition_proposal.json"),
        include_str!("hardwired_sdna/interpretation_run.json"),
    ] {
        p.register_shape_json(shape, &AgentContext::main_agent())
            .await
            .unwrap();
    }
    let links = p.sparql_store.get_all_links(&EvalStop::none()).unwrap();
    assert_eq!(
        links
            .iter()
            .filter(
                |l| l.data.predicate.as_deref() == Some("http://www.w3.org/ns/shacl#datatype")
                    && l.data.target == "http://www.w3.org/2001/XMLSchema#string"
            )
            .count(),
        7
    );
    crate::perspectives::remove_perspective(&p.uuid).await;
}
