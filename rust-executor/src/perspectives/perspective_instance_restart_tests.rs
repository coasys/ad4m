//! A perspective after an executor restart: its store is on disk, and
//! `initialize_from_db` opens it. Scope builds can briefly retain the first store.
//!
//! The type index is read without a model query: a test-build one would give a
//! store with no type rules its own and hide a missing install.

use super::*;
use crate::agent::signatures::TestSigner;
use crate::perspectives::interpretation_test_support::{ensure_db_init, TASK_SDNA};
use crate::perspectives::scope_index::{Scope, BUILT_FROM_KEY};
use crate::perspectives::sparql_store::type_index::{types_of, TypeRules, ALL_GRAPH};
use crate::perspectives::sparql_store::SparqlStore;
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

/// How many Tasks the scope index of `store` lists.
fn listed_tasks(store: &SparqlStore) -> i64 {
    let class = Scope::Class {
        class: "ns://Task".to_string(),
    };
    store.scope_reader().count(&class).unwrap()
}

/// The `?v` bindings of `query` over every link of `p`, admitted or not.
fn values_of(p: &PerspectiveInstance, query: &str) -> Vec<serde_json::Value> {
    let rows = p
        .sparql_store
        .with_unadmitted()
        .query(&EvalStop::none(), query)
        .unwrap();
    serde_json::from_str::<Vec<serde_json::Value>>(&rows)
        .unwrap()
        .into_iter()
        .map(|row| row["v"].clone())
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
    assert_eq!(p.sparql_store.rebuilds(), 0, "the shapes are unchanged");
    assert_eq!(listed_tasks(&p.sparql_store), 2);
    create_task(&mut p, bases[2]).await;
    assert_eq!(listed_tasks(&p.sparql_store), 3);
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
    assert_eq!(listed_tasks(&p.sparql_store), 2);
    // A read that asks the rules which classes of the index are concrete ones.
    let classes = p.subject_classes_of(&[bases[1].to_string()]).unwrap();
    assert_eq!(
        classes.get(bases[1]),
        Some(&vec!["Task".to_string()]),
        "an instance written before the restart"
    );
    crate::perspectives::remove_perspective(&p.uuid).await;
}

/// A store whose derived state was built from other rules than its shapes give (here: none)
/// is built again at the restart.
#[tokio::test(flavor = "multi_thread")]
async fn a_restart_rebuilds_a_store_built_from_other_rules() {
    let persisted = Persisted::new();
    let bases = ["ad4m://t1", "ad4m://t2"];
    let first = persisted.with_tasks(&bases).await;
    first
        .sparql_store
        .set_type_rules(TypeRules::default())
        .unwrap();
    assert!(tasks_among(&first, &bases).is_empty());
    drop(first);

    let p = persisted.restart().await;
    assert_eq!(p.sparql_store.rebuilds(), 1);
    assert_eq!(tasks_among(&p, &bases), bases);
    assert_eq!(listed_tasks(&p.sparql_store), 2);
    crate::perspectives::remove_perspective(&p.uuid).await;
}

/// A store with no record of what it was built from is built again at the restart, once.
#[tokio::test(flavor = "multi_thread")]
async fn a_restart_rebuilds_a_store_with_no_record_of_its_build() {
    let persisted = Persisted::new();
    let bases = ["ad4m://t1", "ad4m://t2"];
    let first = persisted.with_tasks(&bases).await;
    let mut tx = first.sparql_store.raw_store().start_transaction().unwrap();
    tx.aux_delete(&BUILT_FROM_KEY);
    tx.commit().unwrap();
    drop(first);

    let p = persisted.restart().await;
    assert_eq!(p.sparql_store.rebuilds(), 1);
    assert_eq!(tasks_among(&p, &bases), bases);
    assert_eq!(listed_tasks(&p.sparql_store), 2);
    p.refresh_type_index();
    assert_eq!(
        p.sparql_store.rebuilds(),
        1,
        "the rebuild recorded its rules"
    );
    crate::perspectives::remove_perspective(&p.uuid).await;
}

/// A `proofValid` triple a link states about another link's reifier admits
/// nothing: the type index leaves that link out, before and after a restart. The
/// startup sweep removes the triple.
#[tokio::test(flavor = "multi_thread")]
async fn a_forged_verdict_admits_nothing_and_the_startup_sweep_removes_it() {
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
    // The flag link is not admitted, so only a read that includes those finds it.
    let reifier = values_of(
        &first,
        "SELECT ?v WHERE { ?v <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> \
         <<( <ad4m://forged> <ns://type> <ns://task> )>> }",
    )
    .pop()
    .and_then(|v| v.as_str().map(str::to_string))
    .expect("the flag link has a reifier");
    let forged = signed(
        &reifier,
        "ad4m://ontology/proofValid",
        "literal:string:true",
    );
    first.sparql_store.add_link_unguarded(&forged).unwrap();
    let verdicts = format!("SELECT ?v WHERE {{ <{reifier}> <ad4m://ontology/proofValid> ?v }}");
    assert_eq!(
        values_of(&first, &verdicts).len(),
        2,
        "its own and the forged one"
    );
    first.refresh_type_index();
    assert_eq!(tasks_among(&first, &bases), bases[..1]);
    drop(first);

    let p = persisted.restart().await;
    assert_eq!(
        values_of(&p, &verdicts).len(),
        1,
        "the sweep removed the forged one"
    );
    assert_eq!(tasks_among(&p, &bases), bases[..1]);
    crate::perspectives::remove_perspective(&p.uuid).await;
}

/// Start-up cost of a stored perspective with 100,000 links: 25,000 Tasks, each
/// with its flag, title, owner and a link from one of 100 channels. Prints the
/// time `initialize_from_db` takes to open it, then the time of its steps that read
/// the store, each run once more. Run it in release:
/// `cargo test --release -p ad4m-executor --lib start_up_cost -- --ignored --nocapture`
#[tokio::test(flavor = "multi_thread")]
#[ignore = "bench: run in release with --nocapture"]
async fn start_up_cost_of_a_large_perspective() {
    const TASKS: usize = 25_000;
    let persisted = Persisted::new();
    let first = persisted.with_tasks(&[]).await;
    let signer = TestSigner::generate();
    let mut batch = Vec::new();
    for i in 0..TASKS {
        let base = format!("ad4m://task/{i}");
        let channel = format!("ad4m://channel/{}", i % 100);
        for (source, predicate, target) in [
            (base.as_str(), "ns://type", "ns://task"),
            (base.as_str(), "ns://title", "literal:string:t"),
            (base.as_str(), "ns://owner", "literal:string:o"),
            (channel.as_str(), "ns://has_task", base.as_str()),
        ] {
            let link = Link {
                source: source.to_string(),
                predicate: Some(predicate.to_string()),
                target: target.to_string(),
            };
            let mut expression = LinkExpression::from(signer.sign(link.normalize()));
            expression.status = Some(LinkStatus::Shared);
            batch.push(expression);
        }
        if batch.len() >= 4_000 || i + 1 == TASKS {
            first
                .sparql_store
                .apply_diff(&[], &batch, &|_| true)
                .unwrap();
            batch.clear();
        }
    }
    first.sparql_store.flush().unwrap();
    drop(first);

    let started = std::time::Instant::now();
    let p = persisted.restart().await;
    println!(
        "start-up of a perspective with {} links: {:?}",
        TASKS * 4,
        started.elapsed()
    );
    assert_eq!(p.sparql_store.rebuilds(), 0, "the shapes are unchanged");
    assert_eq!(
        tasks_among(&p, &["ad4m://task/0", "ad4m://task/24999"]).len(),
        2
    );
    assert_eq!(listed_tasks(&p.sparql_store), TASKS as i64);
    let step = |name: &str, run: &dyn Fn()| {
        let started = std::time::Instant::now();
        run();
        println!("  {name}: {:?}", started.elapsed());
    };
    step("metadata-vocabulary sweep", &|| {
        p.sparql_store.purge_link_metadata_links().unwrap();
    });
    step("verdict migration", &|| {
        p.sparql_store.migrate_link_verdicts().unwrap();
    });
    step("type rules from the shapes, and their install", &|| {
        p.refresh_type_index()
    });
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
    let rows: serde_json::Value = serde_json::from_str(
        &p.model_query("ns://Task", &Default::default())
            .await
            .unwrap(),
    )
    .unwrap();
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
        let read: serde_json::Value = serde_json::from_str(
            &p.model_query("ns://Doc", &Default::default())
                .await
                .unwrap(),
        )
        .unwrap();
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
