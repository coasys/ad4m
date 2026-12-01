//! Entry-point regressions for shared mutation guarantees.
use super::*;

async fn scalar_tags(stages: Vec<Value>) {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["properties"][3]["datatype"] = json!("xsd:string");
    shape["properties"][3]["adder"] = shape["properties"][1]["setter"].clone();
    shape["properties"][3]["remover"] = shape["properties"][1]["setter"].clone();
    let p = mount_thing_perspective(&shape.to_string()).await;
    let mut ops = vec![
        json!({"op":"create","class":"MountThing","id":"test://temporary","values":{"title":"a"}}),
    ];
    for stage in stages {
        let mut op = json!({"op":"update","class":"MountThing","id":"test://temporary"});
        op.as_object_mut()
            .unwrap()
            .extend(stage.as_object().unwrap().clone());
        ops.push(op);
    }
    let result = call("perspective.mutate", json!({"uuid":p.0,"ops":ops}))
        .await
        .unwrap();
    assert_eq!(result["ids"][0], format!("{lang}://t1"));
    let calls = interact(&format!("{lang}://project"), "calls", json!({}))
        .await
        .unwrap();
    for write in &calls.as_array().unwrap()[1..] {
        assert_eq!(
            write["params"]["tags"],
            json!(["test://temporary"]),
            "{calls}"
        );
    }
}

#[tokio::test]
async fn m1c_scalar_collection_set_preserves_alias_text() {
    scalar_tags(vec![json!({"set":{"tags":["test://temporary"]}})]).await;
}

#[tokio::test]
async fn m1c_scalar_collection_add_preserves_alias_text() {
    scalar_tags(vec![json!({"add":{"tags":["test://temporary"]}})]).await;
}

#[tokio::test]
async fn m1c_scalar_collection_remove_preserves_alias_text() {
    scalar_tags(vec![json!({"remove":{"tags":["test://temporary"]}})]).await;
}
