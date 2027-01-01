//! A perspective shared by several users of one host is one instance with several owners.
//!
//! `perspective.remove` by one owner drops that owner only; the last owner's remove deletes the
//! instance, and the operator's deletes it for everyone. The name is stored once on the
//! instance: its first owner and the operator rename it, another owner gets 403.

use serde_json::json;

use super::multi_user::{expect_code, Executor, RegisteredPerspective};
use crate::perspectives::get_perspective;

fn owners_of(uuid: &str) -> Vec<String> {
    get_perspective(uuid)
        .expect("the perspective is still loaded")
        .persisted
        .load()
        .get_owners()
}

#[tokio::test]
async fn a_co_owners_remove_leaves_the_other_owners_perspective() {
    let executor = Executor::start().await;
    let alice = executor.user("alice");
    let bob = executor.user("bob");
    let shared =
        RegisteredPerspective::neighbourhood(Some(vec![alice.did.clone(), bob.did.clone()]));
    let params = json!({ "uuid": shared.uuid });

    let removed = executor
        .call("perspective.remove", params.clone(), &bob.session)
        .await
        .expect("a co-owner may remove");
    assert_eq!(removed, json!(true));

    assert_eq!(owners_of(&shared.uuid), vec![alice.did.clone()]);
    let hers = executor
        .call("perspective.get", params.clone(), &alice.session)
        .await
        .unwrap();
    assert_eq!(hers["uuid"], json!(shared.uuid), "alice still has it");
    let his = executor
        .call("perspective.all", json!({}), &bob.session)
        .await
        .unwrap();
    assert!(
        his.as_array()
            .unwrap()
            .iter()
            .all(|p| p["uuid"] != json!(shared.uuid)),
        "bob no longer lists it"
    );
    let gone = executor
        .call("perspective.get", params, &bob.session)
        .await
        .unwrap();
    assert!(
        gone.is_null(),
        "bob reads nothing of the perspective he left"
    );
}

#[tokio::test]
async fn the_last_owners_remove_deletes_the_perspective() {
    let executor = Executor::start().await;
    let alice = executor.user("alice");
    let bob = executor.user("bob");
    let shared =
        RegisteredPerspective::neighbourhood(Some(vec![alice.did.clone(), bob.did.clone()]));
    let params = json!({ "uuid": shared.uuid });

    for user in [&bob, &alice] {
        executor
            .call("perspective.remove", params.clone(), &user.session)
            .await
            .expect("an owner may remove");
    }
    assert!(get_perspective(&shared.uuid).is_none());
}

#[tokio::test]
async fn the_operators_remove_deletes_the_perspective_for_every_owner() {
    let executor = Executor::start().await;
    let alice = executor.user("alice");
    let bob = executor.user("bob");
    let shared =
        RegisteredPerspective::neighbourhood(Some(vec![alice.did.clone(), bob.did.clone()]));

    executor
        .call(
            "perspective.remove",
            json!({ "uuid": shared.uuid }),
            &executor.admin(),
        )
        .await
        .expect("the operator may remove");
    assert!(get_perspective(&shared.uuid).is_none());
}

#[tokio::test]
async fn a_co_owner_cannot_rename_the_other_owners_perspective() {
    let executor = Executor::start().await;
    let alice = executor.user("alice");
    let bob = executor.user("bob");
    let shared =
        RegisteredPerspective::neighbourhood(Some(vec![alice.did.clone(), bob.did.clone()]));
    let rename = |name: &str| json!({ "uuid": shared.uuid, "name": name });

    expect_code(
        executor
            .call("perspective.update", rename("bob's name"), &bob.session)
            .await,
        403,
        "a co-owner renaming",
    );
    let name = |v: serde_json::Value| v["name"].as_str().unwrap().to_string();
    let seen = executor
        .call(
            "perspective.get",
            json!({ "uuid": shared.uuid }),
            &alice.session,
        )
        .await
        .unwrap();
    assert_eq!(name(seen), "isolation test");

    let renamed = executor
        .call("perspective.update", rename("alice's name"), &alice.session)
        .await
        .expect("the first owner may rename");
    assert_eq!(name(renamed), "alice's name");
    let renamed = executor
        .call(
            "perspective.update",
            rename("operator's name"),
            &executor.admin(),
        )
        .await
        .expect("the operator may rename");
    assert_eq!(name(renamed), "operator's name");
}
