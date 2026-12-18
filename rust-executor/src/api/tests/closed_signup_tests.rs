//! Email and password sign-up (`user.create`) answers to the host's sign-up setting: where the
//! operator chose `no_one` or `by_invite`, an anonymous caller makes no account, and `user.login`
//! has none to open. `anyone`, an executor with no host policy, and the operator keep making them.

use std::sync::Arc;

use serde_json::{json, Value};
use uuid::Uuid;

use super::multi_user::{expect_code, Executor};
use crate::agent::capabilities::anonymous_capabilities_when;
use crate::agent::session::{Principal, Session};
use crate::hosting::policy::{self, HostPolicyPatch, SignupPolicy};
use crate::types::RequestContext;

fn anonymous() -> Arc<RequestContext> {
    Arc::new(RequestContext::for_session(
        Session::for_test(Principal::Anonymous).with_caps(anonymous_capabilities_when(true)),
    ))
}

fn choose(signup: SignupPolicy) {
    policy::set(HostPolicyPatch {
        signup: Some(signup),
        ..Default::default()
    })
    .unwrap();
}

fn forget_the_choice() {
    crate::db::Ad4mDb::with_global_instance(|db| db.clear_setting_for_test("host_policy").unwrap());
}

fn credentials() -> Value {
    json!({
        "email": format!("signup-{}@closed.test", Uuid::new_v4().simple()),
        "password": "correct horse battery staple",
    })
}

#[tokio::test]
async fn a_closed_host_makes_no_account_by_email_and_password() {
    let executor = Executor::start().await;
    let anonymous = anonymous();
    forget_the_choice();

    // No policy chosen: no host, sign-up stays open.
    let open = credentials();
    let made = executor
        .call("user.create", open.clone(), &anonymous)
        .await
        .expect("no host policy");
    assert_eq!(made["success"], json!(true), "{made}");

    for closed in [SignupPolicy::NoOne, SignupPolicy::ByInvite] {
        choose(closed);
        let refused = credentials();
        let err = expect_code(
            executor
                .call("user.create", refused.clone(), &anonymous)
                .await,
            403,
            "user.create on a closed host",
        );
        assert!(err.message.starts_with("signups-closed"), "{}", err.message);
        // The refused sign-up left no account to log in to.
        assert!(
            executor
                .call("user.login", refused.clone(), &anonymous)
                .await
                .is_err(),
            "user.login opened a session for a person the host never admitted"
        );
        assert!(crate::db_backend::db_backend()
            .get_user(refused["email"].as_str().unwrap())
            .is_err());
        // The operator adds an account all the same.
        let added = executor
            .call("user.create", credentials(), &executor.admin())
            .await
            .expect("the operator adds an account");
        assert_eq!(added["success"], json!(true), "{added}");
    }

    // An account that exists still logs in on a closed host.
    let token = executor
        .call("user.login", open, &anonymous)
        .await
        .expect("an existing account logs in");
    assert!(token.is_string());

    choose(SignupPolicy::Anyone);
    let made = executor
        .call("user.create", credentials(), &anonymous)
        .await
        .expect("anyone");
    assert_eq!(made["success"], json!(true), "{made}");
    forget_the_choice();
}

/// New sign-ups per client address share the budget of `host.join`; the operator has none, and
/// another address has its own.
#[tokio::test]
async fn email_sign_ups_have_a_budget_per_client_address() {
    let executor = Executor::start().await;
    choose(SignupPolicy::Anyone);
    let from = |ip: &str| {
        let mut ctx = RequestContext::for_session(
            Session::for_test(Principal::Anonymous).with_caps(anonymous_capabilities_when(true)),
        );
        ctx.client_ip = Some(ip.to_string());
        Arc::new(ctx)
    };
    let (busy, quiet) = (from("198.51.100.77"), from("198.51.100.78"));
    for _ in 0..crate::hosting::tenants::JOINS_PER_HOUR {
        let made = executor
            .call("user.create", credentials(), &busy)
            .await
            .expect("inside the budget");
        assert_eq!(made["success"], json!(true), "{made}");
    }
    let err = expect_code(
        executor.call("user.create", credentials(), &busy).await,
        429,
        "user.create past the budget",
    );
    assert!(err.message.starts_with("rate-limited"), "{}", err.message);
    for session in [&quiet, &executor.admin()] {
        let made = executor
            .call("user.create", credentials(), session)
            .await
            .expect("another address, and the operator");
        assert_eq!(made["success"], json!(true), "{made}");
    }
    forget_the_choice();
}
