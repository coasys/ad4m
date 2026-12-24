//! A tenant has no email and password route: the methods that made and opened such accounts
//! (`user.create`, `user.login`, `user.verifyEmail`, `user.requestVerification`,
//! `user.emailTest`) are not in the handler map, whatever the host's sign-up setting and whoever
//! asks, the operator included. A key from a key log signs a person in (`host.join`,
//! `user.loginWithKey`).

use std::sync::Arc;

use serde_json::json;

use super::multi_user::{expect_code, Executor};
use crate::agent::capabilities::anonymous_capabilities;
use crate::agent::session::{Principal, Session};
use crate::hosting::policy::{self, HostPolicyPatch, SignupPolicy};
use crate::types::RequestContext;

const REMOVED: [&str; 5] = [
    "user.create",
    "user.login",
    "user.verifyEmail",
    "user.requestVerification",
    "user.emailTest",
];

fn anonymous() -> Arc<RequestContext> {
    Arc::new(RequestContext::for_session(
        Session::for_test(Principal::Anonymous).with_caps(anonymous_capabilities()),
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

#[tokio::test]
async fn no_host_makes_or_opens_an_account_by_email_and_password() {
    let executor = Executor::start().await;
    let params = json!({
        "email": "nobody@closed.test",
        "password": "correct horse battery staple",
        "code": "123456",
        "verificationType": "login",
        "action": "enable",
        "appInfo": { "name": "app", "description": "d", "url": "https://app.test" },
    });

    forget_the_choice();
    for signup in [
        None,
        Some(SignupPolicy::Anyone),
        Some(SignupPolicy::ByInvite),
        Some(SignupPolicy::NoOne),
    ] {
        match signup {
            Some(signup) => choose(signup),
            None => forget_the_choice(),
        }
        for session in [anonymous(), executor.admin()] {
            for method in REMOVED {
                let err = expect_code(
                    executor.call(method, params.clone(), &session).await,
                    404,
                    method,
                );
                assert!(err.message.contains("Unknown type"), "{method}: {err:?}");
            }
        }
    }
    forget_the_choice();

    // The refused calls left no account behind.
    assert!(crate::db_backend::db_backend()
        .get_user("nobody@closed.test")
        .is_err());
}
