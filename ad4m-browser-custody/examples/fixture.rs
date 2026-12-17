//! The wasm tests' other side: a real identity store on a local port and a computer that holds
//! the master key (`tests-js/`, node and Chrome).
//!
//! It makes an identity, opens a device offer, and prints one JSON line:
//! `{"url", "storeKeys", "did", "link"}`. When a browser has claimed the offer it confirms the
//! claim and prints `{"matchCode", "canKeepMaster", "hint", "keyId"}`. It serves until its
//! stdin closes.

#[path = "../tests/common/mod.rs"]
mod common;

use std::io::BufRead;

use ad4m_identity_client::flows::link::LinkFlow;
use ad4m_identity_client::{OsRandom, SystemClock};
use ad4m_identity_core::link::OfferKind;
use ad4m_identity_core::record::DeviceKind;
use ad4m_identity_core::{verify_signed, SESSION_DOMAIN};
use common::{computer, entry, make_identity, store_keys, world};

fn main() {
    let world = world();
    let listener = world
        .on(tokio::net::TcpListener::bind("127.0.0.1:0"))
        .unwrap();
    let url = format!("http://{}", listener.local_addr().unwrap());
    world.rt.spawn({
        let router = world.router.clone();
        async move { axum::serve(listener, router).await }
    });

    let laptop = computer(&world, 1, &url);
    world.on(async {
        let did = make_identity(&laptop, 42).await;
        let flow = LinkFlow::open(
            &laptop.exec,
            &laptop.vault,
            &did,
            OfferKind::Device,
            None,
            &url,
            &SystemClock,
            &OsRandom,
        )
        .await
        .unwrap();
        println!(
            "{}",
            serde_json::json!({ "url": url, "storeKeys": store_keys(), "did": did, "link": flow.link() })
        );

        let claimed = flow.wait_for_claim().await.unwrap();
        let linked = flow
            .confirm(&claimed, entry("Browser", DeviceKind::Browser), false)
            .await
            .unwrap();
        println!(
            "{}",
            serde_json::json!({
                "matchCode": claimed.match_code,
                "canKeepMaster": claimed.can_keep_master,
                "hint": claimed.hint,
                "keyId": linked.key_id,
            })
        );
    });
    // Each line the test writes is a signed session statement `{statement, sig}`; the answer is
    // `{"verified": bool}`, as `key_login.rs` checks it. Serves until the test closes the pipe.
    for line in std::io::stdin().lock().lines().map_while(Result::ok) {
        let signed: serde_json::Value = serde_json::from_str(&line).unwrap();
        let statement = &signed["statement"];
        let verified = statement["key"].as_str().is_some_and(|key| {
            signed["sig"]
                .as_str()
                .and_then(ad4m_hash_chain::decode_proof_value)
                .is_some_and(|sig| verify_signed(SESSION_DOMAIN, statement, key, &sig))
        });
        println!("{}", serde_json::json!({ "verified": verified }));
    }
}
