//! The direct-message DNA's contract: who may register as the recipient, who may read the
//! inbox, and how messages and status travel between a sender and the recipient.

use crate::utils::{
    call_zome, call_zome_fallible, eventually, register, sealed, setup_conductors, DidKey,
};
use direct_message_integrity::SealedBox;

/// Only a registration the recipient's DID key signed is accepted.
#[tokio::test(flavor = "multi_thread")]
async fn only_the_recipient_did_key_registers_an_agent() {
    let recipient = DidKey::random();
    let impostor = DidKey::random();
    let (conductors, cells) = setup_conductors(1, &recipient.did).await;

    assert!(
        register(&conductors[0], &cells[0], &impostor)
            .await
            .is_err(),
        "a registration signed by another DID's key must be refused"
    );
    let registered: bool = call_zome(&conductors[0], &cells[0], "is_registered", ()).await;
    assert!(!registered);

    register(&conductors[0], &cells[0], &recipient)
        .await
        .expect("the recipient's own signature registers its agent");
    let registered: bool = call_zome(&conductors[0], &cells[0], "is_registered", ()).await;
    assert!(registered);
}

/// A sender's inbox message reaches the recipient once, and only the recipient reads it.
#[tokio::test(flavor = "multi_thread")]
async fn the_recipient_fetches_an_inbox_message_once() {
    let recipient = DidKey::random();
    let (conductors, cells) = setup_conductors(2, &recipient.did).await;
    let (bob_conductor, bob) = (&conductors[0], &cells[0]);
    let (alice_conductor, alice) = (&conductors[1], &cells[1]);
    register(bob_conductor, bob, &recipient).await.unwrap();

    let _: () = call_zome(alice_conductor, alice, "send_inbox", sealed(1)).await;

    let fetched = eventually("the inbox message to reach the recipient", || async {
        let fetched: Vec<SealedBox> = call_zome(bob_conductor, bob, "fetch_inbox", ()).await;
        (!fetched.is_empty()).then_some(fetched)
    })
    .await;
    assert_eq!(fetched, vec![sealed(1)]);

    let again: Vec<SealedBox> = call_zome(bob_conductor, bob, "fetch_inbox", ()).await;
    assert!(again.is_empty(), "a fetched message is not fetched again");
    let inbox: Vec<SealedBox> = call_zome(bob_conductor, bob, "inbox", ()).await;
    assert_eq!(inbox, vec![sealed(1)]);

    let sender_fetch: Result<Vec<SealedBox>, _> =
        call_zome_fallible(alice_conductor, alice, "fetch_inbox", ()).await;
    assert!(
        sender_fetch.is_err(),
        "an agent that is not the recipient's may not fetch"
    );
    let sender_read: Result<Vec<SealedBox>, _> =
        call_zome_fallible(alice_conductor, alice, "inbox", ()).await;
    assert!(
        sender_read.is_err(),
        "an agent that is not the recipient's may not read"
    );
}

/// A message signalled to an online recipient lands in its inbox without a fetch.
#[tokio::test(flavor = "multi_thread")]
async fn a_p2p_message_lands_in_the_recipient_inbox() {
    let recipient = DidKey::random();
    let (conductors, cells) = setup_conductors(2, &recipient.did).await;
    let (bob_conductor, bob) = (&conductors[0], &cells[0]);
    let (alice_conductor, alice) = (&conductors[1], &cells[1]);

    let before: Result<(), _> =
        call_zome_fallible(alice_conductor, alice, "send_p2p", sealed(2)).await;
    assert!(
        before.is_err(),
        "no agent to signal before the recipient registers"
    );

    register(bob_conductor, bob, &recipient).await.unwrap();
    // The sender sends once it sees the registration; a signal is not retried.
    eventually("the sender to see the recipient's agent", || async {
        let sent: Result<(), _> =
            call_zome_fallible(alice_conductor, alice, "send_p2p", sealed(2)).await;
        sent.ok()
    })
    .await;

    let inbox = eventually("the signalled message", || async {
        let inbox: Vec<SealedBox> = call_zome(bob_conductor, bob, "inbox", ()).await;
        (!inbox.is_empty()).then_some(inbox)
    })
    .await;
    assert_eq!(inbox, vec![sealed(2)]);
}

/// Anyone reads the recipient's status from its agent; only the recipient sets it.
#[tokio::test(flavor = "multi_thread")]
async fn a_sender_reads_the_recipient_status() {
    let recipient = DidKey::random();
    let (conductors, cells) = setup_conductors(2, &recipient.did).await;
    let (bob_conductor, bob) = (&conductors[0], &cells[0]);
    let (alice_conductor, alice) = (&conductors[1], &cells[1]);

    let refused: Result<(), _> =
        call_zome_fallible(alice_conductor, alice, "set_status", "alice".to_string()).await;
    assert!(
        refused.is_err(),
        "only the recipient's agent sets the status"
    );

    register(bob_conductor, bob, &recipient).await.unwrap();
    let _: () = call_zome(bob_conductor, bob, "set_status", "online".to_string()).await;
    let own: Option<String> = call_zome(bob_conductor, bob, "get_status", ()).await;
    assert_eq!(own.as_deref(), Some("online"));

    let remote = eventually("the recipient's status at the sender", || async {
        let status: Option<String> = call_zome(alice_conductor, alice, "get_status", ()).await;
        status
    })
    .await;
    assert_eq!(remote, "online");
}
