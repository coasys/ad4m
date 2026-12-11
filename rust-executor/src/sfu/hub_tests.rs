//! Tests of [`super::SfuHub`]: routing by connection, the owner check, the
//! statements, the resume window and the limits of a network connection.

use std::sync::Arc;
use std::time::Duration;

use tokio::sync::mpsc;

use super::{Expired, SfuHub, LOCAL_CONN, RESUME_WINDOW};
use crate::agent::signatures::TestSigner;
use crate::sfu::client::tests::{
    channel_sink, keyed, next_roster, room, session_of, signed_join, signed_resume,
};
use crate::sfu::contract::{
    SfuAnswerOffer, SfuError, SfuEvent, SfuIceCandidate, SfuJoinGate, SfuQualityPreference,
    SfuReply, SfuRequest, SfuSendData, SfuSessionRef,
};
use crate::sfu::statement::tests::proof_for;
use crate::sfu::statement::SfuAction;

const AUDIENCE: &str = "wss://sfu.hub-tests.example";

fn open() -> SfuJoinGate {
    Arc::new(|| true)
}

fn agent() -> Arc<TestSigner> {
    Arc::new(TestSigner::generate())
}

/// A hub with a resume window of `window`, and the receiver of its local
/// connection's events.
async fn hub(window: Duration) -> (Arc<SfuHub>, mpsc::UnboundedReceiver<SfuEvent>) {
    let (sink, local) = channel_sink();
    (SfuHub::for_tests(sink, AUDIENCE, window).await, local)
}

/// A network connection to `hub`, and the receiver of its events.
fn connect(hub: &SfuHub) -> (u64, mpsc::UnboundedReceiver<SfuEvent>) {
    let (sink, events) = channel_sink();
    (hub.connect(sink), events)
}

/// `agent` joins `room_name` on `conn` with session key `key`, with the
/// room's key while the room is open.
async fn join(
    hub: &SfuHub,
    conn: u64,
    agent: &Arc<TestSigner>,
    room_name: &str,
    key: &str,
) -> String {
    let request = keyed(hub, signed_join(agent, &room(room_name), key, AUDIENCE)).await;
    session_of(hub.handle(conn, request, open()).await.unwrap())
}

fn session(agent: &Arc<TestSigner>, room_name: &str, pid: &str) -> SfuSessionRef {
    SfuSessionRef {
        room: room(room_name),
        agent_did: agent.did.clone(),
        participant_id: pid.into(),
    }
}

/// Every event on `events` so far.
fn drain(events: &mut mpsc::UnboundedReceiver<SfuEvent>) -> Vec<SfuEvent> {
    let mut all = Vec::new();
    while let Ok(event) = events.try_recv() {
        all.push(event);
    }
    all
}

fn roster_recipients(events: &[SfuEvent]) -> Vec<Vec<String>> {
    events
        .iter()
        .filter_map(|event| match event {
            SfuEvent::Roster { recipients, .. } => Some(recipients.clone()),
            _ => None,
        })
        .collect()
}

/// Each connection gets the events of its own agents only, narrowed to
/// them, before the reply of the join that made them.
#[tokio::test]
async fn each_connection_gets_the_events_of_its_own_sessions() {
    let (hub, mut local) = hub(RESUME_WINDOW).await;
    let (one, mut on_one) = connect(&hub);
    let (two, mut on_two) = connect(&hub);
    let (alice, bob) = (agent(), agent());

    let a = join(&hub, one, &alice, "routing", "a-1").await;
    assert_eq!(
        roster_recipients(&drain(&mut on_one)),
        vec![vec![alice.did.clone()]]
    );

    let b = join(&hub, two, &bob, "routing", "b-1").await;
    // Bob's join makes one roster for both; each connection gets it for
    // its own agent only.
    assert_eq!(
        roster_recipients(&drain(&mut on_one)),
        vec![vec![alice.did.clone()]]
    );
    assert_eq!(
        roster_recipients(&drain(&mut on_two)),
        vec![vec![bob.did.clone()]]
    );
    assert!(
        drain(&mut local).is_empty(),
        "the local connection has no session"
    );

    assert_eq!(hub.owned_by(one), vec![a.clone()]);
    assert_eq!(hub.owned_by(two), vec![b.clone()]);

    // Alice leaves: each connection gets the roster for its own agent, alice
    // for her departure.
    hub.handle(
        one,
        SfuRequest::Leave(session(&alice, "routing", &a)),
        open(),
    )
    .await
    .unwrap();
    assert_eq!(
        roster_recipients(&drain(&mut on_two)),
        vec![vec![bob.did.clone()]]
    );
    assert_eq!(
        roster_recipients(&drain(&mut on_one)),
        vec![vec![alice.did.clone()]]
    );
    assert!(
        hub.owned_by(one).is_empty(),
        "the roster ends alice's session"
    );
}

/// A connection may not act on a session another connection owns, even
/// with the right agent.
#[tokio::test]
async fn a_request_about_another_connections_session_is_refused() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let (one, _on_one) = connect(&hub);
    let (two, _on_two) = connect(&hub);
    let alice = agent();
    let a = join(&hub, one, &alice, "owner", "a-1").await;

    for request in [
        SfuRequest::Leave(session(&alice, "owner", &a)),
        SfuRequest::RestartIce(session(&alice, "owner", &a)),
        SfuRequest::AnswerServerOffer(SfuAnswerOffer {
            session: session(&alice, "owner", &a),
            offer_id: "offer".into(),
            sdp_answer: "{}".into(),
        }),
        SfuRequest::AddIceCandidate(SfuIceCandidate {
            session: session(&alice, "owner", &a),
            candidate: "candidate".into(),
        }),
        SfuRequest::SetQualityPreference(SfuQualityPreference {
            session: session(&alice, "owner", &a),
            preference: "low".into(),
        }),
        SfuRequest::SendData(SfuSendData {
            session: session(&alice, "owner", &a),
            channel_label: "chat".into(),
            data: vec![1],
            binary: true,
        }),
    ] {
        let refused = hub.handle(two, request, open()).await.unwrap_err();
        assert!(matches!(refused, SfuError::Forbidden(_)), "{refused:?}");
    }
    let refused = hub
        .handle(
            LOCAL_CONN,
            SfuRequest::Leave(session(&alice, "owner", &a)),
            open(),
        )
        .await
        .unwrap_err();
    assert!(matches!(refused, SfuError::Forbidden(_)), "{refused:?}");
    assert_eq!(hub.owned_by(one), vec![a.clone()]);

    // The owner may.
    let left = hub
        .handle(one, SfuRequest::Leave(session(&alice, "owner", &a)), open())
        .await
        .unwrap();
    assert!(matches!(left, SfuReply::Done(true)), "{left:?}");
}

/// A session that no connection owns is no network connection's to act on:
/// the hub drops a lost connection's route before the service has left the
/// session. A mutation is refused and a leave answers that it left nothing,
/// neither reaching the service.
#[tokio::test]
async fn a_network_connection_cannot_act_on_a_session_nobody_owns() {
    let (hub, mut local) = hub(RESUME_WINDOW).await;
    let (two, _on_two) = connect(&hub);
    let (alice, bob) = (agent(), agent());
    // Alice's session is in the service and in no route, as in that gap.
    let join_alice = signed_join(&alice, &room("ownerless"), "a-1", AUDIENCE);
    let a = session_of(hub.service().handle(join_alice, open()).await.unwrap());
    let b = join(&hub, LOCAL_CONN, &bob, "ownerless", "b-1").await;
    drain(&mut local);
    let of_alice = || session(&alice, "ownerless", &a);

    for request in [
        SfuRequest::RestartIce(of_alice()),
        SfuRequest::AnswerServerOffer(SfuAnswerOffer {
            session: of_alice(),
            offer_id: "offer".into(),
            sdp_answer: "{}".into(),
        }),
        SfuRequest::AddIceCandidate(SfuIceCandidate {
            session: of_alice(),
            candidate: "candidate".into(),
        }),
        SfuRequest::SetQualityPreference(SfuQualityPreference {
            session: of_alice(),
            preference: "low".into(),
        }),
        SfuRequest::SendData(SfuSendData {
            session: of_alice(),
            channel_label: "chat".into(),
            data: vec![1],
            binary: true,
        }),
    ] {
        let refused = hub.handle(two, request, open()).await.unwrap_err();
        assert!(matches!(refused, SfuError::Forbidden(_)), "{refused:?}");
    }
    let left = hub
        .handle(two, SfuRequest::Leave(of_alice()), open())
        .await
        .unwrap();
    assert!(matches!(left, SfuReply::Done(false)), "{left:?}");

    // The executor that runs the service may, and finds the session there.
    let left = hub
        .handle(LOCAL_CONN, SfuRequest::Leave(of_alice()), open())
        .await
        .unwrap();
    assert!(matches!(left, SfuReply::Done(true)), "{left:?}");
    assert_eq!(hub.owned_by(LOCAL_CONN), vec![b]);
}

/// Another spelling of a session's id is no session: the owner check goes by
/// the id's text, so the service must not read two texts as one session.
#[tokio::test]
async fn another_spelling_of_a_session_id_reaches_no_session() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let (one, _on_one) = connect(&hub);
    let (two, _on_two) = connect(&hub);
    let alice = agent();
    let a = join(&hub, one, &alice, "spelling", "a-1").await;
    let number = a.strip_prefix('P').unwrap();

    for other in [format!("P+{number}"), format!("P0{number}")] {
        let left = hub
            .handle(
                two,
                SfuRequest::Leave(session(&alice, "spelling", &other)),
                open(),
            )
            .await
            .unwrap();
        assert!(matches!(left, SfuReply::Done(false)), "{other}: {left:?}");
    }
    // The session is still there to leave.
    let left = hub
        .handle(
            one,
            SfuRequest::Leave(session(&alice, "spelling", &a)),
            open(),
        )
        .await
        .unwrap();
    assert!(matches!(left, SfuReply::Done(true)), "{left:?}");
}

/// An agent with sessions in two rooms of one name, on two connections:
/// each connection gets the rosters of its own room only.
#[tokio::test]
async fn a_roster_reaches_the_sessions_of_its_room_instance_only() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let (one, mut on_one) = connect(&hub);
    let (two, mut on_two) = connect(&hub);
    let (three, _on_three) = connect(&hub);
    let (alice, bob) = (agent(), agent());
    join(&hub, one, &alice, "instances", "a-1").await;
    // From another device and without the first room's key: a second room
    // of the name.
    let mut second = signed_join(&alice, &room("instances"), "a-2", AUDIENCE);
    if let SfuRequest::Join(join) = &mut second {
        join.device_id = "phone".into();
    }
    hub.handle(two, second, open()).await.unwrap();
    drain(&mut on_one);
    drain(&mut on_two);

    // Bob joins the first room.
    join(&hub, three, &bob, "instances", "b-1").await;
    assert_eq!(
        roster_recipients(&drain(&mut on_one)),
        vec![vec![alice.did.clone()]]
    );
    let stray = drain(&mut on_two);
    assert!(stray.is_empty(), "{stray:?}");
}

/// A join holds only with a statement its agent signed for this service.
#[tokio::test]
async fn a_join_needs_its_agents_statement() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let (one, _on_one) = connect(&hub);
    let (alice, mallory) = (agent(), agent());

    let mut forged = signed_join(&alice, &room("statement"), "a-1", AUDIENCE);
    if let SfuRequest::Join(join) = &mut forged {
        join.proof = proof_for(&mallory, SfuAction::Join, &join.room, "a-1", AUDIENCE);
    }
    let refused = hub.handle(one, forged, open()).await.unwrap_err();
    assert!(matches!(refused, SfuError::Unauthorized(_)), "{refused:?}");

    let elsewhere = signed_join(&alice, &room("statement"), "a-1", "wss://other.example");
    let refused = hub.handle(one, elsewhere, open()).await.unwrap_err();
    assert!(matches!(refused, SfuError::Unauthorized(_)), "{refused:?}");
    assert!(hub.owned_by(one).is_empty());

    let a = join(&hub, one, &alice, "statement", "a-1").await;
    assert_eq!(hub.owned_by(one), vec![a]);
}

/// A resume with the agent's statement moves the session to the new
/// connection with the events held for it while its connection was lost.
#[tokio::test]
async fn a_resume_takes_the_session_over_with_its_held_events() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let (one, mut on_one) = connect(&hub);
    let (two, mut on_two) = connect(&hub);
    let (alice, bob, mallory) = (agent(), agent(), agent());
    let a = join(&hub, one, &alice, "resume", "a-1").await;
    drain(&mut on_one);

    hub.disconnect(one);
    let b = join(&hub, two, &bob, "resume", "b-1").await;
    drain(&mut on_two);
    assert!(
        drain(&mut on_one).is_empty(),
        "a lost connection gets nothing"
    );

    // Another agent's statement moves nothing.
    let (three, mut on_three) = connect(&hub);
    let mut stolen = signed_resume(&mallory, &room("resume"), &a, AUDIENCE);
    if let SfuRequest::Resume(resume) = &mut stolen {
        resume.session.agent_did = alice.did.clone();
    }
    let refused = hub.handle(three, stolen, open()).await.unwrap_err();
    assert!(matches!(refused, SfuError::Unauthorized(_)), "{refused:?}");
    let refused = hub
        .handle(
            three,
            signed_resume(&mallory, &room("resume"), &a, AUDIENCE),
            open(),
        )
        .await
        .unwrap_err();
    assert!(matches!(refused, SfuError::Forbidden(_)), "{refused:?}");
    assert_eq!(hub.owned_by(one), vec![a.clone()]);

    let reply = hub
        .handle(
            three,
            signed_resume(&alice, &room("resume"), &a, AUDIENCE),
            open(),
        )
        .await
        .unwrap();
    let SfuReply::Resume(resumed) = reply else {
        panic!("a resume is answered with a resume, not {reply:?}");
    };
    assert!(resumed.listed);
    assert_eq!(hub.owned_by(three), vec![a.clone()]);
    assert!(hub.owned_by(one).is_empty());

    // First the roster held from bob's join, then the resume's own.
    let mut both = vec![a.clone(), b.clone()];
    both.sort();
    assert_eq!(next_roster(&mut on_three, &alice.did).await, both);
    assert_eq!(next_roster(&mut on_three, &alice.did).await, both);

    // The new owner acts on the session; the lost one would not.
    let left = hub
        .handle(
            three,
            SfuRequest::Leave(session(&alice, "resume", &a)),
            open(),
        )
        .await
        .unwrap();
    assert!(matches!(left, SfuReply::Done(true)), "{left:?}");
}

/// A session moves when the service has listed it, not before: while the
/// resume runs, and when it ends without an answer, the old connection
/// keeps it.
#[tokio::test]
async fn a_resume_that_does_not_finish_leaves_the_session_where_it_was() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let (one, _on_one) = connect(&hub);
    let (two, _on_two) = connect(&hub);
    let alice = agent();
    let a = join(&hub, one, &alice, "unfinished", "a-1").await;

    let resume = signed_resume(&alice, &room("unfinished"), &a, AUDIENCE);
    let mut pending = Box::pin(hub.handle(two, resume, open()));
    assert!(futures::poll!(&mut pending).is_pending());
    assert_eq!(hub.owned_by(one), vec![a.clone()]);
    assert!(hub.owned_by(two).is_empty());
    drop(pending);

    assert_eq!(hub.owned_by(one), vec![a.clone()]);
    let left = hub
        .handle(
            one,
            SfuRequest::Leave(session(&alice, "unfinished", &a)),
            open(),
        )
        .await
        .unwrap();
    assert!(matches!(left, SfuReply::Done(true)), "{left:?}");
}

/// A resume that arrives while the window's end is leaving the connection's
/// other session takes its session over, and that session stays.
#[tokio::test]
async fn a_resume_during_expiry_keeps_the_session_it_takes() {
    // The window's own timer never fires here: the test ends the window.
    let (hub, _local) = hub(Duration::from_secs(3600)).await;
    let (one, _on_one) = connect(&hub);
    let (two, _on_two) = connect(&hub);
    let alice = agent();
    let a = join(&hub, one, &alice, "expiry-a", "a-1").await;
    let b = join(&hub, one, &alice, "expiry-b", "a-2").await;
    hub.disconnect(one);

    let mut expiry = Box::pin(hub.expire(one, 1));
    assert!(futures::poll!(&mut expiry).is_pending());
    // The session the expiry has not taken.
    let remaining = hub.owned_by(one);
    assert_eq!(remaining.len(), 1, "{remaining:?}");
    let (kept, name) = if remaining[0] == a {
        (a, "expiry-a")
    } else {
        (b, "expiry-b")
    };
    let resume = signed_resume(&alice, &room(name), &kept, AUDIENCE);
    let (_, reply) = tokio::join!(expiry, hub.handle(two, resume, open()));
    assert!(
        matches!(&reply, Ok(SfuReply::Resume(r)) if r.listed),
        "{reply:?}"
    );
    assert_eq!(hub.owned_by(two), vec![kept.clone()]);

    // The expiry did not leave it.
    let left = hub
        .handle(two, SfuRequest::Leave(session(&alice, name, &kept)), open())
        .await
        .unwrap();
    assert!(matches!(left, SfuReply::Done(true)), "{left:?}");
}

/// When the window ends with no resume, the hub ends the sessions of the
/// lost connection, and the others see them go.
#[tokio::test]
async fn a_lost_connection_ends_its_sessions_when_the_window_ends() {
    let (hub, _local) = hub(Duration::from_millis(200)).await;
    let (one, _on_one) = connect(&hub);
    let (two, mut on_two) = connect(&hub);
    let (alice, bob) = (agent(), agent());
    let a = join(&hub, one, &alice, "window", "a-1").await;
    let b = join(&hub, two, &bob, "window", "b-1").await;
    drain(&mut on_two);

    hub.disconnect(one);
    // The roster without alice is the signal that the window ended.
    assert_eq!(next_roster(&mut on_two, &bob.did).await, vec![b.clone()]);
    assert!(hub.owned_by(one).is_empty());

    let (three, _on_three) = connect(&hub);
    let reply = hub
        .handle(
            three,
            signed_resume(&alice, &room("window"), &a, AUDIENCE),
            open(),
        )
        .await
        .unwrap();
    assert!(
        matches!(&reply, SfuReply::Resume(r) if !r.listed),
        "{reply:?}"
    );
}

/// A network connection may not open a room ahead of a join: it is refused,
/// gets no room data, and the service holds no room afterwards.
#[tokio::test]
async fn a_network_connection_cannot_start_a_room() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let (one, _on_one) = connect(&hub);
    let refused = hub
        .handle(
            one,
            SfuRequest::StartRoom(crate::sfu::contract::SfuStartRoom {
                room: room("remote-start"),
                capacity: 8,
            }),
            open(),
        )
        .await
        .expect_err("a refusal, with no room data");
    assert!(matches!(refused, SfuError::Forbidden(_)), "{refused:?}");
    let rooms = hub
        .handle(LOCAL_CONN, SfuRequest::ListRooms, open())
        .await
        .unwrap();
    assert!(
        matches!(&rooms, SfuReply::Rooms(rooms) if rooms.is_empty()),
        "{rooms:?}"
    );
}

/// A network connection may not stop rooms or read the diagnostics, and
/// may send only so many joins at once; the local connection may.
#[tokio::test]
async fn a_network_connection_has_limits() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let (one, _on_one) = connect(&hub);
    // A room for the local connection to stop.
    hub.handle(
        LOCAL_CONN,
        SfuRequest::StartRoom(crate::sfu::contract::SfuStartRoom {
            room: room("limits"),
            capacity: 8,
        }),
        open(),
    )
    .await
    .unwrap();

    for request in [
        SfuRequest::ListRooms,
        SfuRequest::CascadeStatus,
        SfuRequest::QualityPreferences,
        SfuRequest::StopRoom(room("limits")),
    ] {
        let refused = hub.handle(one, request.clone(), open()).await.unwrap_err();
        assert!(
            matches!(refused, SfuError::Forbidden(_)),
            "{request:?}: {refused:?}"
        );
        let local = hub.handle(LOCAL_CONN, request.clone(), open()).await;
        assert!(local.is_ok(), "{request:?}: {local:?}");
    }

    // Joins signed for another service cost a token each, and are refused
    // for the statement until the burst is spent.
    let alice = agent();
    let join = || signed_join(&alice, &room("limits"), "a-1", "wss://other.example");
    for _ in 0..20 {
        let refused = hub.handle(one, join(), open()).await.unwrap_err();
        assert!(matches!(refused, SfuError::Unauthorized(_)), "{refused:?}");
    }
    let limited = hub.handle(one, join(), open()).await.unwrap_err();
    assert!(
        matches!(&limited, SfuError::Failed(why) if why.contains("Too many joins")),
        "{limited:?}"
    );
    for _ in 0..25 {
        let refused = hub.handle(LOCAL_CONN, join(), open()).await.unwrap_err();
        assert!(matches!(refused, SfuError::Unauthorized(_)), "{refused:?}");
    }
}

/// A replaced notice held for another session of the agent in the room is not
/// the resumed session's to take.
#[tokio::test]
async fn a_resume_takes_only_its_own_sessions_notices() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let (one, _on_one) = connect(&hub);
    let (two, mut on_two) = connect(&hub);
    let alice = agent();
    let a = join(&hub, one, &alice, "held", "a-1").await;
    let mut second = keyed(&hub, signed_join(&alice, &room("held"), "a-2", AUDIENCE)).await;
    if let SfuRequest::Join(join) = &mut second {
        join.device_id = "phone".into();
    }
    let b = session_of(hub.handle(one, second, open()).await.unwrap());
    hub.disconnect(one);
    let replaced = |pid: &str| {
        SfuEvent::SessionReplaced(crate::sfu::types::SfuSessionReplaced {
            target_did: alice.did.clone(),
            neighbourhood_url: room("held").neighbourhood_url,
            room_name: "held".into(),
            participant_id: pid.into(),
        })
    };
    hub.routes.route(replaced(&b));
    // The room's next roster leaves the replaced session out.
    hub.routes.route(SfuEvent::Roster {
        roster: crate::sfu::types::SfuRoomRoster {
            neighbourhood_url: room("held").neighbourhood_url,
            room_name: "held".into(),
            room_instance: hub.owner(&a).unwrap().1.instance,
            revision: u64::MAX,
            participants: vec![crate::sfu::types::SfuRosterParticipant {
                agent_did: alice.did.clone(),
                participant_id: a.clone(),
            }],
        },
        recipients: vec![alice.did.clone()],
    });

    hub.handle(
        two,
        signed_resume(&alice, &room("held"), &a, AUDIENCE),
        open(),
    )
    .await
    .unwrap();

    let got = drain(&mut on_two);
    assert!(
        !got.iter()
            .any(|event| matches!(event, SfuEvent::SessionReplaced(_))),
        "{got:?}"
    );
}

/// A move of alice's session `a` from `from` to `to` that the service has not
/// answered yet.
fn begin_move(hub: &SfuHub, from: u64, to: u64, pid: &str) {
    let session = hub.owner(pid).expect("an owned session").1;
    hub.routes.lock().moving = Some(super::Moving {
        from,
        to,
        pid: pid.into(),
        session,
        events: Vec::new(),
    });
}

/// Data that arrived while the move was open reaches the new connection once,
/// also when it claimed the agent only after the data arrived.
#[tokio::test]
async fn data_during_a_move_reaches_the_new_connection_once() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let (one, _on_one) = connect(&hub);
    let (two, mut on_two) = connect(&hub);
    let alice = agent();
    let a = join(&hub, one, &alice, "twice", "a-1").await;
    let instance = hub.owner(&a).unwrap().1.instance;
    let data = |text: &str| SfuEvent::Data {
        message: crate::sfu::types::SfuDataMessage {
            neighbourhood_url: room("twice").neighbourhood_url,
            room_name: "twice".into(),
            room_instance: instance.clone(),
            sender_did: "did:sender".into(),
            sender_participant_id: "P1".into(),
            channel_label: "chat".into(),
            binary: false,
            data: text.into(),
        },
        recipients: vec![alice.did.clone()],
    };
    begin_move(&hub, one, two, &a);
    // Before the new connection claims the agent: it does not get this.
    hub.routes.route(data("before"));
    // Alice's second session in the same room, on the new connection.
    let mut second = keyed(&hub, signed_join(&alice, &room("twice"), "a-2", AUDIENCE)).await;
    if let SfuRequest::Join(join) = &mut second {
        join.device_id = "phone".into();
    }
    hub.handle(two, second, open()).await.unwrap();
    // After: it gets this at once.
    hub.routes.route(data("after"));
    hub.finish_move(true);

    let got: Vec<String> = drain(&mut on_two)
        .into_iter()
        .filter_map(|event| match event {
            SfuEvent::Data { message, .. } => Some(message.data),
            _ => None,
        })
        .collect();
    assert_eq!(got, ["after", "before"]);
}

/// A session that ends while its move is open is not made again on the new
/// connection.
#[tokio::test]
async fn a_session_that_leaves_during_its_move_stays_gone() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let (one, _on_one) = connect(&hub);
    let (two, _on_two) = connect(&hub);
    let alice = agent();
    let a = join(&hub, one, &alice, "departed", "a-1").await;
    begin_move(&hub, one, two, &a);
    hub.handle(
        one,
        SfuRequest::Leave(session(&alice, "departed", &a)),
        open(),
    )
    .await
    .unwrap();

    hub.finish_move(true);

    assert!(hub.owned_by(two).is_empty(), "{:?}", hub.owned_by(two));
}

/// While the window's end leaves a session, a resume of another session does
/// not wait for it.
#[tokio::test]
async fn a_resume_does_not_wait_for_another_sessions_expiry() {
    // The window's own timer never fires here: the test ends the window.
    let (hub, _local) = hub(Duration::from_secs(3600)).await;
    let (one, _on_one) = connect(&hub);
    let (two, _on_two) = connect(&hub);
    let (three, _on_three) = connect(&hub);
    let (alice, bob) = (agent(), agent());
    join(&hub, one, &alice, "slow-a", "a-1").await;
    let b = join(&hub, two, &bob, "slow-b", "b-1").await;
    hub.disconnect(one);

    // The expiry stops in the middle of its leave: nothing polls it.
    let mut expiry = Box::pin(hub.expire(one, 1));
    assert!(futures::poll!(&mut expiry).is_pending());
    let resume = signed_resume(&bob, &room("slow-b"), &b, AUDIENCE);
    let reply = tokio::time::timeout(Duration::from_secs(10), hub.handle(three, resume, open()))
        .await
        .expect("the resume does not wait for the expiry");
    assert!(
        matches!(&reply, Ok(SfuReply::Resume(r)) if r.listed),
        "{reply:?}"
    );
    expiry.await;
}

/// Wait until the service of `hub` holds `count` participants.
async fn participants_become(hub: &SfuHub, count: usize) {
    let held = || async {
        let rooms = hub.service().list_rooms().await;
        rooms.iter().map(|r| r.participant_count).sum::<usize>()
    };
    tokio::time::timeout(Duration::from_secs(10), async {
        while held().await != count {
            tokio::time::sleep(Duration::from_millis(10)).await;
        }
    })
    .await
    .unwrap_or_else(|_| panic!("the service never held {count} participants"));
}

/// A stop tells every session that it ended, with a roster of the room that
/// no longer lists it: also the sessions of other executors, each on its
/// own connection.
#[tokio::test]
async fn a_stop_sends_each_agent_its_departure_roster() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let (one, mut on_one) = connect(&hub);
    let (two, mut on_two) = connect(&hub);
    let alice = agent();
    let bob = agent();
    join(&hub, one, &alice, "stopped", "a-1").await;
    join(&hub, two, &bob, "stopped", "b-1").await;
    drain(&mut on_one);
    drain(&mut on_two);

    hub.handle(LOCAL_CONN, SfuRequest::StopRoom(room("stopped")), open())
        .await
        .unwrap();

    let rosters = |events: Vec<SfuEvent>| -> Vec<_> {
        events
            .into_iter()
            .filter_map(|event| match event {
                SfuEvent::Roster { roster, recipients } => Some((roster.participants, recipients)),
                _ => None,
            })
            .collect()
    };
    assert_eq!(
        rosters(drain(&mut on_one)),
        vec![(vec![], vec![alice.did.clone()])]
    );
    assert_eq!(
        rosters(drain(&mut on_two)),
        vec![(vec![], vec![bob.did.clone()])]
    );
}

/// A stop that overtakes a leave, before the leave's roster is out, still
/// reaches every agent it ended: the first roster that leaves a session out
/// names its agent.
#[tokio::test]
async fn a_stop_that_overtakes_a_leave_reaches_every_departed_agent() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let (one, mut on_one) = connect(&hub);
    let (two, mut on_two) = connect(&hub);
    let (three, mut on_three) = connect(&hub);
    let alice = agent();
    let bob = agent();
    let carol = agent();
    let a = join(&hub, one, &alice, "overlap", "a-1").await;
    join(&hub, two, &bob, "overlap", "b-1").await;
    join(&hub, three, &carol, "overlap", "c-1").await;
    drain(&mut on_one);
    drain(&mut on_two);
    drain(&mut on_three);

    let held = hub.service().hold_rosters().await;
    let leaving = {
        let hub = hub.clone();
        let leave = SfuRequest::Leave(session(&alice, "overlap", &a));
        tokio::spawn(async move { hub.handle(one, leave, open()).await })
    };
    participants_become(&hub, 2).await;
    let stopping = {
        let hub = hub.clone();
        let stop = SfuRequest::StopRoom(room("overlap"));
        tokio::spawn(async move { hub.handle(LOCAL_CONN, stop, open()).await })
    };
    participants_become(&hub, 0).await;
    drop(held);
    leaving.await.unwrap().unwrap();
    stopping.await.unwrap().unwrap();

    for (who, events) in [
        (&alice, &mut on_one),
        (&bob, &mut on_two),
        (&carol, &mut on_three),
    ] {
        let told = roster_recipients(&drain(events))
            .iter()
            .any(|recipients| recipients.contains(&who.did));
        assert!(told, "an agent got no roster of its departure");
    }
    for conn in [one, two, three] {
        assert!(hub.owned_by(conn).is_empty(), "{:?}", hub.owned_by(conn));
    }
}

/// A stop whose caller goes away still ends what it stopped: the departure
/// roster goes out and the routes end.
#[tokio::test]
async fn a_cancelled_stop_still_tells_its_agents() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let (one, mut on_one) = connect(&hub);
    let alice = agent();
    join(&hub, one, &alice, "cancelled", "a-1").await;
    drain(&mut on_one);

    let held = hub.service().hold_rosters().await;
    let stopping = {
        let hub = hub.clone();
        let stop = SfuRequest::StopRoom(room("cancelled"));
        tokio::spawn(async move { hub.handle(LOCAL_CONN, stop, open()).await })
    };
    participants_become(&hub, 0).await;
    stopping.abort();
    assert!(stopping.await.unwrap_err().is_cancelled());
    drop(held);

    let left = tokio::time::timeout(
        Duration::from_secs(10),
        next_roster(&mut on_one, &alice.did),
    )
    .await
    .expect("the stopped session gets its departure roster");
    assert!(left.is_empty(), "{left:?}");
    assert!(hub.owned_by(one).is_empty(), "{:?}", hub.owned_by(one));
}

/// A join that a stop overtook fails, and leaves the connection with no
/// session of the stopped room.
#[tokio::test]
async fn a_join_that_a_stop_overtook_leaves_no_session() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let (one, _on_one) = connect(&hub);
    let alice = agent();
    let request = keyed(
        &hub,
        signed_join(&alice, &room("overtaken"), "a-1", AUDIENCE),
    )
    .await;

    // The join has its participant and waits to publish its roster.
    let held = hub.service().hold_rosters().await;
    let joining = {
        let hub = hub.clone();
        tokio::spawn(async move { hub.handle(one, request, open()).await })
    };
    participants_become(&hub, 1).await;
    let stopping = {
        let hub = hub.clone();
        let stop = SfuRequest::StopRoom(room("overtaken"));
        tokio::spawn(async move { hub.handle(LOCAL_CONN, stop, open()).await })
    };
    participants_become(&hub, 0).await;
    drop(held);

    stopping.await.unwrap().unwrap();
    let joined = joining.await.unwrap();
    assert!(matches!(joined, Err(SfuError::Failed(_))), "{joined:?}");
    assert!(hub.owned_by(one).is_empty(), "{:?}", hub.owned_by(one));
}

/// A leave that does not finish does not hold the end of the window: the
/// other sessions end too, and a session that is ending takes no resume.
#[tokio::test]
async fn a_leave_that_does_not_finish_does_not_hold_the_expiry() {
    // The window's own timer never fires here: the test ends the window.
    let (hub, _local) = hub(Duration::from_secs(3600)).await;
    let (one, _on_one) = connect(&hub);
    let (two, _on_two) = connect(&hub);
    let alice = agent();
    let a = join(&hub, one, &alice, "stuck-a", "a-1").await;
    join(&hub, one, &alice, "stuck-b", "a-2").await;
    hub.disconnect(one);

    // A leave ends after its roster is published.
    let held = hub.service().hold_rosters().await;
    let expired = tokio::time::timeout(Duration::from_secs(30), hub.expire(one, 1))
        .await
        .expect("the expiry ends while its leaves do not");
    // Neither session is reported as ended while its leave runs.
    assert_eq!(expired, Expired { ended: 0, slow: 2 });
    participants_become(&hub, 0).await;
    let resume = signed_resume(&alice, &room("stuck-a"), &a, AUDIENCE);
    let reply = hub.handle(two, resume, open()).await.unwrap();
    assert!(
        matches!(&reply, SfuReply::Resume(r) if !r.listed),
        "{reply:?}"
    );
    drop(held);
}

/// `agent`'s join of `room_name` with key `key` on `conn`, paused after its
/// route is installed and before the hub asks whether its session still
/// exists. Returns the join's task and the signal that lets it go on.
async fn paused_join(
    hub: &Arc<SfuHub>,
    conn: u64,
    agent: &Arc<TestSigner>,
    room_name: &str,
    key: &str,
) -> (
    tokio::task::JoinHandle<crate::sfu::contract::SfuResult>,
    tokio::sync::oneshot::Sender<()>,
) {
    let request = keyed(hub, signed_join(agent, &room(room_name), key, AUDIENCE)).await;
    paused_request(hub, conn, request).await
}

/// `request` on `conn`, paused as `paused_join` pauses a join. Fails the test
/// when the request ends before the pause, or never gets there.
async fn paused_request(
    hub: &Arc<SfuHub>,
    conn: u64,
    request: SfuRequest,
) -> (
    tokio::task::JoinHandle<crate::sfu::contract::SfuResult>,
    tokio::sync::oneshot::Sender<()>,
) {
    let (installed_tx, installed) = tokio::sync::oneshot::channel();
    let (go, go_rx) = tokio::sync::oneshot::channel();
    *hub.before_join_check.lock().unwrap() = Some((installed_tx, go_rx));
    let mut task = {
        let hub = hub.clone();
        tokio::spawn(async move { hub.handle(conn, request, open()).await })
    };
    // A join that ends before the barrier fails the test with its result.
    let reached = tokio::time::timeout(Duration::from_secs(30), async {
        tokio::select! {
            reached = installed => reached.map_err(|_| "the barrier was dropped".to_string()),
            ended = &mut task => Err(format!("the join ended before its check: {ended:?}")),
        }
    })
    .await;
    match reached {
        Ok(Ok(())) => {}
        Ok(Err(why)) => panic!("{why}"),
        Err(_) => panic!("the join neither reached its check nor ended"),
    }
    (task, go)
}

/// A join whose session a later join of the same device replaced before the
/// hub's check is told it was replaced, however many joins came after.
#[tokio::test]
async fn a_join_replaced_before_its_check_says_replaced() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let alice = agent();
    let (task, go) = paused_join(&hub, LOCAL_CONN, &alice, "swap", "k1").await;
    join(&hub, LOCAL_CONN, &alice, "swap", "k2").await;
    go.send(()).unwrap();
    let result = task.await.unwrap();
    assert!(matches!(result, Err(SfuError::Replaced(_))), "{result:?}");
}

#[tokio::test]
async fn a_join_replaced_beyond_the_kept_keys_still_says_replaced() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let alice = agent();
    let (task, go) = paused_join(&hub, LOCAL_CONN, &alice, "swarm", "k0").await;
    let mut last = String::new();
    for n in 1..=crate::sfu::room::MAX_SUPERSEDED_KEYS + 1 {
        last = join(&hub, LOCAL_CONN, &alice, "swarm", &format!("k{n}")).await;
    }
    // The device's last session goes too: no session of it is left to tell.
    hub.handle(
        LOCAL_CONN,
        SfuRequest::Leave(session(&alice, "swarm", &last)),
        open(),
    )
    .await
    .unwrap();
    go.send(()).unwrap();
    let result = task.await.unwrap();
    assert!(matches!(result, Err(SfuError::Replaced(_))), "{result:?}");
}

/// A stop ends the session; a fresh join of the same device that opens the
/// room again did not replace it.
#[tokio::test]
async fn a_join_ended_by_a_stop_and_a_fresh_join_says_failed() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let alice = agent();
    let (task, go) = paused_join(&hub, LOCAL_CONN, &alice, "reopen", "k1").await;
    hub.handle(LOCAL_CONN, SfuRequest::StopRoom(room("reopen")), open())
        .await
        .unwrap();
    join(&hub, LOCAL_CONN, &alice, "reopen", "k2").await;
    go.send(()).unwrap();
    let result = task.await.unwrap();
    assert!(matches!(result, Err(SfuError::Failed(_))), "{result:?}");
}

/// A leave ends the session; a fresh join of the same device into the room
/// that survives did not replace it.
#[tokio::test]
async fn a_join_ended_by_a_leave_and_a_fresh_join_says_failed() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let (alice, bob) = (agent(), agent());
    join(&hub, LOCAL_CONN, &bob, "regroup", "b").await;
    let (task, go) = paused_join(&hub, LOCAL_CONN, &alice, "regroup", "k1").await;
    // The session of the paused join is in its room: find it by its roster.
    let rooms = hub.service().list_rooms().await;
    assert_eq!(rooms.iter().map(|r| r.participant_count).sum::<usize>(), 2);
    let pid = hub
        .routes
        .lock()
        .conns
        .get(&LOCAL_CONN)
        .unwrap()
        .sessions
        .iter()
        .find(|(_, owned)| owned.agent_did == alice.did)
        .map(|(pid, _)| pid.clone())
        .expect("the paused join's route");
    hub.handle(
        LOCAL_CONN,
        SfuRequest::Leave(session(&alice, "regroup", &pid)),
        open(),
    )
    .await
    .unwrap();
    join(&hub, LOCAL_CONN, &alice, "regroup", "k2").await;
    go.send(()).unwrap();
    let result = task.await.unwrap();
    assert!(matches!(result, Err(SfuError::Failed(_))), "{result:?}");
}

/// Nothing happens in the window: the join is answered.
#[tokio::test]
async fn a_join_whose_session_stays_is_answered() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let alice = agent();
    let (task, go) = paused_join(&hub, LOCAL_CONN, &alice, "steady", "k1").await;
    go.send(()).unwrap();
    let result = task.await.unwrap();
    assert!(matches!(result, Ok(SfuReply::Session(_))), "{result:?}");
}

/// A join that ends before the pause fails the test with the join's result,
/// instead of leaving it to wait for a signal that never comes.
#[tokio::test]
#[should_panic(expected = "the join ended before its check")]
async fn a_paused_join_that_ends_early_fails_the_test() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let alice = agent();
    let elsewhere = signed_join(&alice, &room("early"), "k1", "wss://other.example");
    let request = keyed(&hub, elsewhere).await;
    paused_request(&hub, LOCAL_CONN, request).await;
}

/// Joins of one claim that overlap, so that the claim is never without a join
/// in flight, keep only the replacements that a join in flight can still
/// need: one that settles lets go of the replacements older than the joins
/// that remain.
#[tokio::test]
async fn overlapping_joins_keep_only_the_replacements_they_can_need() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let alice = agent();
    let claim = (room("overlap"), alice.did.clone());
    let recorded = || {
        hub.routes
            .lock()
            .conns
            .get(&LOCAL_CONN)
            .unwrap()
            .pending
            .get(&claim)
            .map_or(0, |pending| pending.replaced.len())
    };
    // `first` is in flight when `c1` replaces it.
    let (first, go_first) = paused_join(&hub, LOCAL_CONN, &alice, "overlap", "k1").await;
    join(&hub, LOCAL_CONN, &alice, "overlap", "c1").await;
    assert_eq!(recorded(), 1);
    // `second` starts after that replacement and replaces `c1`; `c2` then
    // replaces `second`.
    let (second, go_second) = paused_join(&hub, LOCAL_CONN, &alice, "overlap", "k2").await;
    join(&hub, LOCAL_CONN, &alice, "overlap", "c2").await;
    // The replacement of `c1` is kept by no join: `c1`'s join has settled.
    assert_eq!(recorded(), 2);
    // `first` settles while `second` is in flight, so the claim never has no
    // join in flight; the replacement of `first` is no use to `second`.
    go_first.send(()).unwrap();
    let result = first.await.unwrap();
    assert!(matches!(result, Err(SfuError::Replaced(_))), "{result:?}");
    assert_eq!(recorded(), 1);
    go_second.send(()).unwrap();
    let result = second.await.unwrap();
    assert!(matches!(result, Err(SfuError::Replaced(_))), "{result:?}");
    assert_eq!(recorded(), 0);
}

/// A join that still waits for the service keeps no replacement of a session
/// that has a route (that session is another join's), only those of sessions
/// without one, of which its own may be one.
#[tokio::test]
async fn a_join_waiting_for_the_service_keeps_only_replacements_of_unrouted_sessions() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let alice = agent();
    let claim = (room("waiting"), alice.did.clone());
    let recorded = || {
        hub.routes
            .lock()
            .conns
            .get(&LOCAL_CONN)
            .unwrap()
            .pending
            .get(&claim)
            .map_or(0, |pending| pending.replaced.len())
    };
    // A join of the claim that the service has not answered yet.
    let start = hub.pend(LOCAL_CONN, &claim);
    for n in 1..=50 {
        join(&hub, LOCAL_CONN, &alice, "waiting", &format!("k{n}")).await;
    }
    assert_eq!(recorded(), 0);
    // A session the service made and no route holds yet, as the waiting
    // join's own would be: its replacement is kept.
    let unrouted = signed_join(&alice, &room("waiting"), "unrouted", AUDIENCE);
    hub.service().handle(unrouted, open()).await.unwrap();
    join(&hub, LOCAL_CONN, &alice, "waiting", "k51").await;
    assert_eq!(recorded(), 1);
    hub.settle(LOCAL_CONN, &claim, start);
    assert_eq!(recorded(), 0);
}

/// While one join waits for the service, each later join of its device is
/// replaced by the next before the service answers it, and then settles. The
/// replaced join still finds its replacement, and a settled join's record
/// goes with it, so the record does not grow with the chain.
#[tokio::test]
async fn a_chain_of_joins_replaced_before_their_answers_leaves_no_records() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let alice = agent();
    let claim = (room("chain"), alice.did.clone());
    let replaced = || {
        hub.routes
            .lock()
            .conns
            .get(&LOCAL_CONN)
            .unwrap()
            .pending
            .get(&claim)
            .map_or(Vec::new(), |pending| {
                pending
                    .replaced
                    .iter()
                    .map(|(_, pid)| pid.clone())
                    .collect::<Vec<_>>()
            })
    };
    // Join A waits for the service throughout.
    let a = hub.pend(LOCAL_CONN, &claim);
    let mut previous: Option<(u64, crate::sfu::contract::SfuJoined)> = None;
    for n in 1..=50 {
        // Join B starts; the service makes its session, which replaces the
        // previous join's session before that join has its answer.
        let b = hub.pend(LOCAL_CONN, &claim);
        let request = keyed(
            &hub,
            signed_join(&alice, &room("chain"), &format!("b{n}"), AUDIENCE),
        )
        .await;
        let SfuReply::Session(joined) = hub.service().handle(request, open()).await.unwrap() else {
            panic!("a session");
        };
        if let Some((start, settled)) = previous.take() {
            let pid = settled.session.participant_id.clone();
            hub.own_join(
                LOCAL_CONN,
                &claim,
                start,
                &pid,
                settled.session.room_instance,
            );
            assert!(
                replaced().contains(&pid),
                "the replaced join {n} answers Replaced"
            );
            hub.routes
                .lock()
                .conns
                .get_mut(&LOCAL_CONN)
                .unwrap()
                .sessions
                .remove(&pid);
            hub.settle(LOCAL_CONN, &claim, start);
            assert!(replaced().len() <= 1, "after {n}: {:?}", replaced());
        }
        previous = Some((b, joined));
    }
    hub.settle(LOCAL_CONN, &claim, a);
}

/// A join that stays in flight while many later joins of its device replace
/// one another keeps only the replacement of its own session.
#[tokio::test]
async fn a_join_in_flight_keeps_only_its_own_replacement() {
    let (hub, _local) = hub(RESUME_WINDOW).await;
    let alice = agent();
    let claim = (room("churn"), alice.did.clone());
    let recorded = || {
        hub.routes
            .lock()
            .conns
            .get(&LOCAL_CONN)
            .unwrap()
            .pending
            .get(&claim)
            .map_or(0, |pending| pending.replaced.len())
    };
    let (task, go) = paused_join(&hub, LOCAL_CONN, &alice, "churn", "k0").await;
    for n in 1..=50 {
        join(&hub, LOCAL_CONN, &alice, "churn", &format!("k{n}")).await;
        assert_eq!(recorded(), 1, "after {n} replacements");
    }
    go.send(()).unwrap();
    let result = task.await.unwrap();
    assert!(matches!(result, Err(SfuError::Replaced(_))), "{result:?}");
    assert_eq!(recorded(), 0);
}
