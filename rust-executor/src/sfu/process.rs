//! The SFU service in a process of its own (`--sfu-process`).
//!
//! The executor starts `ad4m-executor sfu-worker` as a child process. The
//! child runs the whole service side of the contract ([`SfuHub`] and its
//! service):
//! rooms, sessions, capacity, rosters, the media loop with its UDP socket,
//! simulcast and the cascade with its gossip transport. The executor keeps
//! its side: RPC auth, the call policy, ICE credentials and the delivery of
//! events to its clients. Clients see no difference: they signal through the
//! executor's RPC and send media to the address the answer names, which is
//! the child's socket.
//!
//! The executor reaches the child through an [`SfuLink`] whose stream is the
//! child's stdin and stdout, one message of [`super::link`] per line. First
//! the executor writes [`ToService::Start`] with the [`SfuServiceConfig`].
//! The child binds and probes its socket, starts the service and answers
//! [`FromService::Started`] with its node status, or with the reason it
//! could not start. Then the requests, replies and events cross as on every
//! link.
//!
//! The executor is the hub's [`LOCAL_CONN`]. When the config has a listener,
//! the child also serves other executors on it. The join gate
//! ([`super::contract::SfuJoinGate`]) does not cross: the executor asks it
//! before it sends a join and again when the reply comes, and leaves the new
//! session when it no longer holds (see [`super::client::SfuClient`]).
//!
//! The child stops when its stdin closes, so it never outlives the executor.
//! The reader of its stdout owns the process: it kills and reaps the child
//! when stdout ends and when the link drops the stream.
//! When the child ends, the link starts a new child, after a pause that
//! grows while children end soon after their start ([`BACKOFF`]), and
//! resumes the sessions of the old one. The new child knows none of them,
//! so each is lost as [`super::link`] says.

use std::future::Future;
use std::pin::Pin;
use std::sync::Arc;
use std::time::Duration;

use log::{error, info, warn};
use serde::Serialize;
use tokio::io::{AsyncBufRead, AsyncBufReadExt, AsyncRead, AsyncWrite, AsyncWriteExt, BufReader};
use tokio::sync::mpsc;

use super::client::SfuSessions;
use super::contract::{SfuError, SfuEventSink};
use super::hub::{SfuHub, LOCAL_CONN};
use super::link::{
    event_sink, serve_message, unreadable, Backoff, FromService, Opener, Outbox, SfuLink,
    SfuStream, ToService,
};
use super::service::SfuServiceConfig;

/// The hidden `ad4m-executor` subcommand that runs [`run_worker`].
pub const WORKER_SUBCOMMAND: &str = "sfu-worker";

/// How long the child may take to read the start message, bind, probe and
/// start before the executor gives up on it.
const READY_TIMEOUT: Duration = Duration::from_secs(30);
/// The pauses before a new child starts.
const BACKOFF: Backoff = Backoff {
    first: Duration::from_secs(1),
    max: Duration::from_secs(30),
};

fn io_error(message: impl Into<String>) -> std::io::Error {
    std::io::Error::other(message.into())
}

async fn write_line<W: AsyncWrite + Unpin, T: Serialize>(
    out: &mut W,
    message: &T,
) -> std::io::Result<()> {
    let mut line = serde_json::to_vec(message).map_err(|e| io_error(e.to_string()))?;
    line.push(b'\n');
    out.write_all(&line).await?;
    out.flush().await
}

/// The next line without its line end, or `None` at the end of the stream.
/// The bytes need not be UTF-8: a line that is not JSON is the reader's
/// problem, not the stream's.
async fn read_line<R: AsyncBufRead + Unpin>(input: &mut R) -> std::io::Result<Option<Vec<u8>>> {
    let mut line = Vec::new();
    if input.read_until(b'\n', &mut line).await? == 0 {
        return Ok(None);
    }
    while matches!(line.last(), Some(b'\n' | b'\r')) {
        line.pop();
    }
    Ok(Some(line))
}

/// Write every message `rx` yields to `out`, one per line, until either side
/// closes. Dropping the writer closes `out`.
fn spawn_writer<W, T>(mut out: W, mut rx: mpsc::UnboundedReceiver<T>)
where
    W: AsyncWrite + Unpin + Send + 'static,
    T: Serialize + Send + Sync + 'static,
{
    tokio::spawn(async move {
        while let Some(message) = rx.recv().await {
            if let Err(e) = write_line(&mut out, &message).await {
                warn!("SFU service process link: write failed: {}", e);
                break;
            }
        }
    });
}

// ── The child ──────────────────────────────────────────────────────────────

/// `ad4m-executor sfu-worker`: run the SFU service on stdin and stdout until
/// stdin closes. Logs go to stderr, which the child shares with the executor.
pub async fn run_worker() -> std::io::Result<()> {
    let _ = env_logger::Builder::new()
        .parse_default_env()
        .format(|buf, record| {
            use std::io::Write;
            writeln!(
                buf,
                "[sfu-worker {} {}] {}",
                record.level(),
                record.target(),
                record.args()
            )
        })
        .try_init();
    // The listener serves TLS with the same provider as the executor.
    let _ = rustls::crypto::aws_lc_rs::default_provider().install_default();
    serve(tokio::io::stdin(), tokio::io::stdout()).await
}

/// Run the service for the executor at the other end of `input` and
/// `output`, until `input` ends.
pub(crate) async fn serve<R, W>(input: R, output: W) -> std::io::Result<()>
where
    R: AsyncRead + Unpin,
    W: AsyncWrite + Unpin + Send + 'static,
{
    // No limit: the peer is the executor that started this process.
    let (out, messages) = Outbox::new(usize::MAX);
    spawn_writer(output, messages);
    let refuse = |reason: String| {
        out.send(FromService::Started {
            result: Err(reason.clone()),
        });
        Err(io_error(reason))
    };
    let mut input = BufReader::new(input);
    let config = match read_line(&mut input).await? {
        None => return Err(io_error("stdin closed before the start message")),
        Some(line) => match serde_json::from_slice::<ToService>(&line) {
            Ok(ToService::Start { config }) => config,
            Ok(other) => return refuse(format!("the first message is not a start: {other:?}")),
            Err(e) => {
                return refuse(format!(
                    "the start message is not readable: {}",
                    unreadable(&e)
                ))
            }
        },
    };

    let hub = match SfuHub::launch(config, event_sink(&out)).await {
        Ok(hub) => hub,
        Err(e) => return refuse(e),
    };
    let status = hub.service().node_status();
    info!(
        "SFU service process {} serves media on {}",
        std::process::id(),
        status.bind_address
    );
    out.send(FromService::Started { result: Ok(status) });

    while let Some(line) = read_line(&mut input).await? {
        serve_message(&hub, LOCAL_CONN, &line, &out);
    }
    hub.service().shutdown().await;
    info!("SFU service process {} stopping", std::process::id());
    Ok(())
}

// ── The executor's side ────────────────────────────────────────────────────

/// The pipes of one child: the executor reads `reader` and writes `writer`.
/// `child` is killed when it is dropped.
pub(crate) struct ChildIo {
    pub reader: Box<dyn AsyncRead + Unpin + Send>,
    pub writer: Box<dyn AsyncWrite + Unpin + Send>,
    pub child: Option<tokio::process::Child>,
}

/// Starts a child.
pub(crate) type Spawner =
    Arc<dyn Fn() -> Pin<Box<dyn Future<Output = std::io::Result<ChildIo>> + Send>> + Send + Sync>;

/// Start `ad4m-executor sfu-worker` with piped stdin and stdout.
async fn spawn_worker() -> std::io::Result<ChildIo> {
    let exe = std::env::current_exe()?;
    let mut child = tokio::process::Command::new(&exe)
        .arg(WORKER_SUBCOMMAND)
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::inherit())
        .kill_on_drop(true)
        .spawn()
        .map_err(|e| {
            io_error(format!(
                "could not start {} {}: {}",
                exe.display(),
                WORKER_SUBCOMMAND,
                e
            ))
        })?;
    let stdin = child.stdin.take().ok_or_else(|| io_error("no stdin"))?;
    let stdout = child.stdout.take().ok_or_else(|| io_error("no stdout"))?;
    Ok(ChildIo {
        reader: Box::new(stdout),
        writer: Box::new(stdin),
        child: Some(child),
    })
}

/// Start the first child with `config` and link the executor to it, with
/// its events going to `events`. Fails when the first child does not start;
/// the link starts a new child each time one ends.
pub(crate) async fn link(
    config: SfuServiceConfig,
    service: &str,
    events: SfuEventSink,
    sessions: Arc<SfuSessions>,
) -> Result<Arc<SfuLink>, String> {
    link_with(
        config,
        service,
        events,
        sessions,
        Arc::new(|| Box::pin(spawn_worker())),
        BACKOFF,
    )
    .await
}

/// [`link`] with children from `spawner`.
pub(crate) async fn link_with(
    config: SfuServiceConfig,
    service: &str,
    events: SfuEventSink,
    sessions: Arc<SfuSessions>,
    spawner: Spawner,
    backoff: Backoff,
) -> Result<Arc<SfuLink>, String> {
    let link = SfuLink::new(
        service,
        opener(config, spawner),
        events,
        sessions,
        true,
        backoff,
    );
    link.open_now().await.map_err(|e| e.message().to_string())?;
    Ok(link)
}

/// Starts a child from `spawner` with `config`, and frames its stdin and
/// stdout as lines. A child that does not start is
/// [`SfuError::Unreachable`], with the reason.
fn opener(config: SfuServiceConfig, spawner: Spawner) -> Opener {
    Arc::new(move || {
        let (config, spawner) = (config.clone(), spawner.clone());
        Box::pin(async move {
            let not_started = |why: String| SfuError::Unreachable(why);
            let ChildIo {
                reader,
                mut writer,
                child,
            } = spawner().await.map_err(|e| {
                not_started(format!("Could not start the SFU service process: {e}"))
            })?;
            let pid = child.as_ref().and_then(|child| child.id());
            let mut reader = BufReader::new(reader);
            // One deadline for the start message and its answer: a child that
            // does not read its stdin blocks the write once the pipe is full.
            // Returning drops the pipes and the child, which kills it.
            let first = tokio::time::timeout(READY_TIMEOUT, async {
                write_line(&mut writer, &ToService::Start { config }).await?;
                read_line(&mut reader).await
            })
            .await
            .map_err(|_| not_started("The SFU service process did not start in time".into()))?
            .map_err(|e| not_started(format!("The SFU service process did not start: {e}")))?
            .ok_or_else(|| not_started("The SFU service process ended before it started".into()))?;
            let status = match serde_json::from_slice::<FromService>(&first) {
                Ok(FromService::Started { result: Ok(status) }) => status,
                Ok(FromService::Started { result: Err(e) }) => return Err(not_started(e)),
                Ok(other) => {
                    return Err(not_started(format!(
                        "The SFU service process answered its start with {other:?}"
                    )))
                }
                Err(e) => {
                    return Err(not_started(format!(
                        "The SFU service process answered its start with an unreadable line: {}",
                        unreadable(&e)
                    )))
                }
            };
            info!(
                "SFU: the service runs in process {:?} and serves media on {}",
                pid, status.bind_address
            );

            let (to_service, outgoing) = mpsc::unbounded_channel::<ToService>();
            spawn_writer(writer, outgoing);
            let (incoming, from_service) = mpsc::unbounded_channel::<FromService>();
            tokio::spawn(async move {
                loop {
                    // A retired stream is one nobody reads: the child may
                    // write nothing more and never close its stdout. The
                    // half of a line a cancelled read held is not needed.
                    let read = tokio::select! {
                        _ = incoming.closed() => break,
                        read = read_line(&mut reader) => read,
                    };
                    let line = match read {
                        Ok(Some(line)) => line,
                        Ok(None) => break,
                        Err(e) => {
                            warn!("SFU service process link: read failed: {}", e);
                            break;
                        }
                    };
                    match serde_json::from_slice::<FromService>(&line) {
                        Ok(message) => {
                            if incoming.send(message).is_err() {
                                break;
                            }
                        }
                        Err(e) => warn!(
                            "SFU service process link: unreadable message: {}",
                            unreadable(&e)
                        ),
                    }
                }
                if let Some(mut child) = child {
                    // Its stdout closed or the link dropped the stream: end the
                    // process and reap it.
                    let _ = child.start_kill();
                    match child.wait().await {
                        Ok(status) => error!("SFU: the service process {pid:?} ended ({status})"),
                        Err(e) => error!("SFU: the service process {pid:?} ended: {e}"),
                    }
                }
            });
            Ok(SfuStream {
                to_service,
                from_service,
            })
        })
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::signatures::TestSigner;
    use crate::sfu::contract::{
        SfuEvent, SfuNodeStatus, SfuReply, SfuRequest, SfuRoomRef, SfuSessionRef,
    };
    use crate::sfu::statement::tests::signer_of;
    use crate::sfu::statement::{now_ms, SfuAction, SfuStatement, LOCAL_AUDIENCE};
    use crate::sfu::types::{
        SfuResumeResult, SfuResumeRoster, SfuRoomRoster, SfuRosterParticipant,
    };
    use std::collections::{HashMap, VecDeque};
    use std::sync::atomic::{AtomicBool, Ordering};
    use std::sync::Mutex as StdMutex;
    use tokio::io::{DuplexStream, ReadHalf, WriteHalf};

    /// The pauses before a new child starts, short for the tests.
    const TEST_BACKOFF: Backoff = Backoff {
        first: Duration::from_millis(10),
        max: Duration::from_millis(10),
    };

    /// A link to children from `spawner`, with its events going to `events`
    /// and its sessions in `sessions`.
    async fn start(
        spawner: Spawner,
        events: SfuEventSink,
        sessions: Arc<SfuSessions>,
    ) -> Result<Arc<SfuLink>, String> {
        link_with(
            SfuServiceConfig::default(),
            LOCAL_AUDIENCE,
            events,
            sessions,
            spawner,
            TEST_BACKOFF,
        )
        .await
    }

    /// Events the sink got, in order.
    fn event_channel() -> (SfuEventSink, mpsc::UnboundedReceiver<SfuEvent>) {
        let (tx, rx) = mpsc::unbounded_channel();
        (
            Arc::new(move |event| {
                let _ = tx.send(event);
            }),
            rx,
        )
    }

    /// A spawner that hands out `children` in order, and fails once none is left.
    fn spawner_of(children: Vec<ChildIo>) -> Spawner {
        let children = Arc::new(StdMutex::new(VecDeque::from(children)));
        Arc::new(move || {
            let next = children.lock().unwrap().pop_front();
            Box::pin(async move { next.ok_or_else(|| io_error("no child left")) })
        })
    }

    /// A child on in-memory pipes that runs [`serve`], as `sfu-worker` does.
    fn serving_child() -> ChildIo {
        let (executor_end, child_end) = tokio::io::duplex(1 << 16);
        let (child_in, child_out) = tokio::io::split(child_end);
        tokio::spawn(async move { serve(child_in, child_out).await });
        let (reader, writer) = tokio::io::split(executor_end);
        ChildIo {
            reader: Box::new(reader),
            writer: Box::new(writer),
            child: None,
        }
    }

    /// The child's end of in-memory pipes, played by the test.
    struct FakeChild {
        input: BufReader<ReadHalf<DuplexStream>>,
        output: WriteHalf<DuplexStream>,
    }

    impl FakeChild {
        async fn next(&mut self) -> ToService {
            let line = read_line(&mut self.input)
                .await
                .unwrap()
                .expect("the executor closed the child's stdin");
            serde_json::from_slice(&line).unwrap()
        }

        async fn send(&mut self, message: &FromService) {
            write_line(&mut self.output, message).await.unwrap();
        }

        async fn send_raw(&mut self, raw: &[u8]) {
            self.output.write_all(raw).await.unwrap();
        }

        /// Read the start message and answer it.
        async fn start(&mut self) {
            assert!(matches!(self.next().await, ToService::Start { .. }));
            self.send(&FromService::Started {
                result: Ok(status()),
            })
            .await;
        }

        /// The next request, with its id.
        async fn request(&mut self) -> (u64, SfuRequest) {
            match self.next().await {
                ToService::Request { id, request } => (id, request),
                other => panic!("expected a request, got {other:?}"),
            }
        }
    }

    fn fake_child() -> (ChildIo, FakeChild) {
        let (executor_end, child_end) = tokio::io::duplex(1 << 16);
        let (child_in, child_out) = tokio::io::split(child_end);
        let (reader, writer) = tokio::io::split(executor_end);
        (
            ChildIo {
                reader: Box::new(reader),
                writer: Box::new(writer),
                child: None,
            },
            FakeChild {
                input: BufReader::new(child_in),
                output: child_out,
            },
        )
    }

    /// The parser's own message quotes the line, which can hold a room key:
    /// the error of a start does not.
    #[tokio::test]
    async fn an_unreadable_start_answer_is_reported_without_quoting_it() {
        let (io, mut child) = fake_child();
        let (events, _seen) = event_channel();
        let answer = async {
            assert!(matches!(child.next().await, ToService::Start { .. }));
            child.send_raw(b"\"a-room-key\"\n").await;
        };
        let (started, ()) = tokio::join!(
            start(spawner_of(vec![io]), events, SfuSessions::new()),
            answer
        );
        let why = started.err().expect("the child did not start");
        assert!(why.contains("unreadable line"), "{why}");
        assert!(!why.contains("a-room-key"), "{why}");
    }

    /// A stream that the link gives up takes its child process with it, also
    /// while the child's stdout stays open.
    #[cfg(unix)]
    #[tokio::test]
    async fn a_retired_stream_ends_and_reaps_its_child() {
        let (mut io, mut child) = fake_child();
        let process = tokio::process::Command::new("sleep")
            .arg("600")
            .kill_on_drop(true)
            .spawn()
            .unwrap();
        let pid = process.id().unwrap() as libc::pid_t;
        io.child = Some(process);
        let (events, _seen) = event_channel();
        let (link, ()) = tokio::join!(
            start(spawner_of(vec![io]), events, SfuSessions::new()),
            child.start()
        );
        let link = link.unwrap();

        link.retire_now();

        // A process that ended and was not waited for still takes signal 0.
        let gone = || unsafe { libc::kill(pid, 0) } != 0;
        tokio::time::timeout(Duration::from_secs(10), async {
            while !gone() {
                tokio::time::sleep(Duration::from_millis(20)).await;
            }
        })
        .await
        .expect("the child is killed and reaped");
    }

    /// A child that never reads its stdin cannot hold the start: one deadline
    /// covers the start message and its answer, and the child's pipes close.
    #[tokio::test(start_paused = true)]
    async fn a_child_that_does_not_read_the_start_message_does_not_hold_the_start() {
        // A pipe smaller than the start message, as a full pipe buffer is.
        let (executor_end, mut child_end) = tokio::io::duplex(16);
        let (reader, writer) = tokio::io::split(executor_end);
        let io = ChildIo {
            reader: Box::new(reader),
            writer: Box::new(writer),
            child: None,
        };
        let (events, _seen) = event_channel();
        let started = tokio::time::timeout(
            READY_TIMEOUT * 2,
            start(spawner_of(vec![io]), events, SfuSessions::new()),
        )
        .await
        .expect("the start ends at its deadline");
        let why = started.err().expect("the child did not start");
        assert!(why.contains("did not start in time"), "{why}");
        // The executor let go of the pipes: the stream ends.
        let mut written = Vec::new();
        tokio::io::AsyncReadExt::read_to_end(&mut child_end, &mut written)
            .await
            .unwrap();
    }

    fn status() -> SfuNodeStatus {
        SfuNodeStatus {
            node_did: "did:node".into(),
            reachability: "unknown".into(),
            is_public: false,
            detail: String::new(),
            bind_address: "127.0.0.1:1".into(),
            advertised_address: None,
            loop_iterations: 0,
            datagrams_sent: 0,
            cascade_peers: vec![],
            preferred_node: None,
            max_participants_per_node: 8,
        }
    }

    fn room() -> SfuRoomRef {
        SfuRoomRef {
            neighbourhood_url: "neighbourhood://process".into(),
            room_name: "r".into(),
        }
    }

    /// `agent`'s signed join of [`room`] for a service with no listener.
    fn join(agent: &Arc<TestSigner>, key: &str) -> SfuRequest {
        crate::sfu::client::tests::signed_join(agent, &room(), key, LOCAL_AUDIENCE)
    }

    /// A join through a child that runs the service is answered with a
    /// session, and the roster of that join reaches the executor's sink
    /// before the reply does. A status request crosses too.
    #[tokio::test]
    async fn a_request_crosses_to_the_service_and_its_reply_and_events_come_back_in_order() {
        let (events, mut seen) = event_channel();
        let process = start(
            spawner_of(vec![serving_child()]),
            events.clone(),
            SfuSessions::new(),
        )
        .await
        .unwrap();
        // Joins and leaves go through the client, which admits the agent for
        // the service's events.
        let client = crate::sfu::client::SfuClient::for_link_tests(process.clone(), events);

        let SfuReply::Status(status) = process.request(SfuRequest::Status).await.unwrap() else {
            panic!("status is answered with a status");
        };
        assert!(status.bind_address.starts_with("127.0.0.1:"), "{status:?}");

        let a = Arc::new(TestSigner::generate());
        let SfuReply::Session(joined) = client.send(join(&a, "k1")).await.unwrap() else {
            panic!("a join is answered with a session");
        };
        let session = joined.session;
        // The roster went into the sink before the reply came back.
        let Ok(SfuEvent::Roster { roster, recipients }) = seen.try_recv() else {
            panic!("the join's roster came before its reply");
        };
        assert_eq!(recipients, vec![a.did.clone()]);
        assert_eq!(
            roster.participants,
            vec![SfuRosterParticipant {
                agent_did: a.did.clone(),
                participant_id: session.participant_id.clone(),
            }]
        );

        // A refusal of the service crosses as the same error.
        let refused = process
            .request(SfuRequest::StartRoom(crate::sfu::contract::SfuStartRoom {
                room: SfuRoomRef {
                    neighbourhood_url: "neighbourhood://process".into(),
                    room_name: "too-big".into(),
                },
                capacity: crate::sfu::MAX_ROOM_CAPACITY + 1,
            }))
            .await
            .unwrap_err();
        assert!(matches!(refused, SfuError::Failed(_)), "{refused:?}");

        // A leave is answered, and its roster comes first.
        let left = client
            .send(SfuRequest::Leave(SfuSessionRef {
                room: room(),
                agent_did: a.did.clone(),
                participant_id: session.participant_id.clone(),
            }))
            .await
            .unwrap();
        assert!(matches!(left, SfuReply::Done(true)), "{left:?}");
        let Ok(SfuEvent::Roster { roster: after, .. }) = seen.try_recv() else {
            panic!("the leave's roster came before its reply");
        };
        assert!(after.revision > roster.revision);
        assert!(after.participants.is_empty());
        process.close();
    }

    /// A line the child cannot read does not stop it: a request with an id
    /// gets a failure under that id, anything else is skipped, and the next
    /// request is answered.
    #[tokio::test]
    async fn the_child_answers_an_unreadable_request_with_a_failure_and_goes_on() {
        let (executor_end, child_end) = tokio::io::duplex(1 << 16);
        let (child_in, child_out) = tokio::io::split(child_end);
        tokio::spawn(async move { serve(child_in, child_out).await });
        let (reader, mut writer) = tokio::io::split(executor_end);
        let mut reader = BufReader::new(reader);
        async fn next<R: AsyncBufRead + Unpin>(reader: &mut R) -> FromService {
            serde_json::from_slice(&read_line(reader).await.unwrap().unwrap()).unwrap()
        }

        write_line(
            &mut writer,
            &ToService::Start {
                config: SfuServiceConfig::default(),
            },
        )
        .await
        .unwrap();
        assert!(matches!(
            next(&mut reader).await,
            FromService::Started { result: Ok(_) }
        ));

        writer.write_all(b"not json\n").await.unwrap();
        writer
            .write_all(
                b"{\"kind\":\"request\",\"id\":7,\"request\":{\"request\":\"noSuchRequest\"}}\n",
            )
            .await
            .unwrap();
        write_line(
            &mut writer,
            &ToService::Request {
                id: 8,
                request: SfuRequest::ListRooms,
            },
        )
        .await
        .unwrap();

        // Request 7's failure is sent while the reader goes on; request 8
        // runs on a task of its own. Both come, in either order.
        let mut replies = HashMap::new();
        for _ in 0..2 {
            match next(&mut reader).await {
                FromService::Reply { id, result } => {
                    replies.insert(id, result);
                }
                other => panic!("expected a reply, got {other:?}"),
            }
        }
        assert!(
            matches!(&replies[&7], Err(SfuError::Failed(m)) if m.contains("could not read")),
            "{:?}",
            replies[&7]
        );
        assert!(
            matches!(&replies[&8], Ok(SfuReply::Rooms(rooms)) if rooms.is_empty()),
            "{:?}",
            replies[&8]
        );
    }

    /// A child that cannot start says why, and the start fails with it.
    #[tokio::test]
    async fn a_child_that_cannot_start_fails_the_start_with_its_reason() {
        let (io, mut child) = fake_child();
        let (events, _seen) = event_channel();
        let play = tokio::spawn(async move {
            assert!(matches!(child.next().await, ToService::Start { .. }));
            child
                .send(&FromService::Started {
                    result: Err("port 40000 is taken".into()),
                })
                .await;
        });
        let refused = start(spawner_of(vec![io]), events, SfuSessions::new())
            .await
            .err()
            .expect("the start fails");
        assert_eq!(refused, "port 40000 is taken");
        play.await.unwrap();
    }

    /// The executor skips a line it cannot read. When the child ends, the
    /// request that waits fails, and a request fails at once until a new
    /// child runs. The link resumes each session of the old child on the new
    /// one, with a fresh statement of its agent: a session the new child
    /// does not list is lost, and its agent gets the room's roster without
    /// it, newer than each roster before; a listed session stays.
    #[tokio::test]
    async fn when_the_child_ends_a_new_child_starts_and_each_session_it_does_not_list_is_lost() {
        let (first_io, mut first) = fake_child();
        let (second_io, mut second) = fake_child();
        let (events, mut seen) = event_channel();
        let sessions = SfuSessions::new();
        let (a, b) = (
            Arc::new(TestSigner::generate()),
            Arc::new(TestSigner::generate()),
        );
        let session_of = |agent: &Arc<TestSigner>, pid: &str| SfuSessionRef {
            room: room(),
            agent_did: agent.did.clone(),
            participant_id: pid.into(),
        };
        let (lost_session, kept_session) = (session_of(&a, "P1"), session_of(&b, "P2"));
        let instance = crate::sfu::link::scoped_instance(LOCAL_AUDIENCE, "i1");
        for (session, agent) in [(&lost_session, &a), (&kept_session, &b)] {
            let signer = Some(signer_of(agent));
            sessions.place(session.clone(), LOCAL_AUDIENCE, &instance, signer);
        }
        let (process, ()) = tokio::join!(
            async {
                start(
                    spawner_of(vec![first_io, second_io]),
                    events,
                    sessions.clone(),
                )
                .await
                .unwrap()
            },
            first.start()
        );

        let participant = |session: &SfuSessionRef| SfuRosterParticipant {
            agent_did: session.agent_did.clone(),
            participant_id: session.participant_id.clone(),
        };
        let roster = SfuRoomRoster {
            neighbourhood_url: room().neighbourhood_url,
            room_name: room().room_name,
            room_instance: "i1".into(),
            revision: 5,
            participants: vec![participant(&lost_session), participant(&kept_session)],
        };
        first
            .send(&FromService::Event {
                event: SfuEvent::Roster {
                    roster: roster.clone(),
                    recipients: vec![a.did.clone(), b.did.clone()],
                },
            })
            .await;
        first.send_raw(b"}{ not a message\n").await;
        let SfuEvent::Roster { roster: got, .. } = seen.recv().await.unwrap() else {
            panic!("the roster reaches the sink");
        };
        assert_eq!(got.revision, 5);

        // A request is answered after the unreadable line.
        let (asked, ()) = tokio::join!(process.request(SfuRequest::ListRooms), async {
            let (id, request) = first.request().await;
            assert_eq!(request, SfuRequest::ListRooms);
            first
                .send(&FromService::Reply {
                    id,
                    result: Ok(SfuReply::Rooms(vec![])),
                })
                .await;
        });
        assert!(matches!(asked, Ok(SfuReply::Rooms(_))), "{asked:?}");

        // The child ends while a request waits.
        let (lost, ()) = tokio::join!(process.request(SfuRequest::Status), async {
            let _ = first.request().await;
            drop(first);
        });
        assert!(
            matches!(&lost, Err(SfuError::Failed(m)) if m.contains("ended before it answered")),
            "{lost:?}"
        );
        // The new child has not started: a request fails at once.
        let early = process.request(SfuRequest::Status).await.unwrap_err();
        assert!(
            matches!(&early, SfuError::Failed(m) if m.contains("opens again")),
            "{early:?}"
        );

        // The new child starts and gets a resume of each session, in any
        // order. It lists only the second.
        second.start().await;
        for _ in 0..2 {
            let (id, request) = second.request().await;
            let SfuRequest::Resume(resume) = request else {
                panic!("expected a resume, got {request:?}");
            };
            let agent = if resume.session == lost_session {
                &a
            } else {
                &b
            };
            SfuStatement::new(
                SfuAction::Resume,
                &resume.session.room,
                &agent.did,
                &resume.session.participant_id,
                LOCAL_AUDIENCE,
            )
            .verify(&resume.proof, now_ms())
            .expect("the resume carries a statement of its agent for this service");
            let result = if resume.session == lost_session {
                SfuResumeResult::unlisted()
            } else {
                assert_eq!(resume.session, kept_session);
                SfuResumeResult::listed(
                    None,
                    SfuResumeRoster {
                        revision: 1,
                        participants: vec![participant(&kept_session)],
                    },
                    "i1".into(),
                )
            };
            second
                .send(&FromService::Reply {
                    id,
                    result: Ok(SfuReply::Resume(result)),
                })
                .await;
        }

        // The lost session's agent alone gets the room without it.
        let SfuEvent::Roster {
            roster: without,
            recipients,
        } = seen.recv().await.unwrap()
        else {
            panic!("the lost session's agent gets a roster");
        };
        assert_eq!(recipients, vec![a.did.clone()]);
        assert_eq!(without.neighbourhood_url, roster.neighbourhood_url);
        assert_eq!(without.room_name, roster.room_name);
        assert_eq!(without.revision, 6);
        assert_eq!(without.participants, vec![participant(&kept_session)]);
        assert_eq!(sessions.service_of(&lost_session), None);
        assert_eq!(
            sessions.service_of(&kept_session).as_deref(),
            Some(LOCAL_AUDIENCE)
        );

        // The new child takes the next request.
        let (status_reply, ()) = tokio::join!(process.request(SfuRequest::Status), async {
            let (id, request) = second.request().await;
            assert_eq!(request, SfuRequest::Status);
            second
                .send(&FromService::Reply {
                    id,
                    result: Ok(SfuReply::Status(status())),
                })
                .await;
        });
        assert!(
            matches!(status_reply, Ok(SfuReply::Status(_))),
            "{status_reply:?}"
        );
        assert_eq!(process.opened(), 2);
        process.close();
    }

    /// The executor asks the join gate before it sends a join: a caller
    /// that no longer holds sends nothing. When the gate stops holding
    /// while the join runs, the executor leaves the new session and the
    /// join fails as unauthorised.
    #[tokio::test]
    async fn the_join_gate_is_asked_before_the_join_and_on_its_reply() {
        let (io, mut child) = fake_child();
        let (events, _seen) = event_channel();
        let (process, ()) = tokio::join!(
            async {
                start(spawner_of(vec![io]), events.clone(), SfuSessions::new())
                    .await
                    .unwrap()
            },
            child.start()
        );
        let client = crate::sfu::client::SfuClient::for_link_tests(process.clone(), events);
        let a = Arc::new(TestSigner::generate());
        let caller = |gate: crate::sfu::contract::SfuJoinGate| crate::sfu::SfuCaller {
            authorised: gate,
            signer: crate::sfu::statement::tests::signer_of(&a),
        };
        let holds = Arc::new(AtomicBool::new(false));
        let gate: crate::sfu::contract::SfuJoinGate = {
            let holds = holds.clone();
            Arc::new(move || holds.load(Ordering::SeqCst))
        };

        // Revoked before the join: refused, and the child gets nothing. The
        // status request after it is the next thing the child reads.
        let refused = client
            .request_to(
                client.audience(),
                join(&a, "k1"),
                Some(&caller(gate.clone())),
            )
            .await
            .unwrap_err();
        assert!(matches!(refused, SfuError::Unauthorized(_)), "{refused:?}");
        let (status_reply, ()) = tokio::join!(client.send(SfuRequest::Status), async {
            let (id, request) = child.request().await;
            assert_eq!(request, SfuRequest::Status);
            child
                .send(&FromService::Reply {
                    id,
                    result: Ok(SfuReply::Status(status())),
                })
                .await;
        });
        status_reply.unwrap();

        // Revoked while the join runs: the session is left again.
        holds.store(true, Ordering::SeqCst);
        let held = caller(gate);
        let (joined, ()) = tokio::join!(
            client.request_to(client.audience(), join(&a, "k2"), Some(&held)),
            async {
                let (id, request) = child.request().await;
                assert!(matches!(request, SfuRequest::Join(_)), "{request:?}");
                holds.store(false, Ordering::SeqCst);
                child
                    .send(&FromService::Reply {
                        id,
                        result: Ok(SfuReply::Session(crate::sfu::contract::SfuJoined {
                            session: crate::sfu::CallSessionInfo {
                                room_name: "r".into(),
                                neighbourhood_url: "neighbourhood://process".into(),
                                participant_id: "P9".into(),
                                sdp_answer: "{}".into(),
                                redirect_to: None,
                                stream_mapping: vec![],
                                room: None,
                                room_instance: "i1".into(),
                            },
                            room_key: Some(crate::sfu::SfuRoomKey::random()),
                        })),
                    })
                    .await;
                let (id, request) = child.request().await;
                assert_eq!(
                    request,
                    SfuRequest::Leave(SfuSessionRef {
                        room: room(),
                        agent_did: a.did.clone(),
                        participant_id: "P9".into(),
                    })
                );
                child
                    .send(&FromService::Reply {
                        id,
                        result: Ok(SfuReply::Done(true)),
                    })
                    .await;
            }
        );
        let refused = joined.unwrap_err();
        assert!(matches!(refused, SfuError::Unauthorized(_)), "{refused:?}");
        process.close();
    }
}
