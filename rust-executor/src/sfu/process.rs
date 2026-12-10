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
//! The two talk over the child's stdin and stdout, one JSON message per line:
//! - first the executor writes [`ToService::Start`] with the
//!   [`SfuServiceConfig`]. The child binds and probes its socket, starts the
//!   service and answers [`FromService::Started`] with its node status, or
//!   with the reason it could not start;
//! - then each [`SfuRequest`] crosses as a [`ToService::Request`] with an
//!   id, and its [`SfuResult`] comes back as a [`FromService::Reply`] with
//!   the same id. The executor waits [`REQUEST_TIMEOUT`] for a reply;
//! - each [`SfuEvent`] of the service comes back as a
//!   [`FromService::Event`], in order with the replies, and the executor
//!   gives it to its event sink.
//!
//! The executor is the hub's [`LOCAL_CONN`]. When the config has a listener,
//! the child also serves other executors on it. The join gate
//! ([`super::contract::SfuJoinGate`]) does not cross: the executor asks it
//! before it sends a join and again when the reply comes, and leaves the new
//! session when it no longer holds (see [`super::client::SfuClient`]).
//!
//! The child stops when its stdin closes, so it never outlives the executor.
//! When the child ends, the executor logs it, fails every request that waits
//! for a reply, and sends each room it saw a roster for a last roster with no
//! sessions. A client whose session that roster leaves out asks
//! `sfu.callResume`, and the call is rebuilt on a join. The executor starts a
//! new child after [`RESTART_DELAY`] (longer when the child ended soon after
//! its start), so the rebuilt call finds a service again. A request while no
//! child runs fails at once.

use std::collections::HashMap;
use std::future::Future;
use std::pin::Pin;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Mutex as StdMutex, RwLock as StdRwLock};
use std::time::{Duration, Instant};

use log::{error, info, warn};
use serde::{Deserialize, Serialize};
use tokio::io::{AsyncBufRead, AsyncBufReadExt, AsyncRead, AsyncWrite, AsyncWriteExt, BufReader};
use tokio::sync::{mpsc, oneshot};

use super::contract::{SfuError, SfuEvent, SfuEventSink, SfuNodeStatus, SfuRequest, SfuResult};
use super::hub::{SfuHub, LOCAL_CONN};
use super::service::SfuServiceConfig;
use super::types::SfuRoomRoster;

/// The hidden `ad4m-executor` subcommand that runs [`run_worker`].
pub const WORKER_SUBCOMMAND: &str = "sfu-worker";

/// How long the child may take to bind, probe and start before the executor
/// gives up on it.
const READY_TIMEOUT: Duration = Duration::from_secs(30);
/// How long the executor waits for the reply to one request.
pub const REQUEST_TIMEOUT: Duration = Duration::from_secs(30);
/// How long the executor waits before it starts a new child.
const RESTART_DELAY: Duration = Duration::from_secs(1);
/// The longest wait before a new child, after children that end soon.
const RESTART_DELAY_MAX: Duration = Duration::from_secs(30);
/// A child that ran this long is stable: the next restart waits
/// [`RESTART_DELAY`] again. After a shorter run the wait doubles.
const STABLE_RUN: Duration = Duration::from_secs(60);

/// Executor to child, one per line.
#[derive(Debug, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "camelCase")]
pub enum ToService {
    /// The first line: start the service with this config.
    Start { config: SfuServiceConfig },
    /// One request. The reply has the same `id`.
    Request { id: u64, request: SfuRequest },
}

/// Child to executor, one per line.
#[derive(Debug, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "camelCase")]
pub enum FromService {
    /// The answer to [`ToService::Start`]: the node status of the started
    /// service, or why it did not start.
    Started {
        result: Result<SfuNodeStatus, String>,
    },
    /// The result of the request with this `id`.
    Reply { id: u64, result: SfuResult },
    /// One event of the service.
    Event { event: SfuEvent },
}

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
    let (out_tx, out_rx) = mpsc::unbounded_channel::<FromService>();
    spawn_writer(output, out_rx);
    let refuse = |reason: String| {
        let _ = out_tx.send(FromService::Started {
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
            Err(e) => return refuse(format!("the start message is not readable: {e}")),
        },
    };

    let events: SfuEventSink = {
        let out_tx = out_tx.clone();
        Arc::new(move |event| {
            let _ = out_tx.send(FromService::Event { event });
        })
    };
    let hub = match SfuHub::launch(config, events).await {
        Ok(hub) => hub,
        Err(e) => return refuse(e),
    };
    let status = hub.service().node_status();
    info!(
        "SFU service process {} serves media on {}",
        std::process::id(),
        status.bind_address
    );
    let _ = out_tx.send(FromService::Started { result: Ok(status) });

    while let Some(line) = read_line(&mut input).await? {
        match serde_json::from_slice::<ToService>(&line) {
            Ok(ToService::Request { id, request }) => {
                let (hub, out_tx) = (Arc::clone(&hub), out_tx.clone());
                // Requests run side by side, as RPC handlers call an
                // in-process service. A reply goes out after the events its
                // request made: one channel carries both.
                tokio::spawn(async move {
                    // The executor asks the join gate before it sends the
                    // join and again on the reply.
                    let result = hub.handle(LOCAL_CONN, request, Arc::new(|| true)).await;
                    let _ = out_tx.send(FromService::Reply { id, result });
                });
            }
            Ok(ToService::Start { .. }) => warn!("SFU service process: started already"),
            Err(e) => {
                warn!(
                    "SFU service process: unreadable message ({}): {}",
                    e,
                    String::from_utf8_lossy(&line)
                );
                // A request with an id gets its failure; anything else has
                // nobody waiting for it.
                let id = serde_json::from_slice::<serde_json::Value>(&line)
                    .ok()
                    .and_then(|value| value.get("id").and_then(|id| id.as_u64()));
                if let Some(id) = id {
                    let _ = out_tx.send(FromService::Reply {
                        id,
                        result: Err(SfuError::Failed(format!(
                            "The SFU service process could not read the request: {e}"
                        ))),
                    });
                }
            }
        }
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

type Waiters = HashMap<u64, oneshot::Sender<SfuResult>>;

/// The link to one running child.
struct Link {
    /// To the child's writer task. Taken when the executor stops the child.
    to_child: StdMutex<Option<mpsc::UnboundedSender<ToService>>>,
    /// Requests that wait for their reply; `None` once the child ended.
    waiting: StdMutex<Option<Waiters>>,
    pid: Option<u32>,
}

impl Link {
    fn take_waiter(&self, id: u64) -> Option<oneshot::Sender<SfuResult>> {
        self.waiting
            .lock()
            .expect("waiting mutex poisoned")
            .as_mut()
            .and_then(|waiting| waiting.remove(&id))
    }
}

/// The last roster of each room the executor saw, so it can tell the
/// recipients when the child ends.
#[derive(Default)]
struct Rosters {
    /// `(neighbourhood_url, room_name)` → the recipients of its last roster.
    rooms: HashMap<(String, String), Vec<String>>,
    /// The highest revision seen. One sequence covers every room.
    revision: u64,
}

impl Rosters {
    fn note(&mut self, roster: &SfuRoomRoster, recipients: &[String]) {
        self.revision = self.revision.max(roster.revision);
        let room = (roster.neighbourhood_url.clone(), roster.room_name.clone());
        if roster.participants.is_empty() {
            self.rooms.remove(&room);
        } else {
            self.rooms.insert(room, recipients.to_vec());
        }
    }

    /// A roster with no sessions for each room, newer than every roster seen.
    fn end_all(&mut self) -> Vec<SfuEvent> {
        let mut rooms: Vec<_> = self.rooms.drain().collect();
        rooms.sort();
        rooms
            .into_iter()
            .map(|((neighbourhood_url, room_name), recipients)| {
                self.revision += 1;
                SfuEvent::Roster {
                    roster: SfuRoomRoster {
                        neighbourhood_url,
                        room_name,
                        revision: self.revision,
                        participants: Vec::new(),
                    },
                    recipients,
                }
            })
            .collect()
    }
}

/// The executor's handle on an SFU service in a child process.
pub struct SfuProcess {
    config: SfuServiceConfig,
    spawner: Spawner,
    events: SfuEventSink,
    /// The running child; `None` between its end and the next start.
    link: StdRwLock<Option<Arc<Link>>>,
    next_id: AtomicU64,
    rosters: StdMutex<Rosters>,
    restart_delay: Duration,
    stopped: AtomicBool,
}

impl SfuProcess {
    /// Start `ad4m-executor sfu-worker` with `config`, and give its events to
    /// `events`. Fails when the first child does not start; a later child
    /// that ends is started again.
    pub async fn start(
        config: SfuServiceConfig,
        events: SfuEventSink,
    ) -> Result<Arc<SfuProcess>, String> {
        Self::start_with(
            config,
            events,
            Arc::new(|| Box::pin(spawn_worker())),
            RESTART_DELAY,
        )
        .await
    }

    /// [`Self::start`] with children from `spawner`.
    pub(crate) async fn start_with(
        config: SfuServiceConfig,
        events: SfuEventSink,
        spawner: Spawner,
        restart_delay: Duration,
    ) -> Result<Arc<SfuProcess>, String> {
        let process = Arc::new(SfuProcess {
            config,
            spawner,
            events,
            link: StdRwLock::new(None),
            next_id: AtomicU64::new(1),
            rosters: StdMutex::new(Rosters::default()),
            restart_delay,
            stopped: AtomicBool::new(false),
        });
        let ended = process.launch().await?;
        tokio::spawn(Arc::clone(&process).supervise(ended));
        Ok(process)
    }

    /// Send `request` to the child and wait for its reply.
    pub async fn request(&self, request: SfuRequest) -> SfuResult {
        let not_running = || SfuError::Failed("The SFU service process is not running".to_string());
        let link = self
            .link
            .read()
            .expect("link lock poisoned")
            .clone()
            .ok_or_else(not_running)?;
        let id = self.next_id.fetch_add(1, Ordering::Relaxed);
        let (tx, rx) = oneshot::channel();
        match link
            .waiting
            .lock()
            .expect("waiting mutex poisoned")
            .as_mut()
        {
            Some(waiting) => waiting.insert(id, tx),
            None => return Err(not_running()),
        };
        let sent = link
            .to_child
            .lock()
            .expect("to_child mutex poisoned")
            .as_ref()
            .is_some_and(|to_child| to_child.send(ToService::Request { id, request }).is_ok());
        if !sent {
            link.take_waiter(id);
            return Err(not_running());
        }
        match tokio::time::timeout(REQUEST_TIMEOUT, rx).await {
            Ok(Ok(result)) => result,
            Ok(Err(_)) => Err(SfuError::Failed(
                "The SFU service process ended before it answered".to_string(),
            )),
            Err(_) => {
                link.take_waiter(id);
                Err(SfuError::Timeout(
                    "The SFU service process did not answer in time".to_string(),
                ))
            }
        }
    }

    /// Start one child and link it. The receiver completes when that child
    /// has ended and its end is handled.
    async fn launch(self: &Arc<Self>) -> Result<oneshot::Receiver<()>, String> {
        let ChildIo {
            reader,
            mut writer,
            child,
        } = (self.spawner)()
            .await
            .map_err(|e| format!("Could not start the SFU service process: {e}"))?;
        let pid = child.as_ref().and_then(|child| child.id());
        write_line(
            &mut writer,
            &ToService::Start {
                config: self.config.clone(),
            },
        )
        .await
        .map_err(|e| format!("Could not start the SFU service process: {e}"))?;
        let mut reader = BufReader::new(reader);
        let first = tokio::time::timeout(READY_TIMEOUT, read_line(&mut reader))
            .await
            .map_err(|_| "The SFU service process did not start in time".to_string())?
            .map_err(|e| format!("The SFU service process did not start: {e}"))?
            .ok_or_else(|| "The SFU service process ended before it started".to_string())?;
        let status = match serde_json::from_slice::<FromService>(&first) {
            Ok(FromService::Started { result: Ok(status) }) => status,
            Ok(FromService::Started { result: Err(e) }) => return Err(e),
            Ok(other) => {
                return Err(format!(
                    "The SFU service process answered its start with {other:?}"
                ))
            }
            Err(e) => {
                return Err(format!(
                    "The SFU service process answered its start with an unreadable line: {e}"
                ))
            }
        };
        info!(
            "SFU: the service runs in process {:?} and serves media on {}",
            pid, status.bind_address
        );

        let (to_child, to_child_rx) = mpsc::unbounded_channel();
        spawn_writer(writer, to_child_rx);
        let link = Arc::new(Link {
            to_child: StdMutex::new(Some(to_child)),
            waiting: StdMutex::new(Some(HashMap::new())),
            pid,
        });
        *self.link.write().expect("link lock poisoned") = Some(Arc::clone(&link));

        let (ended_tx, ended_rx) = oneshot::channel();
        let this = Arc::clone(self);
        tokio::spawn(async move {
            this.read(reader, &link).await;
            if let Some(mut child) = child {
                // Its stdout closed; make sure the process is gone too.
                let _ = child.start_kill();
                match child.wait().await {
                    Ok(status) => {
                        error!("SFU: the service process {:?} ended ({})", link.pid, status)
                    }
                    Err(e) => error!("SFU: the service process {:?} ended: {}", link.pid, e),
                }
            }
            this.ended(&link);
            let _ = ended_tx.send(());
        });
        Ok(ended_rx)
    }

    /// Give each reply to its waiter and each event to the sink, until the
    /// child's output ends.
    async fn read<R: AsyncBufRead + Unpin>(&self, mut reader: R, link: &Link) {
        loop {
            let line = match read_line(&mut reader).await {
                Ok(Some(line)) => line,
                Ok(None) => break,
                Err(e) => {
                    warn!("SFU service process link: read failed: {}", e);
                    break;
                }
            };
            match serde_json::from_slice::<FromService>(&line) {
                Ok(FromService::Reply { id, result }) => {
                    if let Some(waiter) = link.take_waiter(id) {
                        let _ = waiter.send(result);
                    }
                }
                Ok(FromService::Event { event }) => {
                    if let SfuEvent::Roster { roster, recipients } = &event {
                        self.rosters
                            .lock()
                            .expect("rosters mutex poisoned")
                            .note(roster, recipients);
                    }
                    (self.events)(event);
                }
                Ok(FromService::Started { .. }) => {
                    warn!("SFU service process link: a second start reply, ignored")
                }
                Err(e) => warn!(
                    "SFU service process link: unreadable message ({}): {}",
                    e,
                    String::from_utf8_lossy(&line)
                ),
            }
        }
    }

    /// The child of `link` ended: fail its waiting requests and end the
    /// sessions of every room it held.
    fn ended(&self, link: &Arc<Link>) {
        error!(
            "SFU: the service process {:?} is gone; its calls end, and a new process starts",
            link.pid
        );
        // Dropping the waiters fails every request that waits for a reply.
        link.waiting.lock().expect("waiting mutex poisoned").take();
        {
            let mut current = self.link.write().expect("link lock poisoned");
            if current.as_ref().is_some_and(|c| Arc::ptr_eq(c, link)) {
                *current = None;
            }
        }
        let ends = self
            .rosters
            .lock()
            .expect("rosters mutex poisoned")
            .end_all();
        for event in ends {
            (self.events)(event);
        }
    }

    /// Start a new child each time one ends, until the process is stopped.
    async fn supervise(self: Arc<Self>, mut ended: oneshot::Receiver<()>) {
        let mut delay = self.restart_delay;
        loop {
            let started = Instant::now();
            let _ = (&mut ended).await;
            if self.stopped.load(Ordering::SeqCst) {
                return;
            }
            if started.elapsed() >= STABLE_RUN {
                delay = self.restart_delay;
            }
            loop {
                tokio::time::sleep(delay).await;
                delay = (delay * 2).min(RESTART_DELAY_MAX);
                if self.stopped.load(Ordering::SeqCst) {
                    return;
                }
                match self.launch().await {
                    Ok(next) => {
                        ended = next;
                        break;
                    }
                    Err(e) => error!("SFU: {}; trying again in {:?}", e, delay),
                }
            }
        }
    }

    /// Close the child's stdin, so it stops, and start no other.
    #[cfg(test)]
    fn stop(&self) {
        self.stopped.store(true, Ordering::SeqCst);
        if let Some(link) = self.link.read().expect("link lock poisoned").as_ref() {
            link.to_child
                .lock()
                .expect("to_child mutex poisoned")
                .take();
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::signatures::TestSigner;
    use crate::sfu::contract::{SfuReply, SfuRoomRef, SfuSessionRef};
    use crate::sfu::types::SfuRosterParticipant;
    use std::collections::VecDeque;
    use tokio::io::{DuplexStream, ReadHalf, WriteHalf};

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
        crate::sfu::client::tests::signed_join(
            agent,
            &room(),
            key,
            crate::sfu::statement::LOCAL_AUDIENCE,
        )
    }

    /// A join through a child that runs the service is answered with a
    /// session, and the roster of that join reaches the executor's sink
    /// before the reply does. A status request crosses too.
    #[tokio::test]
    async fn a_request_crosses_to_the_service_and_its_reply_and_events_come_back_in_order() {
        let (events, mut seen) = event_channel();
        let process = SfuProcess::start_with(
            SfuServiceConfig::default(),
            events,
            spawner_of(vec![serving_child()]),
            Duration::ZERO,
        )
        .await
        .unwrap();

        let SfuReply::Status(status) = process.request(SfuRequest::Status).await.unwrap() else {
            panic!("status is answered with a status");
        };
        assert!(status.bind_address.starts_with("127.0.0.1:"), "{status:?}");

        let a = Arc::new(TestSigner::generate());
        let SfuReply::Session(joined) = process.request(join(&a, "k1")).await.unwrap() else {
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
        let left = process
            .request(SfuRequest::Leave(SfuSessionRef {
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
        process.stop();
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
        let refused = SfuProcess::start_with(
            SfuServiceConfig::default(),
            events,
            spawner_of(vec![io]),
            Duration::ZERO,
        )
        .await
        .err()
        .expect("the start fails");
        assert_eq!(refused, "port 40000 is taken");
        play.await.unwrap();
    }

    /// The executor skips a line it cannot read. When the child ends, the
    /// request that waits fails, each room it saw a roster for gets a newer
    /// roster with no sessions, and a new child takes the next requests.
    #[tokio::test]
    async fn when_the_child_ends_its_requests_fail_its_rooms_end_and_a_new_child_starts() {
        let (first_io, mut first) = fake_child();
        let (second_io, mut second) = fake_child();
        let (events, mut seen) = event_channel();
        let (process, ()) = tokio::join!(
            async {
                SfuProcess::start_with(
                    SfuServiceConfig::default(),
                    events,
                    spawner_of(vec![first_io, second_io]),
                    Duration::ZERO,
                )
                .await
                .unwrap()
            },
            first.start()
        );

        let roster = SfuRoomRoster {
            neighbourhood_url: "neighbourhood://process".into(),
            room_name: "r".into(),
            revision: 5,
            participants: vec![SfuRosterParticipant {
                agent_did: "did:a".into(),
                participant_id: "P1".into(),
            }],
        };
        first
            .send(&FromService::Event {
                event: SfuEvent::Roster {
                    roster: roster.clone(),
                    recipients: vec!["did:a".into()],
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
        let SfuEvent::Roster {
            roster: ended,
            recipients,
        } = seen.recv().await.unwrap()
        else {
            panic!("the room gets a last roster");
        };
        assert_eq!(recipients, vec!["did:a".to_string()]);
        assert_eq!(ended.neighbourhood_url, roster.neighbourhood_url);
        assert_eq!(ended.room_name, roster.room_name);
        assert_eq!(ended.revision, 6);
        assert!(ended.participants.is_empty());

        // A new child starts, and takes the next request.
        second.start().await;
        let serve_second = tokio::spawn(async move {
            loop {
                let (id, _) = second.request().await;
                second
                    .send(&FromService::Reply {
                        id,
                        result: Ok(SfuReply::Status(status())),
                    })
                    .await;
            }
        });
        // Until the executor has read the second start, a request fails at
        // once.
        tokio::time::timeout(Duration::from_secs(5), async {
            loop {
                match process.request(SfuRequest::Status).await {
                    Ok(reply) => break reply,
                    Err(e) => {
                        assert!(e.message().contains("not running"), "{e}");
                        tokio::time::sleep(Duration::from_millis(10)).await;
                    }
                }
            }
        })
        .await
        .expect("the new child answers");
        process.stop();
        serve_second.abort();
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
                SfuProcess::start_with(
                    SfuServiceConfig::default(),
                    events,
                    spawner_of(vec![io]),
                    Duration::ZERO,
                )
                .await
                .unwrap()
            },
            child.start()
        );
        let client = crate::sfu::client::SfuClient::for_process_tests(process.clone());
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
            .request(join(&a, "k1"), &caller(gate.clone()))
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
        let (joined, ()) = tokio::join!(client.request(join(&a, "k2"), &held), async {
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
        });
        let refused = joined.unwrap_err();
        assert!(matches!(refused, SfuError::Unauthorized(_)), "{refused:?}");
        process.stop();
    }
}
