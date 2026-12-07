//! TCP + JSON-line gossip transport.
//!
//! Each SFU node binds a local TCP listener; every other node in the
//! configured peer set opens an outbound TCP connection to that
//! listener.  Messages are length-prefixed by newline:
//!
//! ```text
//! { "type": "sfu-announce", "did": "did:key:...",
//!   "room_id": "windtunnel://t3:t3-sfu-cascade-2node",
//!   "participant_count": 1, "capacity_hint": 4,
//!   "sessions": [{ "agentDid": "did:key:...", "participantId": "P7" }] }\n
//! ```
//!
//! On the receive side the transport spawns one tokio task per
//! inbound socket; each frame is JSON-decoded into a [`CascadeSignal`]
//! and pushed onto a shared mpsc channel that `SfuService` consumes.
//!
//! Only configured peers are heard. The listener drops a connection from
//! an address no peer is configured at, and a connection's first frame
//! binds it to one of the DIDs configured at that address; a later frame
//! claiming another DID closes it. Peers that share an IP (a single-host
//! cluster) can still claim each other's DIDs: frames are not signed, so
//! run the cascade listener only on a network its peers alone can reach.
//!
//! Discovery is static — the peer list is configuration provided at
//! startup.  The transport doesn't try to maintain global mesh
//! topology.
//!
//! Every configured peer has one outbound mpsc channel, created at start
//! and kept across reconnects. A directed message (pipe offer, answer,
//! quality preference) waits in it until a connection to the peer exists,
//! so a send before the peer listens, or during a reconnect, is delivered
//! on connect. The channel is bounded ([`PEER_QUEUE_CAP`]; on overflow
//! the new message is dropped) and a message older than
//! [`PEER_QUEUE_TTL`] is dropped when the writer receives it; both drops
//! log a warning. A broadcast (Announce) goes only to peers that are
//! connected now: the heartbeat repeats it.

use std::collections::{HashMap, HashSet};
use std::net::{IpAddr, SocketAddr};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex as StdMutex};
use std::time::{Duration, Instant};

use async_trait::async_trait;
use log::{debug, info, warn};
use tokio::io::{AsyncBufReadExt, AsyncReadExt, AsyncWriteExt, BufReader};
use tokio::net::{TcpListener, TcpStream};
use tokio::sync::mpsc;
use tokio::task::JoinHandle;
use tokio::time::sleep;

use super::super::cascade::{describe_frame, CascadeSignal};
use super::{CascadeGossip, GossipTarget};

/// One peer reachable over TCP gossip.
#[derive(Debug, Clone)]
pub struct GossipPeer {
    /// Remote node DID — what `GossipTarget::PeerDid` matches on.
    pub did: String,
    /// Address to connect to.
    pub addr: SocketAddr,
}

/// Most messages one peer's outbound channel holds. On overflow the new
/// message is dropped with a warning.
pub const PEER_QUEUE_CAP: usize = 256;

/// How long a queued message stays deliverable. `apply_pipe_renegotiation_offer`
/// applies a pipe offer with no age check, so an old one must not arrive
/// late; the offer resend covers what expires.
pub const PEER_QUEUE_TTL: Duration = Duration::from_secs(30);

type Queued = (Instant, CascadeSignal);

/// One peer's outbound side. `connect_loop` owns the receiver.
struct PeerOutbound {
    tx: mpsc::Sender<Queued>,
    connected: AtomicBool,
}

impl PeerOutbound {
    fn new() -> (Self, mpsc::Receiver<Queued>) {
        let (tx, rx) = mpsc::channel(PEER_QUEUE_CAP);
        (
            Self {
                tx,
                connected: AtomicBool::new(false),
            },
            rx,
        )
    }

    /// Queue `signal`. A broadcast is skipped while the peer is disconnected.
    fn push(&self, local: &str, did: &str, signal: CascadeSignal, broadcast: bool) {
        if broadcast && !self.connected.load(Ordering::Acquire) {
            return;
        }
        let variant = signal.variant_name();
        match self.tx.try_send((Instant::now(), signal)) {
            Ok(()) => {}
            Err(mpsc::error::TrySendError::Full(_)) => warn!(
                "TcpGossip[{}] queue to {} full ({} messages): dropped {}",
                local, did, PEER_QUEUE_CAP, variant
            ),
            Err(mpsc::error::TrySendError::Closed(_)) => warn!(
                "TcpGossip[{}] writer for {} is gone: dropped {}",
                local, did, variant
            ),
        }
    }
}

/// The next message from `rx` that is not older than [`PEER_QUEUE_TTL`];
/// expired ones are dropped with a warning. `None` once the channel closes.
async fn recv_fresh(rx: &mut mpsc::Receiver<Queued>, did: &str) -> Option<CascadeSignal> {
    while let Some((at, signal)) = rx.recv().await {
        if at.elapsed() <= PEER_QUEUE_TTL {
            return Some(signal);
        }
        warn!(
            "TcpGossip: {} to {} expired after {:?} without a connection",
            signal.variant_name(),
            did,
            PEER_QUEUE_TTL
        );
    }
    None
}

/// Peer DID → outbound side. Fixed at start: the peer set is static.
type OutboundMap = Arc<HashMap<String, Arc<PeerOutbound>>>;

pub struct TcpGossip {
    local_did: String,
    max_participants_per_node: u32,
    outbound: OutboundMap,
    /// `take_inbound` is called once from the synchronous trait
    /// method during `SfuService::start`; std Mutex avoids requiring
    /// an async context.
    inbound_rx: StdMutex<Option<mpsc::Receiver<CascadeSignal>>>,
    /// Spawned tasks — retained so they keep running for the
    /// lifetime of the gossip transport.
    _tasks: Vec<JoinHandle<()>>,
}

impl TcpGossip {
    /// Bind on `bind_addr`, dial each configured peer.  Returns once
    /// the listener is up and the dial tasks have been spawned;
    /// dials retry forever in the background.
    pub async fn start(
        local_did: String,
        max_participants_per_node: u32,
        bind_addr: SocketAddr,
        peers: Vec<GossipPeer>,
    ) -> Result<Arc<Self>, String> {
        let listener = TcpListener::bind(bind_addr)
            .await
            .map_err(|e| format!("TcpGossip: bind {} failed: {}", bind_addr, e))?;
        let actual_bind = listener
            .local_addr()
            .map_err(|e| format!("TcpGossip: local_addr: {}", e))?;
        info!("TcpGossip[{}] listening on {}", local_did, actual_bind);

        let (inbound_tx, inbound_rx) = mpsc::channel::<CascadeSignal>(256);
        let mut receivers: HashMap<String, mpsc::Receiver<Queued>> = HashMap::new();
        let mut map: HashMap<String, Arc<PeerOutbound>> = HashMap::new();
        for p in peers.iter().filter(|p| p.did != local_did) {
            let (out, rx) = PeerOutbound::new();
            map.insert(p.did.clone(), Arc::new(out));
            receivers.insert(p.did.clone(), rx);
        }
        let outbound: OutboundMap = Arc::new(map);

        let mut tasks: Vec<JoinHandle<()>> = Vec::new();

        // Which DIDs may speak from which address. Inbound connections come
        // from an ephemeral port, so only the IP identifies a peer — in
        // canonical form, as a dual-stack listener reports an IPv4 peer as
        // `::ffff:a.b.c.d`.
        let mut allowed: HashMap<IpAddr, HashSet<String>> = HashMap::new();
        for peer in peers.iter().filter(|p| p.did != local_did) {
            allowed
                .entry(peer.addr.ip().to_canonical())
                .or_default()
                .insert(peer.did.clone());
        }

        // Accept-loop: every inbound TCP stream from a configured peer
        // address spawns its own reader.
        {
            let inbound_tx = inbound_tx.clone();
            tasks.push(tokio::spawn(async move {
                loop {
                    match listener.accept().await {
                        Ok((socket, peer_addr)) => {
                            let Some(dids) = allowed.get(&peer_addr.ip().to_canonical()) else {
                                warn!(
                                    "TcpGossip: refusing {}, no peer is configured there",
                                    peer_addr
                                );
                                continue;
                            };
                            debug!("TcpGossip accept from {}", peer_addr);
                            let tx = inbound_tx.clone();
                            tokio::spawn(reader_loop(socket, tx, dids.clone()));
                        }
                        Err(e) => {
                            warn!("TcpGossip accept error: {}", e);
                            sleep(Duration::from_millis(500)).await;
                        }
                    }
                }
            }));
        }

        // Per-peer outbound: open a connection and own a writer task.
        for peer in peers {
            if peer.did == local_did {
                continue;
            }
            let (Some(out), Some(rx)) = (
                outbound.get(&peer.did).cloned(),
                receivers.remove(&peer.did),
            ) else {
                continue;
            };
            let did = peer.did.clone();
            let addr = peer.addr;
            tasks.push(tokio::spawn(async move {
                connect_loop(did, addr, out, rx).await;
            }));
        }

        Ok(Arc::new(Self {
            local_did,
            max_participants_per_node,
            outbound,
            inbound_rx: StdMutex::new(Some(inbound_rx)),
            _tasks: tasks,
        }))
    }
}

#[async_trait]
impl CascadeGossip for TcpGossip {
    async fn send(&self, target: GossipTarget, signal: CascadeSignal) -> Result<(), String> {
        let variant = signal.variant_name();
        match target {
            GossipTarget::Broadcast => {
                debug!(
                    "TcpGossip[{}] broadcast {} to {} peer(s)",
                    self.local_did,
                    variant,
                    self.outbound.len()
                );
                for (did, queue) in self.outbound.iter() {
                    queue.push(&self.local_did, did, signal.clone(), true);
                }
            }
            GossipTarget::PeerDid(did) => match self.outbound.get(&did) {
                Some(queue) => {
                    debug!(
                        "TcpGossip[{}] directed {} to {}",
                        self.local_did, variant, did
                    );
                    queue.push(&self.local_did, &did, signal, false);
                }
                None => warn!(
                    "TcpGossip[{}] {} is not a configured peer: {} dropped",
                    self.local_did, did, variant
                ),
            },
        }
        Ok(())
    }

    fn take_inbound(&self) -> Option<mpsc::Receiver<CascadeSignal>> {
        let mut guard = self.inbound_rx.lock().expect("inbound_rx mutex poisoned");
        guard.take()
    }

    fn local_did(&self) -> &str {
        &self.local_did
    }

    fn max_participants_per_node(&self) -> u32 {
        self.max_participants_per_node
    }
}

/// Maximum line length the gossip reader accepts.  Lines exceeding
/// this limit get dropped to prevent memory exhaustion from a
/// malicious or misbehaving sender.
///
/// SDP payloads with multiple renegotiation m-lines (pipe answers
/// carrying audio + video per remote peer) routinely reach 20-30 KiB.
/// 128 KiB gives comfortable headroom for large rooms while still
/// capping memory from a misbehaving peer.
const MAX_GOSSIP_LINE_BYTES: usize = 131_072;

/// Reader: pull JSON lines off the socket, dispatch into the shared
/// inbound channel.  Exits when the stream closes — its task
/// terminates cleanly so the listener can accept the peer again
/// when it reconnects.
///
/// `allowed` holds the DIDs configured at this connection's address. The
/// first frame binds the connection to its sender, which must be one of
/// them; the connection closes on any frame from another sender.
async fn reader_loop(
    socket: TcpStream,
    inbound_tx: mpsc::Sender<CascadeSignal>,
    allowed: HashSet<String>,
) {
    let reader = BufReader::with_capacity(MAX_GOSSIP_LINE_BYTES, socket);
    // Wrap in a length-limited reader so a malicious peer cannot send an
    // unbounded line that grows the String beyond MAX_GOSSIP_LINE_BYTES.
    let mut reader = reader.take(MAX_GOSSIP_LINE_BYTES as u64);
    let mut line = String::new();
    let mut bound: Option<String> = None;
    loop {
        line.clear();
        // Reset the remaining byte limit before each read so every line
        // gets the full allowance.
        reader.set_limit(MAX_GOSSIP_LINE_BYTES as u64);
        match reader.read_line(&mut line).await {
            Ok(0) => return, // peer closed or limit hit without newline
            Ok(_) => {
                // If the line used the entire limit without a newline,
                // the peer sent an oversized frame — close the connection.
                if !line.ends_with('\n') {
                    warn!(
                        "TcpGossip reader: frame exceeds {} bytes without newline, closing",
                        MAX_GOSSIP_LINE_BYTES,
                    );
                    return;
                }
                match serde_json::from_str::<CascadeSignal>(line.trim()) {
                    Ok(signal) => {
                        let sender = signal.sender_did();
                        let accepted = match &bound {
                            Some(did) => did == sender,
                            None => allowed.contains(sender),
                        };
                        if !accepted {
                            warn!(
                                "TcpGossip reader: {} frame from unexpected sender {}, closing",
                                signal.variant_name(),
                                sender
                            );
                            return;
                        }
                        bound.get_or_insert_with(|| sender.to_string());
                        debug!("TcpGossip reader: inbound {} signal", signal.variant_name());
                        if inbound_tx.send(signal).await.is_err() {
                            return; // SfuService dropped the receiver
                        }
                    }
                    Err(e) => {
                        // Loud: a peer on another build whose frames this
                        // build cannot read leaves the cascade half working.
                        warn!(
                            "TcpGossip dropped a {} frame (connection of {}) that does not decode: {}",
                            describe_frame(line.trim()),
                            bound.as_deref().unwrap_or("an unbound peer"),
                            e
                        );
                        debug!("TcpGossip undecodable frame: {:?}", line.trim());
                    }
                }
            }
            Err(e) => {
                debug!("TcpGossip reader error: {}", e);
                return;
            }
        }
    }
}

/// Connector: retry-forever loop that keeps an outbound connection to
/// one peer. It owns the peer's receiver across reconnects, so messages
/// sent while disconnected are written once a connection exists. A
/// message whose write fails is lost with the dead connection; the pipe
/// offer resend covers that.
async fn connect_loop(
    did: String,
    addr: SocketAddr,
    out: Arc<PeerOutbound>,
    mut rx: mpsc::Receiver<Queued>,
) {
    loop {
        if let Ok(mut socket) = TcpStream::connect(addr).await {
            debug!("TcpGossip connected to {} @ {}", did, addr);
            out.connected.store(true, Ordering::Release);
            loop {
                let Some(signal) = recv_fresh(&mut rx, &did).await else {
                    return; // TcpGossip dropped
                };
                let mut bytes = match serde_json::to_vec(&signal) {
                    Ok(b) => b,
                    Err(e) => {
                        warn!("TcpGossip serialize error: {}", e);
                        continue;
                    }
                };
                bytes.push(b'\n');
                if let Err(e) = socket.write_all(&bytes).await {
                    warn!(
                        "TcpGossip write of {} to {} failed: {}",
                        signal.variant_name(),
                        did,
                        e
                    );
                    break;
                }
            }
            out.connected.store(false, Ordering::Release);
        }
        // Peer not up yet, or the connection broke: try again shortly.
        sleep(Duration::from_millis(500)).await;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use tokio::time::timeout;

    fn peer(did: &str, ip: &str) -> GossipPeer {
        GossipPeer {
            did: did.into(),
            addr: SocketAddr::new(ip.parse().unwrap(), 9),
        }
    }

    fn announce(did: &str) -> Vec<u8> {
        let mut frame = serde_json::to_vec(&CascadeSignal::Announce {
            did: did.into(),
            room_id: "n:r".into(),
            participant_count: 1,
            capacity_hint: 4,
            sessions: Vec::new(),
        })
        .unwrap();
        frame.push(b'\n');
        frame
    }

    /// A listener for `peers`, a raw connection to it from 127.0.0.1, and
    /// the inbound channel.
    async fn listen(
        peers: Vec<GossipPeer>,
    ) -> (TcpStream, mpsc::Receiver<CascadeSignal>, Arc<TcpGossip>) {
        let port = std::net::TcpListener::bind("127.0.0.1:0")
            .unwrap()
            .local_addr()
            .unwrap()
            .port();
        let addr: SocketAddr = format!("127.0.0.1:{}", port).parse().unwrap();
        let gossip = TcpGossip::start("did:me".into(), 4, addr, peers)
            .await
            .unwrap();
        let rx = gossip.take_inbound().unwrap();
        (TcpStream::connect(addr).await.unwrap(), rx, gossip)
    }

    async fn received(rx: &mut mpsc::Receiver<CascadeSignal>) -> Option<String> {
        timeout(Duration::from_millis(300), rx.recv())
            .await
            .ok()
            .flatten()
            .map(|s| s.sender_did().to_string())
    }

    #[tokio::test]
    async fn a_configured_peer_is_heard_and_bound_to_its_did() {
        let (mut conn, mut rx, _g) =
            listen(vec![peer("did:b", "127.0.0.1"), peer("did:c", "127.0.0.1")]).await;
        conn.write_all(&announce("did:b")).await.unwrap();
        assert_eq!(received(&mut rx).await.as_deref(), Some("did:b"));
        // The connection is did:b's now: did:c, configured at the same
        // address, cannot speak on it.
        conn.write_all(&announce("did:c")).await.unwrap();
        conn.write_all(&announce("did:b")).await.ok();
        assert_eq!(received(&mut rx).await, None);
    }

    #[tokio::test]
    async fn an_unconfigured_did_is_not_heard() {
        let (mut conn, mut rx, _g) = listen(vec![peer("did:b", "127.0.0.1")]).await;
        conn.write_all(&announce("did:evil")).await.unwrap();
        conn.write_all(&announce("did:b")).await.ok();
        assert_eq!(received(&mut rx).await, None);
    }

    #[tokio::test]
    async fn an_address_with_no_configured_peer_is_refused() {
        let (mut conn, mut rx, _g) = listen(vec![peer("did:b", "10.0.0.9")]).await;
        conn.write_all(&announce("did:b")).await.ok();
        assert_eq!(received(&mut rx).await, None);
    }

    /// t21 race: a directed message sent before the peer listens used to
    /// be dropped. It must arrive once the peer is up.
    #[tokio::test]
    async fn a_directed_send_before_the_peer_listens_is_delivered_on_connect() {
        let free = || {
            std::net::TcpListener::bind("127.0.0.1:0")
                .unwrap()
                .local_addr()
                .unwrap()
        };
        let (addr_a, addr_b) = (free(), free());
        let a = TcpGossip::start(
            "did:a".into(),
            4,
            addr_a,
            vec![GossipPeer {
                did: "did:b".into(),
                addr: addr_b,
            }],
        )
        .await
        .unwrap();
        a.send(
            GossipTarget::PeerDid("did:b".into()),
            CascadeSignal::PipeAnswer {
                from_did: "did:a".into(),
                to_did: "did:b".into(),
                room_id: "n:r".into(),
                sdp_answer: "{}".into(),
            },
        )
        .await
        .unwrap();
        sleep(Duration::from_millis(700)).await;

        let b = TcpGossip::start(
            "did:b".into(),
            4,
            addr_b,
            vec![GossipPeer {
                did: "did:a".into(),
                addr: addr_a,
            }],
        )
        .await
        .unwrap();
        let mut rx = b.take_inbound().unwrap();
        let got = timeout(Duration::from_secs(3), rx.recv())
            .await
            .expect("queued message must arrive after connect")
            .unwrap();
        assert!(
            matches!(got, CascadeSignal::PipeAnswer { ref from_did, .. } if from_did == "did:a")
        );
    }

    fn leave(room: String) -> CascadeSignal {
        CascadeSignal::Leave {
            did: "did:a".into(),
            room_id: room,
        }
    }

    #[test]
    fn a_full_queue_drops_the_newest_and_keeps_the_oldest() {
        let (q, mut rx) = PeerOutbound::new();
        for i in 0..PEER_QUEUE_CAP + 3 {
            q.push("did:a", "did:b", leave(format!("r{i}")), false);
        }
        let mut got = Vec::new();
        while let Ok((_, s)) = rx.try_recv() {
            got.push(s);
        }
        assert_eq!(got.len(), PEER_QUEUE_CAP);
        match got.first() {
            Some(CascadeSignal::Leave { room_id, .. }) => assert_eq!(room_id, "r0"),
            other => panic!("unexpected {other:?}"),
        }
    }

    #[test]
    fn a_broadcast_is_not_queued_for_a_disconnected_peer() {
        let (q, mut rx) = PeerOutbound::new();
        q.push("did:a", "did:b", leave("r".into()), true);
        assert!(rx.try_recv().is_err());
        q.connected.store(true, Ordering::Release);
        q.push("did:a", "did:b", leave("r".into()), true);
        assert!(rx.try_recv().is_ok());
    }

    #[tokio::test]
    async fn an_expired_message_is_dropped_on_receive() {
        let (q, mut rx) = PeerOutbound::new();
        q.tx.try_send((
            Instant::now() - PEER_QUEUE_TTL - Duration::from_secs(1),
            leave("old".into()),
        ))
        .unwrap();
        q.push("did:a", "did:b", leave("new".into()), false);
        match recv_fresh(&mut rx, "did:b").await {
            Some(CascadeSignal::Leave { room_id, .. }) => assert_eq!(room_id, "new"),
            other => panic!("unexpected {other:?}"),
        }
    }
}
