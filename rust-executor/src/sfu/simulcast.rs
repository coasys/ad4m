//! Simulcast layer selection.
//!
//! A simulcast sender sends one video track as up to three layers, each an
//! RTP stream with its own rid ("high", "medium", "low"). The sender's
//! encoder decides which layers flow: it drops layers the resolution or the
//! bandwidth cannot carry. For each receiver of the track, the selector
//! forwards exactly one layer:
//!
//! - the layer the receiver's bandwidth budget allows (see below), at or
//!   below the receiver's ceiling; when no flowing layer is at or below it,
//!   the lowest flowing layer, so a track never goes black;
//! - a change of layer waits for a keyframe on the new layer — a decoder
//!   cannot start from a delta frame — and the old layer keeps flowing until
//!   then;
//! - a keyframe the switch needs is requested from the sender, for that rid,
//!   at most once per [`KEYFRAME_REQUEST_INTERVAL`].
//!
//! A packet without a rid comes from a sender without simulcast and always
//! passes.
//!
//! # Bandwidth budget
//!
//! A client receiver's transport reports an estimate of its available
//! bandwidth (str0m's TWCC estimator, [`LayerSelector::set_estimate`]). The
//! selector measures each incoming layer's bitrate ([`Meter`]) and, per
//! receiver, keeps a cap per video track:
//!
//! - a new track starts at the lowest flowing layer; low is the floor;
//! - the fixed traffic is each audio track ([`AUDIO_RESERVE_BPS`], or its
//!   measured rate when larger) and each video without simulcast (its
//!   measured rate). It is never touched;
//! - when the estimate falls to [`STEP_DOWN_IMMEDIATE`] of the layers
//!   forwarded plus the fixed traffic, or below it, one track steps down one
//!   flowing layer at once: the one that saves the most. Otherwise a
//!   shortfall is an estimate strictly under the traffic, and it steps down
//!   only once two fresh [`RATE_WINDOW`]s have both shown it
//!   ([`STEP_DOWN_CONFIRM`]). At the traffic the estimate of a link with no
//!   bottleneck settles, and that is not a cap. A single window of a
//!   send-rate spike is not one either. Downlink loss is not a separate
//!   signal: the only sample str0m emits is the 30 s stats event, and a
//!   NACK in that interval may predate the shortfall;
//! - upgrades wait for one hold per receiver, one step per hold. It starts when
//!   an estimate covers [`UPGRADE_HEADROOM`] times the traffic with the cheapest
//!   step up (fixed traffic included), only once an estimate arrived that can
//!   probe, and lasts [`UPGRADE_HOLD`]. An estimate no report has replaced for
//!   [`ESTIMATE_SETTLED`] needs no headroom: after a burst of loss str0m stops
//!   probing, and its estimate can stand under that line on a free network. A
//!   dip does not end a hold: a loaded host's estimate is a sawtooth that
//!   clears the line for under a second at a time.
//!   At its end only the cheapest step is granted, and only if the latest
//!   estimate covers the traffic with it, without headroom; str0m reports an
//!   estimate only when it changes, so the latest report is the current one.
//!   Else nothing is granted, and a later estimate that fits starts a new hold.
//!   A further step needs a new hold. A collapse ([`STEP_DOWN_IMMEDIATE`]), a
//!   change of tracks or ceiling, a committed switch, no step left to take, or
//!   anything that blocks upgrades (a pending switch, a forwarded track not
//!   measured, an estimator that cannot probe) ends the hold too.
//!   The layer to go to must have a measured rate; a layer not measured yet
//!   (video that starts or resumes) counts as 0 for a window, so for up to
//!   [`RATE_WINDOW`] a resumed high stream can stay high through an
//!   estimate drop;
//! - a layer switch counts the old layer's cost until it commits on a
//!   keyframe, and no second switch is stacked on its track.
//!
//! There is no periodic tick. An allocation runs when a receiver's estimate
//! arrives, its tracks or ceiling change, or a switch commits, and at the one
//! [`LayerSelector::next_wake`] instant of a receiver waiting for something:
//! the hold's end, the confirmation's next sample, the moment a layer's rate
//! is first measured, or, with a step up left and no hold, the moment its
//! estimate has settled and every [`RATE_WINDOW`] after it, as the rates
//! move. The estimator is silent on a steady link, so its events cannot be
//! the clock.
//!
//! A receiver the selector does not manage (a cascade pipe has no
//! estimate) gets the best layer its ceiling allows.

use std::collections::{HashMap, HashSet, VecDeque};
use std::time::{Duration, Instant};

use str0m::format::CodecExtra;
use str0m::media::{MediaTime, Mid, Rid};

use super::room::ParticipantId;

/// A layer that sent nothing for this long no longer flows. The selector
/// notices on its next event (a frame of the track), not at its own deadline.
/// A steady sender's frames come at most 0.4 s apart (15 fps; 106 000 frame
/// intervals of the test senders' outbound-rtp stats, none between 0.4 and
/// 1.5 s). The only longer silences, 10 in 6 e2e runs, lasted 1.5 to 1.6 s, on
/// every layer of one sender at once: the sending process stalled as a new
/// encoder started. A 1 s timeout drops the other layers' receivers a step at
/// each such stall; a layer that returns after the timeout is measured and
/// held again before it is upgraded to.
const LAYER_TIMEOUT: Duration = Duration::from_secs(2);
/// The shortest time between two keyframe requests for one layer. A keyframe
/// of the test senders is at most about twice a steady frame and leaves the
/// sender within a frame or two, so a request twice a second at most does not
/// stack keyframes: of 1 391 keyframes in 6 e2e runs, 46 came within 500 ms of
/// the one before (17 at a stream's start, the rest on every layer at once),
/// and none was followed by a gap in the frames.
const KEYFRAME_REQUEST_INTERVAL: Duration = Duration::from_millis(500);
/// A layer's bitrate is the bytes of this long a window. Keyframes count, so
/// a window must be long enough to smooth one and a sender's stall. The test
/// senders' high layer (1.5 Mbit/s nominal; payload plus 32 bytes a packet; 64
/// streams in 6 e2e runs) read, over 2 s, 1.54 Mbit/s at p50, 1.68 at p99 and
/// 1.91 at most (1.88 at the p99 of the worst stream, 1.25 times nominal); over
/// 1 s 1.73 at p99 but 2.75 at most (2.60 at the p99 of the worst stream, 1.7
/// times); over 3 s 1.65 at p99 and 1.73 at most.
const RATE_WINDOW: Duration = Duration::from_secs(2);
/// Bytes the wire adds to each RTP packet (header and extensions, SRTP tag),
/// counted into a layer's cost once per packet.
const PACKET_OVERHEAD_BYTES: u64 = 32;
/// An upgrade needs an estimate this many times the traffic with the new
/// layer. With forwarded cost C and fixed traffic F an upgrade needs
/// E >= H * (C + F + step) when its hold starts; the latest estimate at the
/// hold's end needs only E >= C + F + step, as does the start of a hold on an
/// estimate that is [`ESTIMATE_SETTLED`] old.
/// On loopback, which has no bottleneck, the
/// app-limited estimate stays within about 1.5 times the traffic acked (the
/// estimator's ramp-up bound): at full state it read 1.2 times the traffic at
/// p10 and 1.5 at p50, so a rule that steps down above the traffic is
/// unstable. H only keeps an upgrade from landing on the traffic. A lower H
/// was measured worse: at 1.05 (with an immediate step-down line at 0.85 of
/// the traffic) upgrades landed on the line and stepped straight back down,
/// and e9 on a loaded host passed 9 of 12 runs, against 10 of 12 at 1.25.
const UPGRADE_HEADROOM: f64 = 1.25;
/// Step down at once when E is at or under this fraction of C + F.
///
/// A network cut, and a shaped link that is still being sent the high
/// layers, land here. The step is backdated by [`STEP_DOWN_CONFIRM`], so
/// the next layer does not wait while the collapse continues. A loopback
/// send-rate spike bottomed just above this line; that spike is a single
/// rate window and does not step down.
const STEP_DOWN_IMMEDIATE: f64 = 0.50;
/// How long a shortfall strictly under the traffic must show before a step,
/// unless it has collapsed.
///
/// Two fresh [`RATE_WINDOW`]s after the one that armed the shortfall. That
/// window is `(since - RATE_WINDOW, since]`. The next one,
/// `(since, since + RATE_WINDOW]`, already shares no packets with it: a
/// packet timestamped at `since` is age [`RATE_WINDOW`] one window later,
/// and [`Meter::rate`] drops it. Sampling that window does not step. One
/// fresh window is the send-rate spike this wait exists to ignore. The
/// step is at `since + 2 * RATE_WINDOW`, after
/// `(since + RATE_WINDOW, since + 2 * RATE_WINDOW]` as well. A cap that
/// holds, moderate (about 0.6 to 0.80 of the traffic) or mild (under the
/// traffic, including a reading that stays on str0m's 0.85 overuse floor),
/// is still there. At the traffic the estimate of a link with no bottleneck
/// settles, and that is not a cap. No second meter.
const STEP_DOWN_CONFIRM: Duration = Duration::from_secs(4);
/// How long after an estimate first covers an upgrade it is decided.
///
/// Long enough for a probe that read more than the link carries to be taken
/// back: overuse lowers the estimate within a second or two, and the hold's
/// end checks the latest estimate against the traffic with the step. It is one
/// [`RATE_WINDOW`], and under [`STEP_DOWN_CONFIRM`], so a hold cannot span a
/// shortfall that stepped down.
const UPGRADE_HOLD: Duration = Duration::from_secs(2);
/// An estimate that no report has replaced for this long needs no headroom to
/// start a hold.
///
/// str0m reports an estimate when it moves, and probes a receiver that sends
/// under it every 5 s, so one that stood for two such intervals is all the
/// transport will say. A burst of loss (a loaded host is enough) stops str0m
/// probing: in the e2e runs that stayed on a low layer, the estimate stood at
/// 1.0 to 1.15 times the traffic with the last step for the rest of the call,
/// under [`UPGRADE_HEADROOM`] on a network with nothing in the way.
const ESTIMATE_SETTLED: Duration = Duration::from_secs(10);
/// What each forwarded audio track is budgeted at least.
const AUDIO_RESERVE_BPS: u64 = 64_000;
/// The layers' rids, lowest first. A layer's rank is its index.
const LAYERS: [&str; 3] = ["low", "medium", "high"];
const HIGHEST: usize = LAYERS.len() - 1;

/// One video track a participant sends.
type Track = (ParticipantId, Mid);

/// What to do with one packet for one receiver.
#[derive(Debug, PartialEq, Eq)]
pub(crate) struct Route {
    pub forward: bool,
    /// Ask the sender for a keyframe on this layer.
    pub request_keyframe: Option<Rid>,
}

#[derive(Default)]
pub(crate) struct LayerSelector {
    /// What each track sends, measured.
    meters: HashMap<Track, TrackMeters>,
    /// What each receiver is budgeted.
    receivers: HashMap<ParticipantId, Receiver>,
    /// Bitrates the receivers' transports should probe for, changed since
    /// [`Self::take_demands`].
    demands: HashMap<ParticipantId, u64>,
    /// The layer each receiver gets of each track.
    forwarding: HashMap<(ParticipantId, Track), Rid>,
    /// When a keyframe was last asked for, per layer (`None`: a sender
    /// without simulcast).
    last_request: HashMap<(Track, Option<Rid>), Instant>,
    /// Each receiver's RTP clock of each track.
    timelines: HashMap<(ParticipantId, Track), Timeline>,
}

/// The packets of one layer (`None`: a track without simulcast, or audio).
struct Meter {
    /// The first packet of this stretch of the layer.
    first: Instant,
    last: Instant,
    /// (arrival, bytes on the wire) of the packets within [`RATE_WINDOW`].
    window: VecDeque<(Instant, u64)>,
}

impl Meter {
    /// A frame of `payload` bytes sent as `packets` RTP packets. Every frame
    /// counts, a keyframe too: keyframes (the codec's cadence, loss recovery,
    /// a receiver's PLI, this selector's own switches) all cross the
    /// receiver's link, and the window smooths a single burst.
    ///
    /// True when this frame starts a new stretch (the layer stopped and
    /// resumed): its rate is unknown for a window.
    fn record(&mut self, now: Instant, payload: usize, packets: u64) -> bool {
        let restarted = now.saturating_duration_since(self.last) >= LAYER_TIMEOUT;
        if restarted {
            // The layer stopped and resumed: a new stretch.
            self.first = now;
            self.window.clear();
        }
        self.last = now;
        self.window
            .push_back((now, payload as u64 + packets * PACKET_OVERHEAD_BYTES));
        while self
            .window
            .front()
            .is_some_and(|(at, _)| now.saturating_duration_since(*at) >= RATE_WINDOW)
        {
            self.window.pop_front();
        }
        restarted
    }

    fn flows(&self, now: Instant) -> bool {
        now.saturating_duration_since(self.last) < LAYER_TIMEOUT
    }

    /// Bits per second over the last [`RATE_WINDOW`], once the layer has
    /// flowed that long.
    fn rate(&self, now: Instant) -> Option<u64> {
        if !self.flows(now) || now.saturating_duration_since(self.first) < RATE_WINDOW {
            return None;
        }
        let bytes: u64 = self
            .window
            .iter()
            .filter(|(at, _)| now.saturating_duration_since(*at) < RATE_WINDOW)
            .map(|(_, bytes)| bytes)
            .sum();
        Some(bytes * 8 * 1000 / RATE_WINDOW.as_millis() as u64)
    }
}

struct TrackMeters {
    audio: bool,
    layers: HashMap<Option<Rid>, Meter>,
    /// Which layers (bit = rank) flowed when the last packet arrived.
    live: u8,
}

impl TrackMeters {
    /// The flowing layers as a bit set by rank.
    fn live_set(&self, now: Instant) -> u8 {
        self.flowing(now)
            .iter()
            .enumerate()
            .filter(|(_, meter)| meter.is_some())
            .fold(0, |set, (rank, _)| set | 1 << rank)
    }

    /// The flowing layers of a simulcast track, by rank.
    fn flowing(&self, now: Instant) -> [Option<&Meter>; LAYERS.len()] {
        std::array::from_fn(|rank| {
            self.layers
                .get(&Some(Rid::from(LAYERS[rank])))
                .filter(|meter| meter.flows(now))
        })
    }

    fn simulcast(&self) -> bool {
        self.layers.keys().any(Option::is_some)
    }
}

/// The highest flowing layer at or below `cap`, else the lowest flowing one.
fn pick(flowing: &[Option<&Meter>], cap: usize) -> Option<usize> {
    (0..=cap.min(HIGHEST))
        .rev()
        .find(|&rank| flowing[rank].is_some())
        .or_else(|| flowing.iter().position(Option::is_some))
}

/// A receiver's bandwidth state.
struct Receiver {
    /// The receiver is budgeted by its estimate (a client peer). Else it gets
    /// the best layer its ceiling allows.
    bwe: bool,
    /// The highest layer rank the receiver asked for.
    ceiling: usize,
    /// The last estimate (bits per second) and whether it can probe.
    /// `None` until the first TWCC event: no upgrade before.
    estimate: Option<(u64, bool, Instant)>,
    /// The tracks the receiver is subscribed to and has had packets of.
    tracks: HashSet<Track>,
    /// The highest layer rank the budget allows each simulcast track.
    caps: HashMap<Track, usize>,
    /// When the pending upgrade hold started ([`UPGRADE_HOLD`]); one per
    /// receiver.
    hold_since: Option<Instant>,
    /// Since when the estimate has been strictly under the traffic. A
    /// committed switch does not clear it: the shortfall is the estimate's,
    /// and the next layer steps as soon as [`STEP_DOWN_CONFIRM`] has elapsed.
    /// A collapse backdates it by that long.
    under_since: Option<Instant>,
    /// When the next allocation is due without an event.
    wake: Option<Instant>,
    /// The last probing demand handed out.
    demand: u64,
}

impl Default for Receiver {
    fn default() -> Self {
        Self {
            bwe: false,
            ceiling: HIGHEST,
            estimate: None,
            tracks: HashSet::new(),
            caps: HashMap::new(),
            hold_since: None,
            under_since: None,
            wake: None,
            demand: 0,
        }
    }
}

impl Receiver {
    /// The cap of a track: the budget's, or the start (lowest layer for a
    /// budgeted receiver). Never above the ceiling.
    fn cap(&self, track: &Track) -> usize {
        let cap = self
            .caps
            .get(track)
            .copied()
            .unwrap_or(if self.bwe { 0 } else { HIGHEST });
        cap.min(self.ceiling)
    }
}

/// Set a receiver's cap of a track, and log a change with `why` (`None`: a
/// fallback committed).
fn set_cap(
    receiver: &ParticipantId,
    state: &mut Receiver,
    track: &Track,
    rank: usize,
    why: Option<CapReason>,
) {
    let old = state.cap(track);
    state.caps.insert(track.clone(), rank);
    if old != rank {
        log::debug!(
            "SFU layers: receiver {} track {}/{}: cap {} -> {} ({})",
            receiver,
            track.0,
            track.1,
            LAYERS[old],
            LAYERS[rank],
            why.map_or_else(
                || "a fallback committed".to_string(),
                |w| format!(
                    "estimate {} bit/s, fixed {}, spent {}, layer rates low/medium/high {:?}",
                    w.estimate, w.fixed, w.spent, w.rates
                )
            ),
        );
    }
}

/// What a budget decision rests on, for the log.
struct CapReason {
    estimate: u64,
    fixed: u64,
    spent: u64,
    /// The track's layers' measured rates, by rank.
    rates: [Option<u64>; LAYERS.len()],
}

impl CapReason {
    fn new(
        estimate: u64,
        fixed: u64,
        spent: u64,
        flowing: &[Option<&Meter>],
        now: Instant,
    ) -> Self {
        Self {
            estimate,
            fixed,
            spent,
            rates: std::array::from_fn(|rank| flowing[rank].and_then(|m| m.rate(now))),
        }
    }
}

/// A stable order of tracks, for ties.
fn track_key(track: &Track) -> (u64, Mid) {
    (track.0 .0, track.1)
}

/// Where a receiver's RTP clock of one track stands.
struct Timeline {
    /// The layer the clock follows now.
    rid: Rid,
    /// Added to that layer's RTP time.
    offset: i64,
    /// The last RTP time the receiver got, and when.
    last: u64,
    last_at: Instant,
}

/// Whether a frame is a keyframe, when the codec says.
pub(crate) fn is_keyframe(extra: &CodecExtra) -> Option<bool> {
    match extra {
        CodecExtra::Vp8(e) => Some(e.is_keyframe),
        CodecExtra::H264(e) => Some(e.is_keyframe),
        _ => None,
    }
}

impl LayerSelector {
    /// Record a frame of `track`: `payload` bytes in `packets` RTP packets,
    /// on layer `rid`; every frame counts, keyframes too (see [`Meter::record`]).
    /// Call once per frame, before [`Self::route`].
    ///
    /// A change in the set of flowing layers of the track (one started, or
    /// one stopped) runs the allocation of the track's receivers: a layer
    /// that arrives after the last allocation is an upgrade candidate the
    /// estimator's silence would never reveal.
    #[allow(clippy::too_many_arguments)]
    pub fn observe(
        &mut self,
        now: Instant,
        track: &Track,
        rid: Option<&Rid>,
        payload: usize,
        packets: u64,
        audio: bool,
    ) {
        let meters = self
            .meters
            .entry(track.clone())
            .or_insert_with(|| TrackMeters {
                audio,
                layers: HashMap::new(),
                live: 0,
            });
        let restarted = meters
            .layers
            .entry(rid.copied())
            .or_insert_with(|| Meter {
                first: now,
                last: now,
                window: VecDeque::new(),
            })
            .record(now, payload, packets);
        let live = meters.live_set(now);
        let before = std::mem::replace(&mut meters.live, live);
        // A layer that stopped and came back has no rate for a window: the
        // allocation of its receivers runs now, and arms its wake for then.
        if live == before {
            if restarted {
                self.allocate_track_receivers(now, track);
            }
            return;
        }
        log::debug!(
            "SFU layers: track {}/{}: live layers {:03b} -> {:03b} (bit 0 low, 1 medium, 2 high)",
            track.0,
            track.1,
            before,
            live
        );
        self.allocate_track_receivers(now, track);
    }

    /// Run the allocation of every budgeted receiver of `track`.
    fn allocate_track_receivers(&mut self, now: Instant, track: &Track) {
        let affected: Vec<ParticipantId> = self
            .receivers
            .iter()
            .filter(|(_, r)| r.bwe && r.tracks.contains(track))
            .map(|(id, _)| id.clone())
            .collect();
        for id in affected {
            self.allocate(now, &id);
        }
    }

    /// `receiver` is a client peer: its transport reports an estimate, and
    /// its layers follow the budget. Call when the peer is added.
    pub fn set_bwe(&mut self, receiver: &ParticipantId) {
        self.receivers.entry(receiver.clone()).or_default().bwe = true;
    }

    /// `receiver`'s transport estimated `bps` of available bandwidth, and
    /// whether it can probe for more (str0m's `BweKind::Twcc`).
    pub fn set_estimate(
        &mut self,
        now: Instant,
        receiver: &ParticipantId,
        bps: u64,
        can_probe: bool,
    ) {
        self.receivers.entry(receiver.clone()).or_default().estimate = Some((bps, can_probe, now));
        self.allocate(now, receiver);
    }

    /// `receiver` asked for at most the layer named by `preference` (`low`,
    /// `medium`; `high`, `auto` and anything else leave the budget to decide).
    pub fn set_ceiling(&mut self, now: Instant, receiver: &ParticipantId, preference: &str) {
        let ceiling = match preference {
            "low" => 0,
            "medium" => 1,
            _ => HIGHEST,
        };
        let state = self.receivers.entry(receiver.clone()).or_default();
        if state.ceiling == ceiling {
            return;
        }
        state.ceiling = ceiling;
        // A raised ceiling does not jump to a layer the budget never allowed.
        for cap in state.caps.values_mut() {
            *cap = (*cap).min(ceiling);
        }
        state.hold_since = None;
        self.allocate(now, receiver);
    }

    /// The receivers' probing demands that changed since the last call: the
    /// estimate (bits per second) that would let each go to its highest
    /// permitted layers, with an upgrade's headroom.
    pub fn take_demands(&mut self) -> HashMap<ParticipantId, u64> {
        std::mem::take(&mut self.demands)
    }

    /// The earliest instant a receiver's allocation is due without an event.
    pub fn next_wake(&self) -> Option<Instant> {
        self.receivers.values().filter_map(|r| r.wake).min()
    }

    /// Run the allocations whose [`Self::next_wake`] has come.
    pub fn run_due(&mut self, now: Instant) {
        let due: Vec<ParticipantId> = self
            .receivers
            .iter()
            .filter(|(_, r)| r.wake.is_some_and(|at| at <= now))
            .map(|(id, _)| id.clone())
            .collect();
        for id in due {
            self.allocate(now, &id);
        }
    }

    /// `receiver`'s tracks changed, or a switch committed: the hold starts
    /// over, and the budget is applied.
    fn restart(&mut self, now: Instant, receiver: &ParticipantId) {
        if let Some(state) = self.receivers.get_mut(receiver) {
            state.hold_since = None;
        }
        self.allocate(now, receiver);
    }

    /// Apply `receiver`'s budget to its tracks.
    fn allocate(&mut self, now: Instant, receiver: &ParticipantId) {
        let Some(mut state) = self.receivers.remove(receiver) else {
            return;
        };
        let demand = self.apply_budget(now, receiver, &mut state);
        if demand != state.demand {
            state.demand = demand;
            self.demands.insert(receiver.clone(), demand);
        }
        self.receivers.insert(receiver.clone(), state);
    }

    /// One allocation run; the probing demand.
    fn apply_budget(&self, now: Instant, receiver: &ParticipantId, state: &mut Receiver) -> u64 {
        /// A simulcast video track of the receiver.
        struct Video<'a> {
            track: Track,
            flowing: [Option<&'a Meter>; LAYERS.len()],
            /// The layer the budget and ceiling pick now.
            current: usize,
            /// The layer's cost, until a switch commits the old layer's.
            cost: u64,
            pending: bool,
            /// The cost is measured (else it counts as 0).
            known: bool,
        }
        let cost_of = |meter: Option<&Meter>| meter.and_then(|m| m.rate(now));

        state.wake = None;
        let mut fixed = 0u64;
        // The earliest first packet of a stretch whose rate is not known yet.
        let mut unmeasured: Option<Instant> = None;
        let mut videos: Vec<Video> = Vec::new();
        for track in &state.tracks {
            let Some(meters) = self.meters.get(track) else {
                continue;
            };
            if meters.audio {
                let meter = meters.layers.get(&None).filter(|m| m.flows(now));
                if let Some(meter) = meter {
                    fixed += AUDIO_RESERVE_BPS.max(meter.rate(now).unwrap_or(0));
                    // Until measured, audio counts at its reserve: run again
                    // when its rate is known.
                    if meter.rate(now).is_none() {
                        unmeasured =
                            Some(unmeasured.map_or(meter.first, |at: Instant| at.min(meter.first)));
                    }
                }
            } else if !meters.simulcast() {
                let meter = meters.layers.get(&None).filter(|m| m.flows(now));
                fixed += cost_of(meter).unwrap_or(0);
                // A video of no layers costs nothing until measured.
                if let Some(meter) = meter.filter(|m| m.rate(now).is_none()) {
                    unmeasured =
                        Some(unmeasured.map_or(meter.first, |at: Instant| at.min(meter.first)));
                }
            } else {
                let flowing = meters.flowing(now);
                let Some(current) = pick(&flowing, state.cap(track)) else {
                    continue;
                };
                // The old layer flows until the switch commits.
                let forwarded = self
                    .forwarding
                    .get(&(receiver.clone(), track.clone()))
                    .and_then(|rid| LAYERS.iter().position(|name| Rid::from(*name) == *rid))
                    .filter(|&rank| flowing[rank].is_some());
                let counted = forwarded.unwrap_or(current);
                videos.push(Video {
                    track: track.clone(),
                    flowing,
                    current,
                    cost: cost_of(flowing[counted]).unwrap_or(0),
                    known: cost_of(flowing[counted]).is_some(),
                    pending: forwarded.is_some_and(|rank| rank != current),
                });
            }
        }
        videos.sort_by_key(|v| track_key(&v.track));

        // What it takes for each track to climb to its highest permitted
        // layer: the most a layer on the way costs, as a middle layer can
        // measure above the top one.
        let highest: u64 = videos
            .iter()
            .map(|v| {
                let top = pick(&v.flowing, state.ceiling).unwrap_or(v.current);
                (0..=top)
                    .filter_map(|rank| cost_of(v.flowing[rank]))
                    .max()
                    .unwrap_or(0)
            })
            .sum();
        // The estimate at which the last permitted upgrade passes: the
        // smallest E with `E >= H * (highest + fixed)`.
        let demand = (UPGRADE_HEADROOM * (highest + fixed) as f64).ceil() as u64;

        // A layer's rate is known a window after its first packet. Until then
        // it counts as nothing: run again when the first is measured, so the
        // demand and the upgrade candidates see it.
        if state.bwe {
            let layers = videos.iter().flat_map(|v| {
                // Up to the layer it forwards now, which a lowered
                // ceiling may leave above the highest permitted.
                let top = pick(&v.flowing, state.ceiling)
                    .unwrap_or(v.current)
                    .max(v.current);
                (0..=top).filter_map(|rank| {
                    let meter = v.flowing[rank]?;
                    meter.rate(now).is_none().then_some(meter.first)
                })
            });
            state.wake = layers
                .chain(unmeasured)
                .min()
                .map(|first| first + RATE_WINDOW);
        }

        let Some((estimate, can_probe, reported)) = state.estimate.filter(|_| state.bwe) else {
            state.hold_since = None;
            state.under_since = None;
            return demand;
        };
        let spent: u64 = videos.iter().map(|v| v.cost).sum();
        let traffic = spent + fixed;
        // What a run that grants nothing was judged on; a change of cap logs
        // itself.
        log::trace!(
            "SFU budget: receiver {receiver}: estimate {estimate} (reported {} ms ago, \
             can probe {can_probe}), traffic {traffic}, hold {:?} ms, layers {:?}",
            now.saturating_duration_since(reported).as_millis(),
            state
                .hold_since
                .map(|at| now.saturating_duration_since(at).as_millis()),
            videos
                .iter()
                .map(|v| (v.current, v.flowing.map(cost_of)))
                .collect::<Vec<_>>(),
        );

        // A shortfall is an estimate strictly under the traffic. At the
        // traffic a link with no bottleneck settles, and that is not a cap.
        // At or under half, step now and backdate so the next layer does not
        // wait. Otherwise two fresh rate windows have to agree. Downlink
        // loss is not consulted: str0m's only sample is the 30 s stats
        // event, and a NACK in it may predate this shortfall.
        let short = traffic > 0 && (estimate as f64) < traffic as f64;
        let collapsed = traffic > 0 && (estimate as f64) <= traffic as f64 * STEP_DOWN_IMMEDIATE;
        if short {
            // A dip keeps the upgrade hold. A collapse ends it, so does an
            // estimator that cannot probe, and so does its end finding the
            // estimate under the traffic: nothing is granted.
            let hold_end = state.hold_since.map(|since| since + UPGRADE_HOLD);
            let hold_end = hold_end.filter(|&end| can_probe && !collapsed && now < end);
            if hold_end.is_none() {
                state.hold_since = None;
            }
            let since = if collapsed {
                now.checked_sub(STEP_DOWN_CONFIRM).unwrap_or(now)
            } else {
                *state.under_since.get_or_insert(now)
            };
            state.under_since = Some(since);
            let due = since + STEP_DOWN_CONFIRM;
            if now < due {
                // `(since, since + RATE_WINDOW]` shares no packets with the
                // window that armed this. One such window does not step.
                // The step is one window later.
                let sample = if now < since + RATE_WINDOW {
                    since + RATE_WINDOW
                } else {
                    due
                };
                state.wake = [state.wake, Some(sample), hold_end]
                    .into_iter()
                    .flatten()
                    .min();
                return demand;
            }
            let lowered = videos
                .iter()
                .filter(|v| !v.pending)
                .filter_map(|v| {
                    let lower = (0..v.current).rev().find(|&r| v.flowing[r].is_some())?;
                    let saving = v
                        .cost
                        .saturating_sub(cost_of(v.flowing[lower]).unwrap_or(0));
                    Some((saving, v, lower))
                })
                // The largest saving; the first of the stable order on a tie.
                .reduce(|best, next| if next.0 > best.0 { next } else { best });
            if let Some((_, video, lower)) = lowered {
                set_cap(
                    receiver,
                    state,
                    &video.track,
                    lower,
                    Some(CapReason::new(estimate, fixed, spent, &video.flowing, now)),
                );
            }
            return demand;
        }
        state.under_since = None;

        // At or above the traffic: look for an upgrade, never while a switch is pending,
        // before the transport can probe, or while a forwarded track's cost is
        // unknown (audio, video or a layer not measured yet counts as 0 or as
        // its reserve, so the budget would be judged on too little).
        if !can_probe || videos.iter().any(|v| v.pending || !v.known) || unmeasured.is_some() {
            state.hold_since = None;
            return demand;
        }
        // The cheapest step up; the first of the stable order of tracks on a tie.
        let cheapest = videos
            .iter()
            .filter_map(|v| {
                let higher = (v.current + 1..=state.ceiling.min(HIGHEST))
                    .find(|&r| v.flowing[r].is_some())?;
                let meter = v.flowing[higher]?;
                let cost = meter.rate(now)?;
                Some((cost.saturating_sub(v.cost), v, higher))
            })
            .min_by_key(|(delta, _, _)| *delta);
        let Some((delta, video, higher)) = cheapest else {
            state.hold_since = None;
            return demand;
        };
        // A hold starts when the estimate covers the step, with headroom while
        // the estimate still moves. A later dip keeps it.
        let settled = reported + ESTIMATE_SETTLED;
        let headroom = if now < settled { UPGRADE_HEADROOM } else { 1.0 };
        let fits = estimate as f64 >= headroom * (traffic + delta) as f64;
        // When nothing is held or granted, no report may follow: look again
        // when this one has settled, and from then on as the rates move.
        let again = if now < settled {
            settled
        } else {
            now + RATE_WINDOW
        };
        if state.hold_since.is_none() && !fits {
            state.wake = Some(state.wake.map_or(again, |at| at.min(again)));
            return demand;
        }
        let since = *state.hold_since.get_or_insert(now);
        let due = since + UPGRADE_HOLD;
        if now < due {
            state.wake = Some(state.wake.map_or(due, |at| at.min(due)));
            return demand;
        }
        // The hold is over: grant the one step if the latest estimate covers
        // the traffic with it.
        state.hold_since = None;
        if estimate >= traffic + delta {
            set_cap(
                receiver,
                state,
                &video.track,
                higher,
                Some(CapReason::new(estimate, fixed, spent, &video.flowing, now)),
            );
        } else {
            state.wake = Some(state.wake.map_or(again, |at| at.min(again)));
        }
        demand
    }

    /// Decide whether `receiver` gets a packet of `track` on layer `rid`.
    /// `keyframe` is [`is_keyframe`] of the packet's frame.
    pub fn route(
        &mut self,
        now: Instant,
        receiver: &ParticipantId,
        track: &Track,
        rid: Option<&Rid>,
        keyframe: Option<bool>,
    ) -> Route {
        if !self
            .receivers
            .get(receiver)
            .is_some_and(|r| r.tracks.contains(track))
        {
            self.receivers
                .entry(receiver.clone())
                .or_default()
                .tracks
                .insert(track.clone());
            self.restart(now, receiver);
        }
        let Some(&rid) = rid else {
            return Route {
                forward: true,
                request_keyframe: None,
            };
        };
        let wanted = self
            .receivers
            .get(receiver)
            .zip(self.meters.get(track))
            .and_then(|(state, meters)| pick(&meters.flowing(now), state.cap(track)))
            .map_or(rid, |rank| Rid::from(LAYERS[rank]));

        let key = (receiver.clone(), track.clone());
        let current = self.forwarding.get(&key).copied();
        if current == Some(wanted) {
            return Route {
                forward: rid == wanted,
                request_keyframe: None,
            };
        }
        // A switch: take the new layer at its next keyframe. A codec that
        // does not mark keyframes switches at once and asks for one.
        if rid == wanted && keyframe != Some(false) {
            self.forwarding.insert(key, wanted);
            // A fallback below the cap (its layer stopped) lowers the cap to
            // what flows: the layer that returns earns its upgrade again,
            // through the measurement, the hold and `can_probe`.
            if let (Some(state), Some(rank)) = (
                self.receivers.get_mut(receiver),
                LAYERS.iter().position(|name| Rid::from(*name) == wanted),
            ) {
                if state.bwe && rank < state.cap(track) {
                    set_cap(receiver, state, track, rank, None);
                }
            }
            let request_keyframe = if keyframe.is_none() {
                self.throttle(now, track, wanted)
            } else {
                None
            };
            // The switch is done: its new cost counts, and the budget runs.
            self.restart(now, receiver);
            return Route {
                forward: true,
                request_keyframe,
            };
        }
        Route {
            forward: current == Some(rid),
            request_keyframe: self.throttle(now, track, wanted),
        }
    }

    /// The RTP time `receiver` gets for a packet of `track` that
    /// [`Self::route`] forwarded, arriving at `at`.
    ///
    /// Each layer is its own RTP stream with its own random timestamp base,
    /// but a receiver gets every layer on one stream. Forwarded as they are,
    /// a layer switch would jump the receiver's clock by up to 2^32 ticks,
    /// and a receiver schedules decoding by that clock: it holds or drops
    /// frames until its timing recovers. So the receiver's clock follows
    /// one layer at a time, and a switch carries it on from the last frame
    /// by the time that passed since.
    pub fn rtp_time(
        &mut self,
        at: Instant,
        receiver: &ParticipantId,
        track: &Track,
        rid: Option<&Rid>,
        time: MediaTime,
    ) -> MediaTime {
        let Some(&rid) = rid else {
            return time;
        };
        let input = time.numer() as i64;
        let key = (receiver.clone(), track.clone());
        let timeline = self.timelines.entry(key).or_insert(Timeline {
            rid,
            offset: 0,
            last: time.numer(),
            last_at: at,
        });
        if timeline.rid != rid {
            let elapsed = at.saturating_duration_since(timeline.last_at);
            let ticks = (elapsed.as_secs_f64() * f64::from(time.denom())).round() as i64;
            timeline.offset = timeline.last as i64 + ticks.max(1) - input;
            timeline.rid = rid;
        }
        let output = (input + timeline.offset).max(0) as u64;
        if output >= timeline.last {
            timeline.last = output;
            timeline.last_at = at;
        }
        MediaTime::new(output, time.frequency())
    }

    /// The layer `receiver` gets of `track`, for its keyframe requests.
    pub fn layer_of(&self, receiver: &ParticipantId, track: &Track) -> Option<Rid> {
        self.forwarding
            .get(&(receiver.clone(), track.clone()))
            .copied()
    }

    /// A video packet of `track` on layer `rid` came after a gap in its
    /// sequence (str0m's `contiguous == false`, e.g. after an outage): the
    /// receivers' decoders may have lost a reference frame and need a
    /// keyframe. Whether to ask the sender for one on that layer now.
    pub fn gap(&mut self, now: Instant, track: &Track, rid: Option<&Rid>) -> bool {
        self.may_request(now, track, rid.copied())
    }

    /// Drop all state of a participant that left, as sender and as receiver.
    pub fn forget(&mut self, now: Instant, participant: &ParticipantId) {
        self.meters.retain(|(sender, _), _| sender != participant);
        self.receivers.remove(participant);
        self.demands.remove(participant);
        let affected: Vec<ParticipantId> = self
            .receivers
            .iter_mut()
            .filter_map(|(id, state)| {
                let before = state.tracks.len();
                state.tracks.retain(|(sender, _)| sender != participant);
                state.caps.retain(|(sender, _), _| sender != participant);
                (state.tracks.len() != before).then(|| id.clone())
            })
            .collect();
        for id in affected {
            self.restart(now, &id);
        }
        self.forwarding
            .retain(|(receiver, (sender, _)), _| receiver != participant && sender != participant);
        self.last_request
            .retain(|((sender, _), _), _| sender != participant);
        self.timelines
            .retain(|(receiver, (sender, _)), _| receiver != participant && sender != participant);
    }

    fn throttle(&mut self, now: Instant, track: &Track, rid: Rid) -> Option<Rid> {
        self.may_request(now, track, Some(rid)).then_some(rid)
    }

    /// Whether a keyframe request for `rid` of `track` is due, recording it
    /// when it is: at most one per [`KEYFRAME_REQUEST_INTERVAL`].
    fn may_request(&mut self, now: Instant, track: &Track, rid: Option<Rid>) -> bool {
        let key = (track.clone(), rid);
        if let Some(last) = self.last_request.get(&key) {
            if now.duration_since(*last) < KEYFRAME_REQUEST_INTERVAL {
                return false;
            }
        }
        self.last_request.insert(key, now);
        true
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const SENDER: ParticipantId = ParticipantId(1);
    const RECEIVER: ParticipantId = ParticipantId(2);

    fn track() -> Track {
        (SENDER, Mid::from("1"))
    }

    /// A sender with `layers` flowing at `now`.
    fn selector(now: Instant, layers: &[&str]) -> LayerSelector {
        let mut s = LayerSelector::default();
        for layer in layers {
            s.observe(now, &track(), Some(&Rid::from(*layer)), 1000, 1, false);
        }
        s
    }

    fn route(
        s: &mut LayerSelector,
        now: Instant,
        rid: &str,
        keyframe: bool,
        pref: Option<&str>,
    ) -> Route {
        s.observe(now, &track(), Some(&Rid::from(rid)), 1000, 1, false);
        // The receiver is not budgeted: its ceiling is its preference.
        s.set_ceiling(now, &RECEIVER, pref.unwrap_or("auto"));
        s.route(
            now,
            &RECEIVER,
            &track(),
            Some(&Rid::from(rid)),
            Some(keyframe),
        )
    }

    const FORWARD: Route = Route {
        forward: true,
        request_keyframe: None,
    };
    const DROP: Route = Route {
        forward: false,
        request_keyframe: None,
    };

    #[test]
    fn a_sender_without_simulcast_always_passes() {
        let mut s = LayerSelector::default();
        let now = Instant::now();
        assert_eq!(
            s.route(now, &RECEIVER, &track(), None, Some(false)),
            FORWARD
        );
    }

    #[test]
    fn the_preferred_layer_starts_at_a_keyframe() {
        let now = Instant::now();
        let mut s = selector(now, &["high", "medium", "low"]);
        let first = route(&mut s, now, "low", false, Some("low"));
        assert_eq!(
            first,
            Route {
                forward: false,
                request_keyframe: Some(Rid::from("low"))
            }
        );
        assert_eq!(route(&mut s, now, "high", true, Some("low")), DROP);
        assert_eq!(route(&mut s, now, "low", true, Some("low")), FORWARD);
        assert_eq!(route(&mut s, now, "low", false, Some("low")), FORWARD);
        assert_eq!(route(&mut s, now, "medium", true, Some("low")), DROP);
        assert_eq!(s.layer_of(&RECEIVER, &track()), Some(Rid::from("low")));
    }

    #[test]
    fn a_switch_keeps_the_old_layer_until_the_new_one_has_a_keyframe() {
        let now = Instant::now();
        let mut s = selector(now, &["high", "low"]);
        assert_eq!(route(&mut s, now, "high", true, None), FORWARD);
        // The receiver now asks for low.
        assert_eq!(
            route(&mut s, now, "low", false, Some("low")),
            Route {
                forward: false,
                request_keyframe: Some(Rid::from("low"))
            }
        );
        assert_eq!(route(&mut s, now, "high", false, Some("low")), FORWARD);
        assert_eq!(route(&mut s, now, "low", true, Some("low")), FORWARD);
        assert_eq!(route(&mut s, now, "high", false, Some("low")), DROP);
    }

    #[test]
    fn a_missing_layer_falls_back_below_then_above() {
        let now = Instant::now();
        // The encoder sends two layers only: medium is preferred below high.
        let mut s = selector(now, &["medium", "low"]);
        assert_eq!(route(&mut s, now, "medium", true, Some("high")), FORWARD);
        // Only high flows: low takes the nearest layer above.
        let mut s = selector(now, &["high"]);
        assert_eq!(route(&mut s, now, "high", true, Some("low")), FORWARD);
    }

    #[test]
    fn a_layer_that_stops_is_replaced() {
        let start = Instant::now();
        let mut s = selector(start, &["high", "low"]);
        assert_eq!(route(&mut s, start, "high", true, None), FORWARD);
        // High stops (bandwidth); a second later only low flows.
        let later = start + LAYER_TIMEOUT + Duration::from_millis(1);
        assert_eq!(route(&mut s, later, "low", true, None), FORWARD);
    }

    #[test]
    fn keyframe_requests_are_throttled_per_layer() {
        let now = Instant::now();
        let mut s = selector(now, &["high", "low"]);
        assert!(route(&mut s, now, "low", false, Some("low"))
            .request_keyframe
            .is_some());
        assert!(route(&mut s, now, "low", false, Some("low"))
            .request_keyframe
            .is_none());
        let later = now + KEYFRAME_REQUEST_INTERVAL;
        assert!(route(&mut s, later, "low", false, Some("low"))
            .request_keyframe
            .is_some());
    }

    #[test]
    fn a_codec_without_keyframe_marks_switches_at_once_and_asks_for_one() {
        let now = Instant::now();
        let mut s = selector(now, &["high"]);
        s.observe(now, &track(), Some(&Rid::from("high")), 1000, 1, false);
        let routed = s.route(now, &RECEIVER, &track(), Some(&Rid::from("high")), None);
        assert_eq!(
            routed,
            Route {
                forward: true,
                request_keyframe: Some(Rid::from("high"))
            }
        );
    }

    fn at_90khz(ticks: u64) -> MediaTime {
        MediaTime::from_90khz(ticks)
    }

    /// Forward one frame of `rid` with the sender's RTP time `ticks` at
    /// `at`; the RTP time the receiver gets.
    fn forwarded(s: &mut LayerSelector, at: Instant, rid: &str, ticks: u64) -> u64 {
        s.rtp_time(
            at,
            &RECEIVER,
            &track(),
            Some(&Rid::from(rid)),
            at_90khz(ticks),
        )
        .numer()
    }

    // Each simulcast layer is its own RTP stream with its own random
    // timestamp base: the same capture instant on two layers, from a
    // libwebrtc sender in the e2e suite.
    const HIGH_BASE: u64 = 344_404_849;
    const MEDIUM_BASE: u64 = 3_474_388_391;

    #[test]
    fn a_layer_switch_continues_the_receivers_rtp_clock() {
        let start = Instant::now();
        let mut s = LayerSelector::default();
        let first = forwarded(&mut s, start, "high", HIGH_BASE);
        let high = forwarded(
            &mut s,
            start + Duration::from_millis(66),
            "high",
            HIGH_BASE + 6_000,
        );
        assert_eq!(high - first, 6_000);

        // 100 ms later the receiver switches to medium, whose clock reads
        // three billion ticks apart: the receiver's clock moves on by 100 ms.
        let switched = start + Duration::from_millis(166);
        let medium = forwarded(&mut s, switched, "medium", MEDIUM_BASE + 15_000);
        assert_eq!(medium, high + 9_000);
        // Within the layer, its own spacing.
        let next = forwarded(
            &mut s,
            switched + Duration::from_millis(66),
            "medium",
            MEDIUM_BASE + 21_000,
        );
        assert_eq!(next, medium + 6_000);

        // And back to high after 8 s without any frame (a network switch).
        let back = switched + Duration::from_millis(66) + Duration::from_secs(8);
        let high_again = forwarded(&mut s, back, "high", HIGH_BASE + 747_000);
        assert_eq!(high_again, next + 720_000);
    }

    #[test]
    fn a_layer_that_resumes_keeps_the_senders_spacing() {
        let start = Instant::now();
        let mut s = LayerSelector::default();
        let before = forwarded(&mut s, start, "high", HIGH_BASE);
        // The sender kept capturing through an 8.7 s outage.
        let after = forwarded(
            &mut s,
            start + Duration::from_millis(8_700),
            "high",
            HIGH_BASE + 783_000,
        );
        assert_eq!(after - before, 783_000);
    }

    #[test]
    fn a_sender_without_simulcast_keeps_its_rtp_time() {
        let mut s = LayerSelector::default();
        let time = at_90khz(MEDIUM_BASE);
        assert_eq!(
            s.rtp_time(Instant::now(), &RECEIVER, &track(), None, time),
            time
        );
    }

    #[test]
    fn a_gap_asks_for_a_keyframe_on_its_layer_throttled() {
        let now = Instant::now();
        let high = Rid::from("high");
        let mut s = selector(now, &["high", "low"]);
        assert!(s.gap(now, &track(), Some(&high)));
        // The next packets after the gap ask no more within the interval,
        let soon = now + Duration::from_millis(20);
        assert!(!s.gap(soon, &track(), Some(&high)));
        // and neither does a switch that waits for a keyframe on that layer.
        assert_eq!(route(&mut s, soon, "high", false, Some("high")), DROP);
        // Another layer has its own throttle.
        assert!(s.gap(soon, &track(), Some(&Rid::from("low"))));
        assert!(s.gap(now + KEYFRAME_REQUEST_INTERVAL, &track(), Some(&high)));
        // A sender without simulcast is asked too.
        assert!(s.gap(now, &(SENDER, Mid::from("2")), None));
    }

    #[test]
    fn forget_drops_a_participant_as_sender_and_receiver() {
        let now = Instant::now();
        let mut s = selector(now, &["high"]);
        assert_eq!(route(&mut s, now, "high", true, None), FORWARD);
        s.forget(now, &SENDER);
        assert_eq!(s.layer_of(&RECEIVER, &track()), None);
        assert!(s.meters.is_empty() && s.last_request.is_empty());
        assert!(s.receivers[&RECEIVER].tracks.is_empty());
        forwarded(&mut s, Instant::now(), "high", HIGH_BASE);
        s.forget(now, &RECEIVER);
        assert!(s.receivers.is_empty());
        assert!(s.timelines.is_empty());
    }

    // ---- the bandwidth budget ----

    /// Wire bitrates of the low, medium and high layer.
    const RATES: [u64; 3] = [200_000, 600_000, 1_500_000];
    const BIG_HIGH: [u64; 3] = [200_000, 600_000, 2_500_000];
    const MS10: Duration = Duration::from_millis(10);
    /// Time for a layer's rate to be measured: a window and a little more.
    const WARM_UP_MS: u64 = RATE_WINDOW.as_millis() as u64 + 500;
    /// A packet every 10 ms: a window's worth, and the same warm-up.
    const WINDOW_PACKETS: u32 = RATE_WINDOW.as_millis() as u32 / 10;
    const WARM_UP_PACKETS: u32 = WARM_UP_MS as u32 / 10;

    /// A budgeted receiver of some video tracks, every layer sending at a
    /// steady rate (a packet every 10 ms), and a clock only the test moves.
    struct Sim {
        s: LayerSelector,
        now: Instant,
        tracks: Vec<(Track, [u64; 3])>,
        /// Audio tracks, each a packet of 100 bytes every 10 ms.
        audio: Vec<Track>,
    }

    impl Sim {
        fn new(rates: &[[u64; 3]]) -> Sim {
            let mut s = LayerSelector::default();
            s.set_bwe(&RECEIVER);
            let tracks = rates
                .iter()
                .enumerate()
                .map(|(i, r)| ((ParticipantId(10 + i as u64), Mid::from("1")), *r))
                .collect();
            let mut sim = Sim {
                s,
                now: Instant::now(),
                tracks,
                audio: Vec::new(),
            };
            // Long enough for every layer's rate to be measured.
            sim.advance(WARM_UP_MS);
            sim.commit();
            sim
        }

        /// Packets of every layer of every track for `ms`, in steps of 10 ms.
        fn advance(&mut self, ms: u64) {
            self.advance_layers(ms, &[0, 1, 2]);
        }

        /// The same, with only the layers of these ranks sending.
        fn advance_layers(&mut self, ms: u64, ranks: &[usize]) {
            for _ in 0..ms / 10 {
                self.now += MS10;
                for track in &self.audio {
                    self.s.observe(self.now, track, None, 100, 1, true);
                }
                for (track, rates) in &self.tracks {
                    for (rank, rate) in rates.iter().enumerate() {
                        if !ranks.contains(&rank) {
                            continue;
                        }
                        let payload = (rate / 800 - PACKET_OVERHEAD_BYTES) as usize;
                        let rid = Rid::from(LAYERS[rank]);
                        self.s
                            .observe(self.now, track, Some(&rid), payload, 1, false);
                    }
                }
            }
        }

        /// Every layer sends a keyframe: switches that wait for one commit.
        fn commit(&mut self) {
            for (track, _) in self.tracks.clone() {
                for name in LAYERS {
                    let rid = Rid::from(name);
                    self.s
                        .route(self.now, &RECEIVER, &track, Some(&rid), Some(true));
                }
            }
        }

        fn estimate(&mut self, bps: u64, can_probe: bool) {
            self.s.set_estimate(self.now, &RECEIVER, bps, can_probe);
        }

        /// The cap of each track.
        fn caps(&self) -> Vec<usize> {
            self.tracks
                .iter()
                .map(|(t, _)| self.s.receivers[&RECEIVER].cap(t))
                .collect()
        }

        /// Each track's forwarded layer's rank.
        fn forwarded(&self) -> Vec<usize> {
            self.tracks
                .iter()
                .map(|(t, _)| {
                    let rid = self.s.layer_of(&RECEIVER, t).unwrap();
                    LAYERS.iter().position(|n| Rid::from(*n) == rid).unwrap()
                })
                .collect()
        }

        /// Put every track on `rank`, forwarded and allowed.
        fn place(&mut self, rank: usize) {
            let state = self.s.receivers.get_mut(&RECEIVER).unwrap();
            for (track, _) in &self.tracks {
                state.caps.insert(track.clone(), rank);
                self.s
                    .forwarding
                    .insert((RECEIVER, track.clone()), Rid::from(LAYERS[rank]));
            }
        }
    }

    #[test]
    fn a_layers_rate_is_measured_over_a_window_with_the_packet_overhead() {
        let sim = Sim::new(&[RATES]);
        let track = sim.tracks[0].0.clone();
        let meters = &sim.s.meters[&track];
        let rate = |rank: usize| meters.flowing(sim.now)[rank].unwrap().rate(sim.now);
        // The packets' sizes are the layers' wire rates less the overhead.
        assert_eq!([rate(0), rate(1), rate(2)], RATES.map(Some));
        // A layer measured for less than a window has no rate yet.
        let fresh = Instant::now();
        let mut s = LayerSelector::default();
        s.observe(fresh, &track, Some(&Rid::from("low")), 1000, 1, false);
        s.observe(
            fresh + RATE_WINDOW / 2,
            &track,
            Some(&Rid::from("low")),
            1000,
            1,
            false,
        );
        let meter = &s.meters[&track].layers[&Some(Rid::from("low"))];
        assert_eq!(meter.rate(fresh + RATE_WINDOW / 2), None);
        // One that stopped for LAYER_TIMEOUT is gone.
        assert_eq!(meter.rate(fresh + RATE_WINDOW / 2 + LAYER_TIMEOUT), None);
    }

    #[test]
    fn a_budgeted_track_starts_on_the_lowest_layer_and_stays_without_an_estimate() {
        let mut sim = Sim::new(&[RATES]);
        assert_eq!(sim.forwarded(), [0]);
        // No event, no allocation: nothing is pending, whatever the time.
        sim.advance(10_000);
        sim.s.run_due(sim.now);
        assert_eq!(sim.s.next_wake(), None);
        assert_eq!(sim.caps(), [0]);
        // The first estimate that cannot probe allows no upgrade either.
        sim.estimate(10_000_000, false);
        sim.advance(10_000);
        sim.s.run_due(sim.now);
        assert_eq!((sim.s.next_wake(), sim.caps()), (None, vec![0]));
    }

    #[test]
    fn a_falling_estimate_lowers_one_track_one_layer_per_run_the_largest_saving_first() {
        let mut sim = Sim::new(&[RATES, BIG_HIGH, RATES]);
        sim.place(2);
        // 1.5 + 2.5 + 1.5 Mbit/s against an estimate of 4: 0.73 of the
        // traffic, so the step waits out the two windows, and the next run does not.
        sim.estimate(4_000_000, true);
        assert_eq!(sim.caps(), [2, 2, 2]);
        sim.advance(STEP_DOWN_CONFIRM.as_millis() as u64);
        sim.s.run_due(sim.now);
        // The track that saves the most steps down, one layer.
        assert_eq!(sim.caps(), [2, 1, 2]);
        // It has not switched yet: its old cost still counts, so the next
        // run lowers another track. The pending one is left alone, and the
        // tie between the others goes to the lower track id.
        sim.estimate(4_000_000, true);
        assert_eq!(sim.caps(), [1, 1, 2]);
        sim.estimate(4_000_000, true);
        assert_eq!(sim.caps(), [1, 1, 1]);
    }

    #[test]
    fn the_old_layers_cost_counts_until_the_switch_commits() {
        let mut sim = Sim::new(&[RATES, BIG_HIGH]);
        sim.place(2);
        // 1.5 + 2.5 = 4.0 against an estimate of 2.8 (0.70): the two windows,
        // then the big one steps down.
        sim.estimate(2_800_000, true);
        assert_eq!(sim.caps(), [2, 2]);
        sim.advance(STEP_DOWN_CONFIRM.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [2, 1]);
        // With its new cost (1.5 + 0.6 = 2.1) the estimate would carry it, but
        // its high layer still flows: the other track steps down too.
        sim.estimate(2_800_000, true);
        assert_eq!(sim.caps(), [1, 1]);
    }

    #[test]
    fn low_is_the_floor() {
        let mut sim = Sim::new(&[RATES]);
        sim.estimate(0, true);
        sim.estimate(0, true);
        assert_eq!(sim.caps(), [0]);
        assert_eq!(sim.forwarded(), [0]);
    }

    #[test]
    fn audio_is_always_forwarded_and_reserved_before_video() {
        let audio = (ParticipantId(30), Mid::from("2"));
        let mut sim = Sim::new(&[RATES]);
        sim.audio.push(audio.clone());
        sim.advance(WARM_UP_MS);
        sim.place(1);
        assert_eq!(sim.s.route(sim.now, &RECEIVER, &audio, None, None), FORWARD);
        // 0.72 Mbit/s is above medium (0.6) plus the audio's rate
        // (105.6 kbit/s, above the 64 kbit/s reserve): the traffic is 0.706.
        sim.estimate(720_000, true);
        assert_eq!(sim.caps(), [1]);
        // 0.50 Mbit/s is under that traffic and above half of it, so the
        // audio puts it in the confirmed band rather than an immediate drop.
        sim.estimate(500_000, true);
        assert_eq!(sim.caps(), [1]);
        sim.advance(STEP_DOWN_CONFIRM.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [0]);
        // Zero estimate: video at the floor, audio still forwarded.
        sim.estimate(0, true);
        assert_eq!(sim.caps(), [0]);
        assert_eq!(sim.s.route(sim.now, &RECEIVER, &audio, None, None), FORWARD);
    }

    #[test]
    fn a_rising_estimate_upgrades_one_layer_once_after_the_hold() {
        let mut sim = Sim::new(&[RATES]);
        sim.estimate(3_000_000, true);
        let start = sim.now;
        // One event, and the loop is told when to wake.
        assert_eq!(sim.s.next_wake(), Some(start + UPGRADE_HOLD));
        sim.advance(UPGRADE_HOLD.as_millis() as u64 - 10);
        // The same estimate again (an event) does not restart the hold.
        sim.estimate(3_000_000, true);
        sim.s
            .run_due(start + UPGRADE_HOLD - Duration::from_millis(1));
        assert_eq!(sim.caps(), [0]);
        // At the deadline, without any further event: one step up.
        sim.s.run_due(start + UPGRADE_HOLD);
        assert_eq!(sim.caps(), [1]);
        sim.s.run_due(start + UPGRADE_HOLD);
        assert_eq!(sim.caps(), [1]);
        // The new layer is pending: no second step stacks on it.
        assert_eq!(sim.s.next_wake(), None);
    }

    #[test]
    fn each_further_upgrade_needs_a_new_hold_after_the_switch_commits() {
        let mut sim = Sim::new(&[RATES]);
        sim.estimate(3_000_000, true);
        sim.advance(UPGRADE_HOLD.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [1]);
        sim.advance(100);
        sim.commit();
        assert_eq!(sim.forwarded(), [1]);
        let committed = sim.now;
        // The commit started a new hold; it is not the old one.
        assert_eq!(sim.s.next_wake(), Some(committed + UPGRADE_HOLD));
        sim.advance(UPGRADE_HOLD.as_millis() as u64 - 10);
        sim.s
            .run_due(committed + UPGRADE_HOLD - Duration::from_millis(1));
        assert_eq!(sim.caps(), [1]);
        sim.s.run_due(committed + UPGRADE_HOLD);
        assert_eq!(sim.caps(), [2]);
    }

    #[test]
    fn a_dip_keeps_the_hold_and_its_deadline() {
        let mut sim = Sim::new(&[RATES]);
        sim.estimate(3_000_000, true);
        let start = sim.now;
        sim.advance(1_000);
        // Below the headroom line (750k), over the traffic with the step (600k):
        // the same hold, and no upgrade before its end.
        sim.estimate(700_000, true);
        assert_eq!(sim.s.next_wake(), Some(start + UPGRADE_HOLD));
        sim.advance(UPGRADE_HOLD.as_millis() as u64 - 1_010);
        sim.s
            .run_due(start + UPGRADE_HOLD - Duration::from_millis(1));
        assert_eq!(sim.caps(), [0]);
        sim.advance(10);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [1]);
    }

    #[test]
    fn a_ceiling_or_track_change_restarts_the_hold() {
        let mut sim = Sim::new(&[RATES]);
        sim.estimate(3_000_000, true);
        sim.advance(1_000);
        // A ceiling change (low, then back to high) starts the hold over.
        sim.s.set_ceiling(sim.now, &RECEIVER, "low");
        assert_eq!(sim.s.next_wake(), None);
        sim.s.set_ceiling(sim.now, &RECEIVER, "auto");
        assert_eq!(sim.s.next_wake(), Some(sim.now + UPGRADE_HOLD));
        // So does another track appearing.
        sim.advance(1_000);
        let other = (ParticipantId(40), Mid::from("1"));
        sim.s
            .observe(sim.now, &other, Some(&Rid::from("low")), 100, 1, false);
        sim.s.route(
            sim.now,
            &RECEIVER,
            &other,
            Some(&Rid::from("low")),
            Some(true),
        );
        // The hold is dropped, and no new one starts before the new track's
        // cost is known: the wake is that measurement, a window on.
        assert!(sim.s.receivers[&RECEIVER].hold_since.is_none());
        assert_eq!(sim.s.next_wake(), Some(sim.now + RATE_WINDOW));
    }

    /// A receiver as a loaded host's e2e run left it: two senders, one on its
    /// top layer and one on medium, and two audio tracks. The traffic with the
    /// last step is 1.6 + 1.6 + 0.21 = 3.41M, and with headroom 4.27M.
    fn one_step_short(rates: [u64; 3]) -> Sim {
        let mut sim = Sim::new(&[rates, rates]);
        for id in [30, 31] {
            let audio = (ParticipantId(id), Mid::from("2"));
            sim.audio.push(audio.clone());
            sim.advance(10);
            sim.s.route(sim.now, &RECEIVER, &audio, None, None);
        }
        sim.advance(WARM_UP_MS);
        sim.place(1);
        let first = sim.tracks[0].0.clone();
        let state = sim.s.receivers.get_mut(&RECEIVER).unwrap();
        state.caps.insert(first.clone(), 2);
        sim.s
            .forwarding
            .insert((RECEIVER, first), Rid::from(LAYERS[2]));
        sim
    }

    /// Media for `ms`, with the loop running the allocations it was told to.
    fn run_for(sim: &mut Sim, ms: u64) {
        for _ in 0..ms / 10 {
            sim.advance(10);
            sim.s.run_due(sim.now);
        }
    }

    /// After a burst of loss str0m stops probing, and its estimate stands where
    /// the last probe read: over the traffic with the step, under the headroom
    /// line, with no further report. The step is still taken.
    #[test]
    fn an_estimate_that_stands_still_needs_no_headroom() {
        let mut sim = one_step_short([150_000, 540_000, 1_600_000]);
        sim.estimate(3_640_000, true);
        // A fresh reading still needs the headroom.
        run_for(&mut sim, 9_000);
        assert_eq!(sim.caps(), [2, 1]);
        run_for(&mut sim, 6_000);
        assert_eq!(sim.caps(), [2, 2]);

        // One that does not carry the step is not taken, however long it stands.
        let mut sim = one_step_short([150_000, 540_000, 1_600_000]);
        sim.estimate(3_300_000, true);
        run_for(&mut sim, 30_000);
        assert_eq!(sim.caps(), [2, 1]);
    }

    /// The rates move while the estimate stands: a step that did not fit when the
    /// estimate settled is looked at again.
    #[test]
    fn a_standing_estimate_is_weighed_again_when_the_rates_move() {
        let mut sim = one_step_short([150_000, 540_000, 1_700_000]);
        // 3.61M with the step.
        sim.estimate(3_500_000, true);
        run_for(&mut sim, 20_000);
        assert_eq!(sim.caps(), [2, 1]);
        // 3.41M.
        for (_, rates) in &mut sim.tracks {
            rates[2] = 1_600_000;
        }
        run_for(&mut sim, 8_000);
        assert_eq!(sim.caps(), [2, 2]);
    }

    /// A hold can end on a reading just under the traffic with the step, with no
    /// report after it. The standing estimate is still weighed again.
    #[test]
    fn a_hold_that_grants_nothing_leaves_a_wake() {
        let mut sim = one_step_short([150_000, 540_000, 1_700_000]);
        // 3.61M with the step, 4.51M with headroom.
        sim.estimate(4_600_000, true);
        run_for(&mut sim, 500);
        sim.estimate(3_500_000, true);
        run_for(&mut sim, 3_000);
        assert!(sim.s.receivers[&RECEIVER].hold_since.is_none());
        assert_eq!(sim.caps(), [2, 1]);
        // 3.41M.
        for (_, rates) in &mut sim.tracks {
            rates[2] = 1_600_000;
        }
        run_for(&mut sim, 15_000);
        assert_eq!(sim.caps(), [2, 2]);
    }

    /// A loaded host's estimate is a sawtooth: a probe reads far above the
    /// line, overuse drops it within a second, and it creeps back. Some holds
    /// end on a low reading and grant nothing; one soon ends on a reading that
    /// carries the step.
    #[test]
    fn a_sawtooth_estimate_still_steps_up() {
        // Two mediums: 1.4M of traffic. A step to high adds 1.8M: an estimate
        // of 4.0M starts a hold, and 3.2M at its end takes the step.
        let mut sim = Sim::new(&[[200_000, 700_000, 2_500_000]; 2]);
        sim.place(1);
        let start = sim.now;
        let mut upgraded_after = None;
        // One reading every 500 ms. The first peak's hold ends at 2 s on 2.9M.
        // The second peak, at 2.5 s, starts one that ends at 4.5 s on 3.5M.
        for estimate in [
            8_000_000, 2_700_000, 3_000_000, 2_900_000, 3_500_000, 6_000_000, 2_700_000, 2_900_000,
            3_500_000, 3_600_000,
        ] {
            sim.estimate(estimate, true);
            for _ in 0..50 {
                sim.advance(10);
                sim.s.run_due(sim.now);
                if upgraded_after.is_none() && sim.caps() != [1, 1] {
                    upgraded_after = Some(sim.now - start);
                }
            }
        }
        assert_eq!(upgraded_after, Some(Duration::from_millis(4_500)));
        assert_eq!(sim.caps(), [2, 1]);
    }

    /// A capped link: the estimate sits at the cap, over the traffic and under
    /// the traffic with a step. One short probe passes the shaper's burst and
    /// reads far above the line.
    #[test]
    fn a_probe_spike_on_a_capped_link_does_not_step_up() {
        // Two lows: 500k of traffic, and a step to medium adds 600k. The cap
        // reads 700k.
        let mut sim = Sim::new(&[[250_000, 850_000, 2_000_000]; 2]);
        sim.estimate(700_000, true);
        assert_eq!(sim.s.next_wake(), Some(sim.now + ESTIMATE_SETTLED));
        sim.estimate(1_500_000, true);
        assert_eq!(sim.s.next_wake(), Some(sim.now + UPGRADE_HOLD));
        sim.advance(200);
        sim.estimate(700_000, true);
        for _ in 0..1_000 {
            sim.advance(10);
            sim.s.run_due(sim.now);
            assert_eq!(sim.caps(), [0, 0]);
        }
        // The cap's reading has settled, and still does not carry the step.
        assert!(sim.s.receivers[&RECEIVER].hold_since.is_none());
        // The spike is spent: a later estimate over the line holds afresh.
        sim.estimate(1_500_000, true);
        assert_eq!(sim.s.next_wake(), Some(sim.now + UPGRADE_HOLD));
        sim.advance(UPGRADE_HOLD.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [1, 0]);
    }

    #[test]
    fn an_estimate_that_cannot_probe_blocks_upgrades() {
        let mut sim = Sim::new(&[RATES]);
        sim.estimate(3_000_000, true);
        assert!(sim.s.next_wake().is_some());
        sim.advance(1_000);
        // The estimator lost its ability to probe: the hold is dropped.
        sim.estimate(3_000_000, false);
        assert_eq!(sim.s.next_wake(), None);
        sim.advance(10_000);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [0]);
        // It can again.
        sim.estimate(3_000_000, true);
        assert_eq!(sim.s.next_wake(), Some(sim.now + UPGRADE_HOLD));
    }

    #[test]
    fn a_dip_that_cannot_probe_ends_the_hold() {
        // One low: 200k of traffic, 600k with the step, 750k with headroom.
        let mut sim = Sim::new(&[[200_000, 600_000, 1_500_000]]);
        sim.estimate(3_000_000, true);
        let start = sim.now;
        sim.advance(500);
        // Under the traffic, over half of it: a dip, not a collapse.
        sim.estimate(150_000, false);
        assert!(sim.s.receivers[&RECEIVER].hold_since.is_none());
        // It can probe again, under the headroom line: no new hold, and the
        // 3M read before buys nothing.
        sim.advance(1_000);
        sim.estimate(700_000, true);
        sim.advance(UPGRADE_HOLD.as_millis() as u64 - 1_500);
        assert_eq!(sim.now, start + UPGRADE_HOLD);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [0]);
    }

    #[test]
    fn an_upgrade_waits_for_the_target_layers_rate_to_be_measured() {
        let mut s = LayerSelector::default();
        s.set_bwe(&RECEIVER);
        let track = track_n(0);
        let (low, medium) = (Rid::from("low"), Rid::from("medium"));
        let start = Instant::now();
        // Low flows from the start; medium began 20 packets before the end.
        let feed = |s: &mut LayerSelector, from: u32, to: u32| {
            for i in from..to {
                let at = start + MS10 * i;
                s.observe(at, &track, Some(&low), 218, 1, false);
                if i >= MEDIUM_START {
                    s.observe(at, &track, Some(&medium), 718, 1, false);
                }
            }
        };
        const MEDIUM_START: u32 = WARM_UP_PACKETS - 20;
        feed(&mut s, 0, WARM_UP_PACKETS);
        let now = start + MS10 * (WARM_UP_PACKETS - 1);
        s.route(now, &RECEIVER, &track, Some(&low), Some(true));
        s.set_estimate(now, &RECEIVER, 3_000_000, true);
        // The upgrade cannot be judged yet: the allocator wakes when the
        // medium layer has been measured for a window, not before.
        let measured = start + MS10 * MEDIUM_START + RATE_WINDOW;
        assert!(s.receivers[&RECEIVER].hold_since.is_none());
        assert_eq!(s.next_wake(), Some(measured));
        feed(&mut s, WARM_UP_PACKETS, MEDIUM_START + WINDOW_PACKETS + 1);
        s.run_due(measured);
        assert_eq!(s.next_wake(), Some(measured + UPGRADE_HOLD));
    }

    #[test]
    fn audio_measured_after_the_allocation_runs_it_again() {
        let mut sim = Sim::new(&[RATES]);
        sim.place(1);
        // A new audio track: 105.6 kbit/s, counted at the 64 kbit/s reserve
        // until its first window is measured.
        let audio = (ParticipantId(30), Mid::from("2"));
        sim.audio.push(audio.clone());
        sim.advance(10);
        let first = sim.now;
        sim.s.route(sim.now, &RECEIVER, &audio, None, None);
        // 0.68 Mbit/s is above medium plus the 64 kbit/s reserve (0.664) and
        // under medium plus the audio's real rate (0.706). The measurement
        // is what starts the confirmation; the step lands when it elapses.
        sim.estimate(680_000, true);
        assert_eq!(sim.caps(), [1]);
        // The measurement is the wake: the allocation runs when it is known.
        assert_eq!(sim.s.next_wake(), Some(first + RATE_WINDOW));
        sim.advance(RATE_WINDOW.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [1]);
        // The measurement armed the shortfall. The next wake is the first
        // fresh window, not the step.
        let armed = sim.now;
        assert_eq!(sim.s.next_wake(), Some(armed + RATE_WINDOW));
        sim.advance(RATE_WINDOW.as_millis() as u64 - 10);
        sim.estimate(680_000, true);
        assert_eq!(sim.caps(), [1]);
        sim.advance(10);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [1], "one fresh window is not a confirmation");
        assert_eq!(sim.s.next_wake(), Some(armed + STEP_DOWN_CONFIRM));
        sim.advance(RATE_WINDOW.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [0]);
    }

    #[test]
    fn an_upgrade_waits_while_a_forwarded_video_has_no_measured_cost() {
        let mut sim = Sim::new(&[RATES]);
        // A video without simulcast starts: it costs nothing until measured.
        let plain = (ParticipantId(31), Mid::from("3"));
        let step = |sim: &mut Sim, ms: u64| {
            for _ in 0..ms / 10 {
                sim.advance(10);
                sim.s.observe(sim.now, &plain, None, 5_000, 1, false);
            }
        };
        step(&mut sim, 10);
        sim.s.route(sim.now, &RECEIVER, &plain, None, None);
        sim.estimate(10_000_000, true);
        // Until the plain video is measured no hold starts, and with it no
        // upgrade, however long the estimate is high.
        step(&mut sim, RATE_WINDOW.as_millis() as u64 - 500);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [0]);
        assert!(sim.s.receivers[&RECEIVER].hold_since.is_none());
        // Measured, the hold starts, and ends in the upgrade.
        step(&mut sim, 1_000);
        sim.s.run_due(sim.now);
        let started = sim.s.receivers[&RECEIVER].hold_since;
        assert_eq!(started, Some(sim.now));
        step(&mut sim, UPGRADE_HOLD.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [1]);
    }

    #[test]
    fn headroom_for_three_steps_grants_one_per_hold() {
        let mut sim = Sim::new(&[RATES, RATES, RATES]);
        // Far above the headroom of all three low -> medium steps.
        sim.estimate(10_000_000, true);
        for expected in [[1, 0, 0], [1, 1, 0], [1, 1, 1]] {
            let start = sim.now;
            assert_eq!(sim.s.next_wake(), Some(start + UPGRADE_HOLD));
            let before = sim.caps();
            sim.advance(UPGRADE_HOLD.as_millis() as u64 - 10);
            sim.s
                .run_due(start + UPGRADE_HOLD - Duration::from_millis(1));
            assert_eq!(sim.caps(), before);
            sim.advance(10);
            sim.s.run_due(sim.now);
            assert_eq!(sim.caps(), expected);
            // The step is pending: no further one stacks on it. The commit
            // starts the next hold.
            assert_eq!(sim.s.next_wake(), None);
            sim.commit();
        }
    }

    #[test]
    fn headroom_for_two_of_three_steps_takes_the_cheapest_two_over_two_holds() {
        // The second track's step costs more than the others'.
        let dear = [200_000, 700_000, 1_500_000];
        let mut sim = Sim::new(&[RATES, dear, RATES]);
        // Spent 600k. Steps: 400k, 500k, 400k. Two cheapest need
        // 1.25 * 1.4M = 1.75M; all three would need 1.25 * 1.9M = 2.375M.
        // The estimate 2.0M is in between.
        sim.estimate(2_000_000, true);
        let reported = sim.now;
        for expected in [[1, 0, 0], [1, 0, 1]] {
            sim.advance(UPGRADE_HOLD.as_millis() as u64);
            sim.s.run_due(sim.now);
            assert_eq!(sim.caps(), expected);
            sim.commit();
        }
        // The dear step does not fit the headroom: no third hold while the
        // estimate is fresh. 2.0M carries it, so it is taken once it has stood.
        assert!(sim.s.receivers[&RECEIVER].hold_since.is_none());
        assert_eq!(sim.s.next_wake(), Some(reported + ESTIMATE_SETTLED));
        sim.advance(ESTIMATE_SETTLED.as_millis() as u64);
        sim.s.run_due(sim.now);
        sim.advance(UPGRADE_HOLD.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [1, 1, 1]);
    }

    #[test]
    fn a_collapse_or_a_hold_end_under_the_traffic_grants_nothing() {
        // Three lows: 600k of traffic.
        let mut sim = Sim::new(&[RATES, RATES, RATES]);
        sim.estimate(3_200_000, true);
        sim.advance(1_000);
        // At half the traffic the hold ends at once.
        sim.estimate(300_000, true);
        assert!(sim.s.receivers[&RECEIVER].hold_since.is_none());
        assert_eq!(sim.s.next_wake(), None);
        // A new estimate that fits starts a new hold.
        sim.estimate(3_200_000, true);
        let start = sim.now;
        assert_eq!(sim.s.next_wake(), Some(start + UPGRADE_HOLD));
        // A shortfall above half keeps it, and its end is still due.
        sim.advance(1_000);
        sim.estimate(500_000, true);
        assert_eq!(sim.s.next_wake(), Some(start + UPGRADE_HOLD));
        sim.advance(UPGRADE_HOLD.as_millis() as u64 - 1_000);
        sim.s.run_due(sim.now);
        // Still short at the end: nothing granted, the hold is over.
        assert_eq!(sim.caps(), [0, 0, 0]);
        assert!(sim.s.receivers[&RECEIVER].hold_since.is_none());
    }

    #[test]
    fn a_hold_end_grants_on_the_latest_estimate_without_headroom() {
        // 600k of traffic, 1.0M with the cheapest step, 1.25M with headroom.
        let run = |latest: u64| {
            let mut sim = Sim::new(&[RATES, RATES, RATES]);
            sim.estimate(2_300_000, true);
            sim.advance(500);
            sim.estimate(latest, true);
            sim.advance(UPGRADE_HOLD.as_millis() as u64 - 500);
            sim.s.run_due(sim.now);
            assert!(sim.s.receivers[&RECEIVER].hold_since.is_none());
            sim
        };
        assert_eq!(run(1_000_000).caps(), [1, 0, 0]);
        // Over the traffic, under it with the step: nothing, however high the
        // estimate that started the hold was.
        let mut sim = run(999_999);
        // The reading is 1.5 s old: it is weighed again once it has settled.
        let settled = sim.now - (UPGRADE_HOLD - Duration::from_millis(500)) + ESTIMATE_SETTLED;
        assert_eq!(
            (sim.caps(), sim.s.next_wake()),
            (vec![0, 0, 0], Some(settled))
        );
        // A later estimate that fits starts a new hold.
        sim.estimate(1_250_000, true);
        assert_eq!(sim.s.next_wake(), Some(sim.now + UPGRADE_HOLD));
    }

    #[test]
    fn the_probing_demand_reaches_the_final_state_through_the_holds() {
        let mut sim = Sim::new(&[RATES, RATES]);
        sim.estimate(10_000_000, true);
        let demand = sim.s.take_demands()[&RECEIVER];
        // The estimator settles at the demand and stays silent.
        sim.estimate(demand, true);
        for expected in [[1, 0], [1, 1], [2, 1], [2, 2]] {
            sim.advance(UPGRADE_HOLD.as_millis() as u64);
            sim.s.run_due(sim.now);
            assert_eq!(sim.caps(), expected);
            sim.advance(100);
            sim.commit();
            assert_eq!(sim.forwarded(), expected);
        }
    }

    #[test]
    fn a_manual_low_is_never_exceeded_and_a_missing_low_falls_to_the_lowest_flowing() {
        let mut sim = Sim::new(&[RATES]);
        sim.s.set_ceiling(sim.now, &RECEIVER, "low");
        sim.estimate(100_000_000, true);
        sim.advance(10_000);
        sim.s.run_due(sim.now);
        assert_eq!((sim.caps(), sim.s.next_wake()), (vec![0], None));
        let track = sim.tracks[0].0.clone();
        let high = Rid::from("high");
        assert_eq!(
            sim.s
                .route(sim.now, &RECEIVER, &track, Some(&high), Some(true)),
            DROP
        );

        // A sender with no low layer: the lowest flowing one, never black.
        let mut s = LayerSelector::default();
        let t = track_n(1);
        s.observe(sim.now, &t, Some(&Rid::from("medium")), 500, 1, false);
        s.observe(sim.now, &t, Some(&Rid::from("high")), 500, 1, false);
        s.set_ceiling(sim.now, &RECEIVER, "low");
        let medium = Rid::from("medium");
        assert_eq!(
            s.route(sim.now, &RECEIVER, &t, Some(&medium), Some(true)),
            FORWARD
        );
        assert_eq!(
            s.route(sim.now, &RECEIVER, &t, Some(&high), Some(true)),
            DROP
        );
    }

    fn track_n(n: u64) -> Track {
        (ParticipantId(50 + n), Mid::from("1"))
    }

    #[test]
    fn a_lowered_ceiling_takes_effect_on_the_next_keyframe() {
        let mut sim = Sim::new(&[RATES]);
        sim.place(2);
        let track = sim.tracks[0].0.clone();
        sim.s.set_ceiling(sim.now, &RECEIVER, "medium");
        let (medium, high) = (Rid::from("medium"), Rid::from("high"));
        // High flows on until medium has a keyframe, then medium takes over.
        assert_eq!(
            sim.s
                .route(sim.now, &RECEIVER, &track, Some(&medium), Some(false)),
            Route {
                forward: false,
                request_keyframe: Some(medium)
            }
        );
        assert_eq!(
            sim.s
                .route(sim.now, &RECEIVER, &track, Some(&high), Some(false)),
            FORWARD
        );
        assert_eq!(
            sim.s
                .route(sim.now, &RECEIVER, &track, Some(&medium), Some(true)),
            FORWARD
        );
        assert_eq!(sim.forwarded(), [1]);
    }

    #[test]
    fn the_probing_demand_is_the_highest_permitted_layers_with_headroom() {
        let mut sim = Sim::new(&[RATES, BIG_HIGH]);
        sim.estimate(10_000_000, true);
        // (1.5 + 2.5) Mbit/s, with the upgrade headroom.
        let video = (4_000_000.0 * UPGRADE_HEADROOM) as u64;
        let demand = sim.s.take_demands()[&RECEIVER];
        assert!(demand.abs_diff(video) < 120_000, "{demand} vs {video}");
        // Unchanged: nothing to report.
        sim.estimate(10_000_000, true);
        assert!(sim.s.take_demands().is_empty());
        // A manual medium lowers what is worth probing for.
        sim.s.set_ceiling(sim.now, &RECEIVER, "medium");
        let lower = sim.s.take_demands()[&RECEIVER];
        assert!(lower < demand / 2);
    }

    #[test]
    fn the_probing_demand_covers_a_middle_layer_that_costs_more_than_the_top() {
        // Medium measures above high: the climb passes through medium, so the
        // demand is sized from it, and an estimate at the demand reaches high.
        const MIDDLE_HEAVY: [u64; 3] = [200_000, 600_000, 400_000];
        let mut sim = Sim::new(&[MIDDLE_HEAVY]);
        sim.estimate(10_000_000, true);
        let demand = sim.s.take_demands()[&RECEIVER];
        let video = (600_000.0 * UPGRADE_HEADROOM) as u64;
        assert!(demand.abs_diff(video) < 60_000, "{demand} vs {video}");
        let mut sim = Sim::new(&[MIDDLE_HEAVY]);
        sim.estimate(demand, true);
        for _ in 0..2 {
            sim.advance(UPGRADE_HOLD.as_millis() as u64);
            sim.s.run_due(sim.now);
            sim.commit();
        }
        assert_eq!(sim.caps(), [2]);
    }

    #[test]
    fn an_estimate_at_the_demand_reaches_the_last_upgrade_with_audio_flowing() {
        /// Medium forwarded, audio flowing, the estimate unknown.
        fn with_audio() -> Sim {
            let mut sim = Sim::new(&[RATES]);
            let audio = (ParticipantId(30), Mid::from("2"));
            sim.audio.push(audio.clone());
            sim.advance(WARM_UP_MS);
            sim.s.route(sim.now, &RECEIVER, &audio, None, None);
            sim.place(1);
            sim
        }
        let mut sim = with_audio();
        sim.estimate(10_000_000, true);
        // Audio's measured rate: a 100 byte packet every 10 ms, with overhead.
        let audio = (100 + PACKET_OVERHEAD_BYTES) * 8 * 100;
        let demand = sim.s.take_demands()[&RECEIVER];
        // `E >= H * (high + audio)`, and not more than that.
        let needed = UPGRADE_HEADROOM * (RATES[2] + audio) as f64;
        assert!(demand as f64 >= needed && (demand as f64) < needed + 1.0);
        // The estimator settles at the demand and stays silent: medium to
        // high happens, after the hold, on that estimate alone.
        sim.estimate(demand, true);
        let start = sim.now;
        sim.advance(UPGRADE_HOLD.as_millis() as u64 - 10);
        sim.s
            .run_due(start + UPGRADE_HOLD - Duration::from_millis(1));
        assert_eq!(sim.caps(), [1]);
        sim.s.run_due(start + UPGRADE_HOLD);
        assert_eq!(sim.caps(), [2]);
        // An estimate 100 bit/s short of it does not.
        let mut sim = with_audio();
        sim.estimate(demand - 100, true);
        sim.advance(UPGRADE_HOLD.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [1]);
    }

    #[test]
    fn a_frame_costs_the_overhead_of_each_of_its_packets() {
        let mut s = LayerSelector::default();
        let track = track_n(2);
        let high = Rid::from("high");
        let start = Instant::now();
        // A frame of 3000 bytes in 3 packets every 10 ms.
        for i in 0..WARM_UP_PACKETS {
            s.observe(start + MS10 * i, &track, Some(&high), 3_000, 3, false);
        }
        let now = start + MS10 * (WARM_UP_PACKETS - 1);
        let rate = s.meters[&track].layers[&Some(high)].rate(now);
        assert_eq!(rate, Some((3_000 + 3 * PACKET_OVERHEAD_BYTES) * 8 * 100));
    }

    #[test]
    fn regular_keyframes_count_in_the_cost_and_force_a_step_down() {
        let mut sim = Sim::new(&[RATES]);
        sim.place(2);
        let track = sim.tracks[0].0.clone();
        let high = Rid::from("high");
        // High's steady frames cost 1.5 Mbit/s, under the estimate 1.8.
        sim.estimate(1_800_000, true);
        assert_eq!(sim.caps(), [2]);
        // A 150 kB keyframe every 3 s adds 0.6 Mbit/s to the 2 s window it
        // is in: the rate goes over the estimate.
        for _ in 0..3 {
            sim.advance(3_000);
            sim.s
                .observe(sim.now, &track, Some(&high), 150_000, 105, false);
        }
        let rate = sim.s.meters[&track].layers[&Some(high)]
            .rate(sim.now)
            .expect("a rate");
        // The keyframe rate is above the steady 1.5, so the keyframe is what
        // puts an estimate under the traffic. At the rate itself, where a
        // link with no bottleneck settles, nothing steps down.
        assert!(rate > RATES[2], "{rate}");
        sim.estimate(rate, true);
        assert_eq!(sim.caps(), [2]);
        // Four fifths of the inflated rate is under the traffic and still
        // above the steady rate. The keyframe leaves the 2 s window before
        // two fresh windows agree, so the steady rate is under the estimate
        // and nothing steps.
        let line = rate * 4 / 5;
        assert!(line > RATES[2], "{rate}");
        sim.estimate(line, true);
        assert_eq!(sim.caps(), [2]);
        sim.advance(STEP_DOWN_CONFIRM.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [2]);
        // The keyframe has left the window. An estimate above the steady
        // rate clears the timer, so the next phase starts from nothing.
        sim.estimate(RATES[2] + 1, true);
        assert!(sim.s.receivers[&RECEIVER].under_since.is_none());
        // Keyframes that keep every fresh window under the estimate do.
        sim.s
            .observe(sim.now, &track, Some(&high), 150_000, 105, false);
        let rate = sim.s.meters[&track].layers[&Some(high)]
            .rate(sim.now)
            .expect("a rate");
        let line = rate * 4 / 5;
        assert!(line > RATES[2], "{rate}");
        sim.estimate(line, true);
        assert_eq!(sim.caps(), [2]);
        for _ in 0..STEP_DOWN_CONFIRM.as_secs() {
            sim.advance(1_000);
            sim.s
                .observe(sim.now, &track, Some(&high), 150_000, 105, false);
        }
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [1]);
    }

    #[test]
    fn a_layer_that_returns_earns_its_upgrade_again() {
        let mut sim = Sim::new(&[RATES]);
        sim.place(2);
        let track = sim.tracks[0].0.clone();
        let (medium, high) = (Rid::from("medium"), Rid::from("high"));
        // The estimator cannot probe: no upgrade, however long.
        sim.estimate(10_000_000, false);
        // High stops; medium takes over on its keyframe, and the cap with it.
        sim.advance_layers(LAYER_TIMEOUT.as_millis() as u64 + 500, &[0, 1]);
        sim.s
            .route(sim.now, &RECEIVER, &track, Some(&medium), Some(true));
        assert_eq!((sim.caps(), sim.forwarded()), (vec![1], vec![1]));
        // High returns: its keyframe is not taken.
        sim.advance(10_000);
        sim.s.run_due(sim.now);
        assert_eq!(
            sim.s
                .route(sim.now, &RECEIVER, &track, Some(&high), Some(true)),
            DROP
        );
        assert_eq!((sim.caps(), sim.forwarded()), (vec![1], vec![1]));
        // Once the transport can probe, it takes the hold, and only then.
        sim.estimate(10_000_000, true);
        let start = sim.now;
        sim.advance(UPGRADE_HOLD.as_millis() as u64 - 10);
        sim.s
            .run_due(start + UPGRADE_HOLD - Duration::from_millis(1));
        assert_eq!(sim.caps(), [1]);
        sim.s.run_due(start + UPGRADE_HOLD);
        assert_eq!(sim.caps(), [2]);
        assert_eq!(
            sim.s
                .route(sim.now, &RECEIVER, &track, Some(&high), Some(true)),
            FORWARD
        );
    }

    #[test]
    fn a_video_that_resumes_is_costed_again_a_window_after_its_first_packet() {
        let mut sim = Sim::new(&[RATES]);
        sim.place(2);
        // A video with no layers, 1 Mbit/s on the wire, beside the simulcast one.
        let plain = track_n(60);
        let payload = (1_000_000 / 800 - PACKET_OVERHEAD_BYTES) as usize;
        let feed = |sim: &mut Sim, ms: u64, plain_flows: bool| {
            for _ in 0..ms / 10 {
                sim.advance(10);
                if plain_flows {
                    sim.s.observe(sim.now, &plain, None, payload, 1, false);
                }
            }
        };
        feed(&mut sim, WARM_UP_MS, true);
        sim.s.route(sim.now, &RECEIVER, &plain, None, None);
        // 1.5 + 1.0 Mbit/s: 3.2 is above the traffic, so nothing is lowered.
        sim.estimate(3_200_000, false);
        assert_eq!(sim.caps(), [2]);
        // The plain video freezes for longer than a layer may be silent, and
        // the estimate falls to the high layer's own rate. That is not under
        // the traffic, and the frozen video is not there to lower.
        feed(&mut sim, LAYER_TIMEOUT.as_millis() as u64 + 500, false);
        sim.estimate(1_500_000, false);
        assert_eq!(sim.caps(), [2]);
        // It resumes: no estimate event follows. Its rate is unknown until a
        // window has passed, and the loop is told when that is.
        feed(&mut sim, 10, true);
        let measured = sim.now + RATE_WINDOW;
        assert_eq!(sim.caps(), [2]);
        assert_eq!(sim.s.next_wake(), Some(measured));
        feed(&mut sim, RATE_WINDOW.as_millis() as u64 - 10, true);
        sim.s.run_due(measured);
        // High (1.5) plus the resumed video (1.0) is 2.5 Mbit/s. The estimate
        // of 1.5 is under that and above half, so the measurement starts the
        // confirmation and the step waits it out.
        assert_eq!(sim.caps(), [2]);
        // The measurement armed the shortfall. The next wake samples the
        // first fresh window; the step is a window after that.
        assert_eq!(sim.s.next_wake(), Some(measured + RATE_WINDOW));
        feed(&mut sim, STEP_DOWN_CONFIRM.as_millis() as u64 + 10, true);
        sim.s.run_due(measured + STEP_DOWN_CONFIRM);
        assert_eq!(sim.caps(), [1]);
    }

    #[test]
    fn layers_that_start_after_the_last_allocation_are_upgrade_candidates() {
        let mut s = LayerSelector::default();
        s.set_bwe(&RECEIVER);
        let mut sim = Sim {
            s,
            now: Instant::now(),
            tracks: vec![(track_n(3), RATES)],
            audio: Vec::new(),
        };
        let track = sim.tracks[0].0.clone();
        // Only low flows when the estimate comes: nothing to upgrade to.
        sim.advance_layers(WARM_UP_MS, &[0]);
        sim.s.route(
            sim.now,
            &RECEIVER,
            &track,
            Some(&Rid::from("low")),
            Some(true),
        );
        sim.estimate(3_000_000, true);
        assert_eq!((sim.s.next_wake(), sim.caps()), (None, vec![0]));
        // Medium and high start. No estimate, no other event: their first
        // packets are the event, and the loop is told when their rates can
        // be measured.
        sim.advance(10);
        let first = sim.now;
        let measured = first + RATE_WINDOW;
        assert_eq!(sim.s.next_wake(), Some(measured));
        sim.advance(RATE_WINDOW.as_millis() as u64 - 10);
        sim.s.run_due(measured);
        assert_eq!(sim.s.next_wake(), Some(measured + UPGRADE_HOLD));
        sim.advance(UPGRADE_HOLD.as_millis() as u64 - 10);
        sim.s
            .run_due(measured + UPGRADE_HOLD - Duration::from_millis(1));
        assert_eq!(sim.caps(), [0]);
        sim.s.run_due(measured + UPGRADE_HOLD);
        assert_eq!(sim.caps(), [1]);
        // The demand now reaches for the high layer that started late.
        let demand = sim.s.take_demands()[&RECEIVER];
        // (The window's last packet is 20 ms old: its rate reads 1 % short.)
        let high = 0.98 * RATES[2] as f64;
        assert!(demand as f64 >= UPGRADE_HEADROOM * high);
    }

    #[test]
    fn an_estimate_above_the_traffic_keeps_the_state() {
        let mut sim = Sim::new(&[RATES, RATES]);
        sim.place(1);
        // Two mediums: 1.2 Mbit/s. At the traffic itself and 5 % above it
        // nothing steps down (the estimate of a link with no bottleneck
        // settles there), and the headroom for an upgrade is far off.
        for estimate in [1_260_000, 1_200_000, 1_260_000] {
            sim.estimate(estimate, true);
            sim.advance(10_000);
            sim.s.run_due(sim.now);
            assert_eq!(sim.caps(), [1, 1], "at {estimate}");
        }
    }

    #[test]
    fn the_step_down_confirmation_is_two_rate_windows() {
        assert_eq!(STEP_DOWN_CONFIRM, 2 * RATE_WINDOW);
    }

    /// One high layer, already forwarded, and `estimate` just applied.
    fn on_high(estimate: u64) -> Sim {
        let mut sim = Sim::new(&[RATES]);
        sim.place(2);
        sim.estimate(estimate, true);
        sim
    }

    /// The shortfall is already on. One fresh window does not step; the
    /// second does.
    fn steps_on_the_second_window(sim: &mut Sim) {
        let start = sim.now;
        assert_eq!(sim.caps(), [2]);
        assert_eq!(sim.s.next_wake(), Some(start + RATE_WINDOW));
        sim.advance(RATE_WINDOW.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [2], "one fresh window is not a confirmation");
        assert_eq!(sim.s.next_wake(), Some(start + STEP_DOWN_CONFIRM));
        // An estimate event runs the allocation whenever it arrives. Ten
        // milliseconds early is still the first fresh window.
        sim.advance(RATE_WINDOW.as_millis() as u64 - 10);
        let estimate = sim.s.receivers[&RECEIVER].estimate.unwrap().0;
        sim.estimate(estimate, true);
        assert_eq!(sim.caps(), [2]);
        sim.advance(10);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [1]);
    }

    #[test]
    fn a_single_rate_window_dip_then_recovery_does_not_step_down() {
        let mut sim = on_high((RATES[2] as f64 * 0.65) as u64);
        let start = sim.now;
        // The first fresh window agrees. A runner spike looks like this and
        // then the measured rate falls back.
        sim.advance(RATE_WINDOW.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [2]);
        assert_eq!(sim.s.next_wake(), Some(start + STEP_DOWN_CONFIRM));
        // Back at the traffic: the timer is gone, and the old deadline does
        // not step down.
        sim.estimate(RATES[2], true);
        assert!(sim.s.receivers[&RECEIVER].under_since.is_none());
        sim.advance(STEP_DOWN_CONFIRM.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [2]);
    }

    #[test]
    fn two_agreeing_windows_in_the_moderate_band_step_down() {
        // 0.65 and the old 0.80 line. Both are under the traffic and above
        // half, so each waits for two fresh windows and then drops one layer.
        for ratio in [0.65, 0.80] {
            let mut sim = on_high((RATES[2] as f64 * ratio) as u64);
            steps_on_the_second_window(&mut sim);
        }
    }

    #[test]
    fn a_mild_cap_steps_down_after_two_windows() {
        // (0.80, 1.0) of the traffic, open at 1. str0m's overuse floor is
        // 0.85 of throughput, and a loaded loopback also read 0.98. One
        // window of either is the spike above. Two fresh windows that still
        // show it are a cap: the receiver is over budget, and nothing else
        // ever steps it down.
        //
        // The step does not oscillate with the upgrade. High is 1.5 Mbit/s
        // and medium 0.6. Climbing back needs 1.25 * 1.5 = 1.875. An estimate
        // under 1.5 cannot.
        for estimate in [
            (RATES[2] as f64 * 0.85) as u64,
            (RATES[2] as f64 * 0.90) as u64,
            RATES[2] - 1,
        ] {
            let mut sim = on_high(estimate);
            steps_on_the_second_window(&mut sim);
        }
        // At the traffic, and above it, there is no shortfall.
        for estimate in [RATES[2], RATES[2] + 1] {
            let mut sim = on_high(estimate);
            sim.advance(STEP_DOWN_CONFIRM.as_millis() as u64);
            sim.s.run_due(sim.now);
            assert_eq!(sim.caps(), [2], "at {estimate}");
            assert!(sim.s.receivers[&RECEIVER].under_since.is_none());
        }
    }

    #[test]
    fn exact_half_steps_at_once_and_just_above_half_waits() {
        let half = (RATES[2] as f64 * STEP_DOWN_IMMEDIATE) as u64;
        assert_eq!(half, RATES[2] / 2);
        let sim = on_high(half);
        assert_eq!(sim.caps(), [1]);
        let at = sim.now;
        // on_high estimated at `at`, which is still `now`.
        let since = sim.s.receivers[&RECEIVER].under_since.unwrap();
        assert_eq!(at.saturating_duration_since(since), STEP_DOWN_CONFIRM);

        let mut sim = on_high(half + 1);
        let at = sim.now;
        assert_eq!(sim.caps(), [2], "one bit over half is not a collapse");
        assert_eq!(sim.s.receivers[&RECEIVER].under_since, Some(at));
        steps_on_the_second_window(&mut sim);

        // Two highs, exactly half: the step is immediate, and the backdate
        // lets the other track step on the next run without waiting.
        let mut sim = Sim::new(&[RATES, RATES]);
        sim.place(2);
        let at = sim.now;
        sim.estimate(RATES[2], true);
        assert_eq!(sim.caps(), [1, 2]);
        let since = sim.s.receivers[&RECEIVER].under_since.unwrap();
        assert_eq!(at.saturating_duration_since(since), STEP_DOWN_CONFIRM);
        sim.estimate(RATES[2], true);
        assert_eq!(sim.caps(), [1, 1]);

        // One bit over half of the two highs waits.
        let mut sim = Sim::new(&[RATES, RATES]);
        sim.place(2);
        sim.estimate(RATES[2] + 1, true);
        assert_eq!(sim.caps(), [2, 2]);
    }

    #[test]
    fn recovery_above_the_traffic_clears_the_step_down_timer() {
        let mut sim = on_high((RATES[2] as f64 * 0.65) as u64);
        assert!(sim.s.receivers[&RECEIVER].under_since.is_some());
        sim.advance(RATE_WINDOW.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [2]);
        sim.estimate(RATES[2] + 1, true);
        assert!(sim.s.receivers[&RECEIVER].under_since.is_none());
        sim.advance(STEP_DOWN_CONFIRM.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [2]);
    }

    #[test]
    fn no_estimate_or_zero_traffic_clears_the_timers_and_does_not_step_down() {
        let mut sim = Sim::new(&[RATES]);
        sim.place(2);
        assert!(sim.s.receivers[&RECEIVER].estimate.is_none());
        assert!(sim.s.receivers[&RECEIVER].under_since.is_none());
        sim.advance(STEP_DOWN_CONFIRM.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [2]);

        sim.estimate((RATES[2] as f64 * 0.65) as u64, true);
        assert!(sim.s.receivers[&RECEIVER].under_since.is_some());
        // The video goes silent. The next allocation sees no traffic and
        // drops the timer, and low is not forced by a zero cost.
        sim.advance_layers(LAYER_TIMEOUT.as_millis() as u64 + 500, &[]);
        sim.estimate((RATES[2] as f64 * 0.65) as u64, true);
        assert!(sim.s.receivers[&RECEIVER].under_since.is_none());
        assert_eq!(sim.caps(), [2]);
    }

    #[test]
    fn a_shaped_link_far_below_the_traffic_steps_down_to_low() {
        let mut sim = Sim::new(&[RATES, RATES]);
        sim.place(2);
        // One track, one layer per run, the first track's high first. A
        // commit runs the allocation again, so the steps follow quickly.
        sim.estimate(500_000, true);
        assert_eq!(sim.caps(), [1, 2]);
        for _ in 0..4 {
            sim.commit();
            sim.estimate(500_000, true);
        }
        sim.commit();
        assert_eq!(sim.caps(), [0, 0]);
        assert_eq!(sim.forwarded(), [0, 0]);
        // Low is the floor.
        sim.estimate(500_000, true);
        assert_eq!(sim.caps(), [0, 0]);
    }

    #[test]
    fn the_upgrade_line_is_exactly_the_headroom_over_the_traffic_with_the_step() {
        // Low (0.2M) to medium (0.6M): the line is H * 0.6M.
        let line = (UPGRADE_HEADROOM * 600_000.0) as u64;
        let mut sim = Sim::new(&[RATES]);
        sim.estimate(line - 1, true);
        assert_eq!(sim.s.next_wake(), Some(sim.now + ESTIMATE_SETTLED));
        sim.advance(UPGRADE_HOLD.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [0]);
        sim.estimate(line, true);
        assert_eq!(sim.s.next_wake(), Some(sim.now + UPGRADE_HOLD));
        sim.advance(UPGRADE_HOLD.as_millis() as u64);
        sim.s.run_due(sim.now);
        assert_eq!(sim.caps(), [1]);
    }

    #[test]
    fn a_further_hold_starts_at_exactly_the_headroom_over_the_new_traffic() {
        // Two lows to mediums: after the first step the traffic is 0.8M, and
        // the second hold needs H * (0.8 + 0.4)M.
        let line = (UPGRADE_HEADROOM * 1_200_000.0) as u64;
        let after_two_holds = |estimate: u64| {
            let mut sim = Sim::new(&[RATES, RATES]);
            sim.estimate(estimate, true);
            for _ in 0..2 {
                sim.advance(UPGRADE_HOLD.as_millis() as u64);
                sim.s.run_due(sim.now);
                sim.commit();
            }
            sim.caps()
        };
        assert_eq!(after_two_holds(line - 1), [1, 0]);
        assert_eq!(after_two_holds(line), [1, 1]);
    }

    #[test]
    fn the_probing_demand_is_exactly_the_last_upgrades_line() {
        // Medium forwarded, high permitted: H * 1.5M, to the bit.
        let line = (UPGRADE_HEADROOM * RATES[2] as f64) as u64;
        let mut sim = Sim::new(&[RATES]);
        sim.place(1);
        sim.estimate(10_000_000, true);
        assert_eq!(sim.s.take_demands()[&RECEIVER], line);
        let at = |estimate: u64| {
            let mut sim = Sim::new(&[RATES]);
            sim.place(1);
            sim.estimate(estimate, true);
            sim.advance(UPGRADE_HOLD.as_millis() as u64);
            sim.s.run_due(sim.now);
            sim.caps()
        };
        assert_eq!(at(line - 1), [1]);
        assert_eq!(at(line), [2]);
    }

    #[test]
    fn a_receiver_that_is_not_budgeted_gets_the_best_layer_its_ceiling_allows() {
        let now = Instant::now();
        let mut s = selector(now, &["high", "medium", "low"]);
        s.set_ceiling(now, &RECEIVER, "auto");
        assert_eq!(route(&mut s, now, "high", true, Some("auto")), FORWARD);
        assert_eq!(s.next_wake(), None);
    }

    #[test]
    fn removals_clear_the_budget_state() {
        let mut sim = Sim::new(&[RATES, RATES]);
        sim.estimate(3_000_000, true);
        assert!(sim.s.next_wake().is_some());
        sim.place(0);
        let sender = sim.tracks[0].0 .0.clone();
        sim.s.forget(sim.now, &sender);
        let state = &sim.s.receivers[&RECEIVER];
        assert_eq!(state.tracks.len(), 1);
        assert_eq!(state.caps.len(), 1);
        assert_eq!(sim.s.meters.len(), 1);
        sim.s.forget(sim.now, &RECEIVER);
        assert!(sim.s.receivers.is_empty());
        assert_eq!(sim.s.next_wake(), None);
        assert!(sim.s.take_demands().is_empty());
    }
}
