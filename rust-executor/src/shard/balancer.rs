//! The balancer: moves one perspective off an instance that is too hot, by itself.
//!
//! There is no request-level load balancing in a fleet of space shards. A space is a small
//! group, so where a perspective lives *is* the balance. The balancer watches the load of each
//! instance and, when one crosses a high-water mark, has the [`Mover`] move one of its
//! perspectives to an instance that stays well under a low-water mark.
//!
//! - The signal is one number per perspective: its **heat**, the writes it took per second
//!   since the last look ([`crate::shard::stats`], counted at the write gate). The **load** of an
//!   instance is the sum of the heat of its perspectives. Its **capacity** is one configured
//!   number of writes per second, the same for each instance. The store size of a perspective
//!   is read too: it is the cost of a move, and the policy prefers the cheaper one.
//! - [`choose_move`] is the policy, a pure function: at most one move.
//! - [`Balancer`] is the loop. It runs in the directory process on a timer, reads the fleet from
//!   the directory and `shard.stats` from each instance, asks the policy and runs the move. It
//!   reports each look as one [`Decision`].
//!
//! The balancer assumes that the member who owns a perspective has an account on every
//! instance. It does not check; a move to an instance without the account would leave the
//! member without the perspective.

use super::mover::{Mover, ShardMoveReport};
use crate::api::shard_ws::ShardStat;
use crate::directory::server::Directory;
use crate::directory::{ShardState, ShardView};
use serde::Serialize;
use std::collections::{HashMap, HashSet};
use std::sync::Arc;
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

/// The two marks, as fractions of an instance's capacity. `low` is below `high`: that gap is
/// what keeps a moved perspective from moving back.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Marks {
    /// An instance whose load is at or above this share of its capacity is too hot.
    pub high: f64,
    /// An instance takes a perspective only if its load stays below this share of its capacity.
    pub low: f64,
}

#[derive(Debug, Clone, PartialEq)]
pub struct ShardLoad {
    pub perspective: String,
    /// The size of the store: what a move copies.
    pub bytes: u64,
    /// Writes per second since the last look.
    pub heat: f64,
    /// The directory says a move of it is under way.
    pub moving: bool,
    /// A neighbourhood cannot move, and a perspective the directory does not place on this
    /// instance cannot be asked to.
    pub movable: bool,
    /// How long ago it moved, if this balancer moved it.
    pub since_moved: Option<Duration>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct InstanceLoad {
    pub name: String,
    /// Writes per second the instance takes at a load of 1.0.
    pub capacity: f64,
    pub shards: Vec<ShardLoad>,
}

impl InstanceLoad {
    pub fn load(&self) -> f64 {
        self.shards.iter().map(|s| s.heat).sum()
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Move {
    pub perspective: String,
    pub from: String,
    pub to: String,
}

/// The move to make now, if any.
///
/// - None while any shard is `moving`: one move at a time in the fleet.
/// - A source is an instance at or above `marks.high`; the hottest first.
/// - A shard may move if it is movable, not moving, warm (a cold one relieves nothing) and
///   not moved within `cooldown`. Its target is the instance that stays lowest and below
///   `marks.low` with it; a tie goes to the name that sorts first.
/// - Of the shards that bring the source under `marks.high` alone, the one with the fewest
///   bytes (then the hotter, then the name). When none does, the hottest, which gives
///   partial relief and leaves the rest to a later look.
pub fn choose_move(instances: &[InstanceLoad], marks: Marks, cooldown: Duration) -> Option<Move> {
    if instances.iter().any(|i| i.shards.iter().any(|s| s.moving)) {
        return None;
    }
    let mut sources: Vec<(&InstanceLoad, f64)> = instances
        .iter()
        .filter(|i| i.capacity > 0.0)
        .map(|i| (i, i.load() / i.capacity))
        .filter(|(_, utilisation)| *utilisation >= marks.high)
        .collect();
    sources.sort_by(|a, b| b.1.total_cmp(&a.1).then_with(|| a.0.name.cmp(&b.0.name)));

    for (source, _) in sources {
        let load = source.load();
        // (shard, name of its target, whether the source ends under the high mark)
        let mut options: Vec<(&ShardLoad, &str, bool)> = Vec::new();
        for shard in &source.shards {
            let cooled = shard.since_moved.is_none_or(|since| since >= cooldown);
            if !shard.movable || shard.moving || shard.heat <= 0.0 || !cooled {
                continue;
            }
            let target = instances
                .iter()
                .filter(|t| t.name != source.name && t.capacity > 0.0)
                .map(|t| (t, (t.load() + shard.heat) / t.capacity))
                .filter(|(_, after)| *after < marks.low)
                .min_by(|a, b| a.1.total_cmp(&b.1).then_with(|| a.0.name.cmp(&b.0.name)));
            if let Some((target, _)) = target {
                let relieves = (load - shard.heat) / source.capacity < marks.high;
                options.push((shard, target.name.as_str(), relieves));
            }
        }
        let relieving = options.iter().any(|o| o.2);
        let best = options
            .into_iter()
            .filter(|o| o.2 == relieving)
            .min_by(|a, b| {
                if relieving {
                    a.0.bytes
                        .cmp(&b.0.bytes)
                        .then_with(|| b.0.heat.total_cmp(&a.0.heat))
                } else {
                    b.0.heat
                        .total_cmp(&a.0.heat)
                        .then_with(|| a.0.bytes.cmp(&b.0.bytes))
                }
                .then_with(|| a.0.perspective.cmp(&b.0.perspective))
            });
        if let Some((shard, to, _)) = best {
            return Some(Move {
                perspective: shard.perspective.clone(),
                from: source.name.clone(),
                to: to.to_string(),
            });
        }
    }
    None
}

/// Writes per second between two looks at a counter. A counter that went down (the executor
/// restarted) starts over.
pub fn heat(previous: u64, now: u64, elapsed: Duration) -> f64 {
    if elapsed.is_zero() {
        return 0.0;
    }
    let writes = if now >= previous { now - previous } else { now };
    writes as f64 / elapsed.as_secs_f64()
}

/// What the loop runs with. The balancer is off unless the directory is given one.
#[derive(Debug, Clone)]
pub struct BalancerConfig {
    /// How often it looks at the fleet.
    pub interval: Duration,
    /// Writes per second one instance takes at a load of 1.0.
    pub capacity: f64,
    pub marks: Marks,
    /// How long a moved perspective stays where it is.
    pub cooldown: Duration,
    /// How long a shard may stay `moving` before the balancer takes it that its mover is gone
    /// and ends the move. A move of a large shard takes minutes, so this is long.
    pub stale_move: Duration,
}

/// One instance, as a decision reports it.
#[derive(Debug, Clone, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct InstanceReport {
    pub instance: String,
    /// Writes per second.
    pub load: f64,
    pub shards: usize,
}

/// The perspective a decision chose, with what it was chosen by.
#[derive(Debug, Clone, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct ChosenShard {
    #[serde(flatten)]
    pub planned: Move,
    pub bytes: u64,
    pub heat: f64,
}

/// What one look at the fleet came to; the loop reports it as one line.
#[derive(Debug, Clone, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Decision {
    /// Unix milliseconds.
    pub at_ms: u64,
    pub capacity: f64,
    pub high: f64,
    pub low: f64,
    pub instances: Vec<InstanceReport>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub chosen: Option<ChosenShard>,
    /// `none`, `moved`, `failed: <why>` or `skipped: <why>`.
    pub result: String,
    /// Reading the fleet and the stats of every instance.
    pub stats_ms: u64,
    /// The whole move, when one ran.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub move_ms: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub report: Option<ShardMoveReport>,
}

pub struct Balancer {
    pub directory: Arc<Directory>,
    pub mover: Mover,
    pub config: BalancerConfig,
    /// Called with each decision.
    pub on_decision: Arc<dyn Fn(&Decision) + Send + Sync>,
    /// The last write count of each (instance, perspective), and when it was read.
    seen: HashMap<(String, String), (u64, Instant)>,
    /// When this balancer last moved each perspective, also when the move failed.
    moved: HashMap<String, Instant>,
    /// The shards that were `moving` at the last look: the epoch and when the balancer first saw
    /// it. The balancer's own move runs inside its loop, so a shard still `moving` at the next
    /// look belongs to another mover, or to one that died with a directory that was killed.
    moving_seen: HashMap<String, (u64, Instant)>,
}

fn now_unix_ms() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map(|d| d.as_millis() as u64)
        .unwrap_or(0)
}

impl Balancer {
    pub fn new(
        directory: Arc<Directory>,
        mover: Mover,
        config: BalancerConfig,
        on_decision: Arc<dyn Fn(&Decision) + Send + Sync>,
    ) -> Balancer {
        Balancer {
            directory,
            mover,
            config,
            on_decision,
            seen: HashMap::new(),
            moved: HashMap::new(),
            moving_seen: HashMap::new(),
        }
    }

    /// Looks at the fleet every `interval` until the task is aborted. A move runs inside the
    /// loop, so the next look comes after it: one move at a time.
    pub async fn run(mut self) {
        let mut ticker = tokio::time::interval(self.config.interval);
        ticker.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Delay);
        loop {
            ticker.tick().await;
            let decision = self.tick().await;
            log::info!(
                "balancer: {}",
                serde_json::to_string(&decision).unwrap_or_default()
            );
            (self.on_decision)(&decision);
        }
    }

    fn decision(&self, began: Instant, instances: Vec<InstanceReport>, result: String) -> Decision {
        Decision {
            at_ms: now_unix_ms(),
            capacity: self.config.capacity,
            high: self.config.marks.high,
            low: self.config.marks.low,
            instances,
            chosen: None,
            result,
            stats_ms: began.elapsed().as_millis() as u64,
            move_ms: None,
            report: None,
        }
    }

    /// One look: read, choose, and run the move.
    pub async fn tick(&mut self) -> Decision {
        let began = Instant::now();
        let (instances, shards) = match self.directory.fleet() {
            Ok(fleet) => fleet,
            Err(e) => {
                return self.decision(began, Vec::new(), format!("skipped: the directory: {e}"))
            }
        };
        // A look that cannot read an instance decides nothing: its load is unknown.
        let mover = &self.mover;
        let reads =
            futures::future::join_all(instances.iter().map(|name| async move {
                (name.clone(), mover.stats_of(name).await, Instant::now())
            }))
            .await;
        let mut stats: Vec<(String, Vec<ShardStat>, Instant)> = Vec::new();
        for (name, read, at) in reads {
            match read {
                Ok(list) => stats.push((name, list, at)),
                Err(e) => {
                    let why = format!("skipped: instance {name}: {e}");
                    return self.decision(began, Vec::new(), why);
                }
            }
        }
        let load = self.loads(&stats, &shards);
        let reports = load
            .iter()
            .map(|i| InstanceReport {
                instance: i.name.clone(),
                load: i.load(),
                shards: i.shards.len(),
            })
            .collect();
        let mut decision = self.decision(began, reports, "none".to_string());
        let now = Instant::now();
        self.moving_seen.retain(|perspective, (epoch, _)| {
            shards.iter().any(|s| {
                s.state == ShardState::Moving && s.perspective == *perspective && s.epoch == *epoch
            })
        });
        for shard in shards.iter().filter(|s| s.state == ShardState::Moving) {
            self.moving_seen
                .entry(shard.perspective.clone())
                .or_insert((shard.epoch, now));
        }
        if let Some((perspective, epoch)) = self
            .moving_seen
            .iter()
            .find(|(_, (_, since))| now.duration_since(*since) >= self.config.stale_move)
            .map(|(p, (epoch, _))| (p.clone(), *epoch))
        {
            decision.result = match self.mover.end_stale_move(&perspective, epoch).await {
                Ok(true) => format!("recovered: the move of {perspective} had no mover; it stays"),
                Ok(false) => format!("skipped: the move of {perspective} ended by itself"),
                Err(e) => format!("skipped: the stale move of {perspective}: {e}"),
            };
            return decision;
        }
        if !self.moving_seen.is_empty() {
            decision.result = "skipped: a move is under way".to_string();
            return decision;
        }
        let Some(planned) = choose_move(&load, self.config.marks, self.config.cooldown) else {
            return decision;
        };
        if let Some(shard) = load
            .iter()
            .filter(|i| i.name == planned.from)
            .flat_map(|i| &i.shards)
            .find(|s| s.perspective == planned.perspective)
        {
            decision.chosen = Some(ChosenShard {
                planned: planned.clone(),
                bytes: shard.bytes,
                heat: shard.heat,
            });
        }
        let moving = Instant::now();
        self.moved.insert(planned.perspective.clone(), moving);
        match self
            .mover
            .move_shard(&planned.perspective, &planned.to)
            .await
        {
            Ok(report) => {
                decision.result = "moved".to_string();
                decision.report = Some(report);
            }
            Err(e) => decision.result = format!("failed: {e}"),
        }
        decision.move_ms = Some(moving.elapsed().as_millis() as u64);
        // The perspective is on another instance now (or the move failed and the counts are
        // stale): read both instances anew at the next look.
        self.seen
            .retain(|(instance, _), _| instance != &planned.from && instance != &planned.to);
        decision
    }

    /// The load of each instance from what the instances said and what the directory records.
    fn loads(
        &mut self,
        stats: &[(String, Vec<ShardStat>, Instant)],
        shards: &[ShardView],
    ) -> Vec<InstanceLoad> {
        let recorded: HashMap<&str, &ShardView> =
            shards.iter().map(|s| (s.perspective.as_str(), s)).collect();
        let mut present: HashSet<(String, String)> = HashSet::new();
        let mut loads = Vec::new();
        for (name, list, at) in stats {
            let mut held = Vec::new();
            for stat in list {
                let key = (name.clone(), stat.uuid.clone());
                // The first look at a perspective has nothing to compare with: no heat yet.
                let warmth = match self.seen.get(&key) {
                    Some((before, when)) => heat(*before, stat.writes, at.duration_since(*when)),
                    None => 0.0,
                };
                self.seen.insert(key.clone(), (stat.writes, *at));
                present.insert(key);
                let view = recorded.get(stat.uuid.as_str());
                held.push(ShardLoad {
                    perspective: stat.uuid.clone(),
                    bytes: stat.bytes,
                    heat: warmth,
                    moving: view.is_some_and(|v| v.state == ShardState::Moving),
                    movable: stat.movable && view.is_some_and(|v| v.instance == *name),
                    since_moved: self.moved.get(&stat.uuid).map(|t| t.elapsed()),
                });
            }
            loads.push(InstanceLoad {
                name: name.clone(),
                capacity: self.config.capacity,
                shards: held,
            });
        }
        self.seen.retain(|key, _| present.contains(key));
        loads
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const MARKS: Marks = Marks {
        high: 0.8,
        low: 0.5,
    };
    const COOLDOWN: Duration = Duration::from_secs(60);

    fn shard(name: &str, bytes: u64, heat: f64) -> ShardLoad {
        ShardLoad {
            perspective: name.to_string(),
            bytes,
            heat,
            moving: false,
            movable: true,
            since_moved: None,
        }
    }

    fn instance(name: &str, shards: Vec<ShardLoad>) -> InstanceLoad {
        InstanceLoad {
            name: name.to_string(),
            capacity: 100.0,
            shards,
        }
    }

    fn mv(perspective: &str, from: &str, to: &str) -> Option<Move> {
        Some(Move {
            perspective: perspective.to_string(),
            from: from.to_string(),
            to: to.to_string(),
        })
    }

    #[test]
    fn an_instance_under_the_high_mark_keeps_its_shards() {
        let under = [
            instance("a", vec![shard("p1", 10, 40.0), shard("p2", 10, 39.0)]),
            instance("b", vec![]),
        ];
        assert_eq!(choose_move(&under, MARKS, COOLDOWN), None);
        let at = [
            instance("a", vec![shard("p1", 10, 40.0), shard("p2", 10, 40.0)]),
            instance("b", vec![]),
        ];
        assert_eq!(
            choose_move(&at, MARKS, COOLDOWN),
            mv("p1", "a", "b"),
            "the mark itself is too hot"
        );
    }

    #[test]
    fn the_cheapest_shard_that_brings_the_source_under_the_mark_moves() {
        // 83 is over 80. p-hot (45) brings it to 38 and p-mid (36) to 47; both fit on b. p-small
        // (2) leaves it at 81, not under the mark. p-mid is cheaper than p-hot.
        let fleet = [
            instance(
                "a",
                vec![
                    shard("p-hot", 900, 45.0),
                    shard("p-mid", 100, 36.0),
                    shard("p-small", 1, 2.0),
                ],
            ),
            instance("b", vec![]),
        ];
        assert_eq!(choose_move(&fleet, MARKS, COOLDOWN), mv("p-mid", "a", "b"));
    }

    #[test]
    fn a_target_must_stay_under_the_low_mark_with_the_shard() {
        let a = || {
            instance(
                "a",
                vec![shard("p-hot", 900, 50.0), shard("p-mid", 100, 30.0)],
            )
        };
        // b holds 30: p-mid would take it to 60 and p-hot to 80, both over 50.
        let full = [a(), instance("b", vec![shard("q", 1, 30.0)])];
        assert_eq!(choose_move(&full, MARKS, COOLDOWN), None);
        // b holds 15: p-mid takes it to 45. p-hot would take it to 65.
        let roomy = [a(), instance("b", vec![shard("q", 1, 15.0)])];
        assert_eq!(choose_move(&roomy, MARKS, COOLDOWN), mv("p-mid", "a", "b"));
        // The mark is strict: b at 20 with p-mid is 50.
        let edge = [a(), instance("b", vec![shard("q", 1, 20.0)])];
        assert_eq!(choose_move(&edge, MARKS, COOLDOWN), None);
    }

    #[test]
    fn hysteresis_a_moved_shard_does_not_move_back() {
        // After p-mid moved, a holds 60 and b holds 30: neither is at the high mark.
        let after = [
            instance(
                "a",
                vec![shard("p-hot", 900, 50.0), shard("p-small", 1, 10.0)],
            ),
            instance("b", vec![shard("p-mid", 100, 30.0)]),
        ];
        assert_eq!(choose_move(&after, MARKS, COOLDOWN), None);
        // Load rises on b so that it is over the high mark: a has no room under the low mark
        // for p-mid (45 + 30 = 75), so p-mid stays where it is.
        let busy_b = [
            instance("a", vec![shard("p-hot", 900, 45.0)]),
            instance(
                "b",
                vec![shard("p-mid", 100, 30.0), shard("p-other", 100, 55.0)],
            ),
        ];
        assert_eq!(
            choose_move(&busy_b, MARKS, COOLDOWN),
            None,
            "a would be at 75, 55 would take it to 100"
        );
    }

    #[test]
    fn a_shard_that_moved_within_the_cooldown_stays() {
        let mut recent = shard("p1", 10, 45.0);
        recent.since_moved = Some(Duration::from_secs(10));
        let fleet = [
            instance("a", vec![recent.clone(), shard("p2", 10, 40.0)]),
            instance("b", vec![]),
        ];
        assert_eq!(
            choose_move(&fleet, MARKS, COOLDOWN),
            mv("p2", "a", "b"),
            "p1 is skipped"
        );
        recent.since_moved = Some(COOLDOWN);
        let cooled = [
            instance("a", vec![recent, shard("p2", 10, 40.0)]),
            instance("b", vec![]),
        ];
        assert_eq!(
            choose_move(&cooled, MARKS, COOLDOWN),
            mv("p1", "a", "b"),
            "a full cooldown has passed: p1 relieves with the same bytes and more heat"
        );
    }

    #[test]
    fn nothing_moves_while_a_move_is_under_way_and_a_fixed_shard_stays() {
        let mut moving = shard("p-moving", 1, 5.0);
        moving.moving = true;
        let fleet = [
            instance("a", vec![shard("p1", 10, 50.0), shard("p2", 10, 40.0)]),
            instance("b", vec![moving]),
        ];
        assert_eq!(
            choose_move(&fleet, MARKS, COOLDOWN),
            None,
            "one move at a time in the fleet"
        );

        let mut fixed = shard("p-neighbourhood", 1, 50.0);
        fixed.movable = false;
        let fleet = [
            instance("a", vec![fixed, shard("p2", 10, 40.0)]),
            instance("b", vec![]),
        ];
        assert_eq!(choose_move(&fleet, MARKS, COOLDOWN), mv("p2", "a", "b"));
    }

    #[test]
    fn no_target_below_the_low_mark_means_no_move() {
        let fleet = [
            instance("a", vec![shard("p1", 10, 50.0), shard("p2", 10, 40.0)]),
            instance("b", vec![shard("q", 1, 49.0)]),
        ];
        assert_eq!(choose_move(&fleet, MARKS, COOLDOWN), None);
        let alone = [instance("a", vec![shard("p1", 10, 95.0)])];
        assert_eq!(
            choose_move(&alone, MARKS, COOLDOWN),
            None,
            "one instance has nowhere to send it"
        );
    }

    #[test]
    fn when_no_shard_relieves_alone_the_hottest_gives_partial_relief() {
        // a is at 160: each shard leaves it over 80. p3 and p4 are colder; p1 and p2 tie on
        // heat and the one with fewer bytes goes.
        let fleet = [
            instance(
                "a",
                vec![
                    shard("p3", 1, 30.0),
                    shard("p4", 1, 40.0),
                    shard("p1", 500, 45.0),
                    shard("p2", 5, 45.0),
                ],
            ),
            instance("b", vec![]),
        ];
        assert_eq!(choose_move(&fleet, MARKS, COOLDOWN), mv("p2", "a", "b"));
    }

    #[test]
    fn ties_go_to_the_hotter_shard_then_the_name_and_to_the_emptier_target_then_the_name() {
        // p and p2 both relieve a (85) with the same bytes: the hotter, p, goes.
        let fleet = [
            instance("a", vec![shard("p2", 10, 40.0), shard("p", 10, 45.0)]),
            instance("b", vec![]),
        ];
        assert_eq!(choose_move(&fleet, MARKS, COOLDOWN), mv("p", "a", "b"));
        // Same bytes and heat: the name decides.
        let fleet = [
            instance("a", vec![shard("p-b", 10, 40.0), shard("p-a", 10, 40.0)]),
            instance("b", vec![]),
        ];
        assert_eq!(choose_move(&fleet, MARKS, COOLDOWN), mv("p-a", "a", "b"));
        // The emptiest target takes it; of two equal ones the first name.
        let fleet = [
            instance("a", vec![shard("p", 10, 85.0), shard("p2", 10, 5.0)]),
            instance("d", vec![shard("s", 1, 5.0)]),
            instance("c", vec![shard("r", 1, 1.0)]),
            instance("b", vec![shard("q", 1, 1.0)]),
        ];
        // 85 + 1 = 86 is over the low mark everywhere: only p2 can move, to the first of
        // the emptiest targets.
        assert_eq!(choose_move(&fleet, MARKS, COOLDOWN), mv("p2", "a", "b"));
    }

    #[test]
    fn the_hottest_source_goes_first() {
        let fleet = [
            instance("a", vec![shard("pa1", 10, 50.0), shard("pa2", 10, 35.0)]),
            instance("b", vec![shard("pb1", 10, 60.0), shard("pb2", 10, 40.0)]),
            instance("c", vec![]),
        ];
        let chosen = choose_move(&fleet, MARKS, COOLDOWN).unwrap();
        assert_eq!(chosen.from, "b");
        assert_eq!(chosen.to, "c");
    }

    #[test]
    fn heat_is_writes_per_second_and_a_restarted_count_starts_over() {
        assert_eq!(heat(100, 150, Duration::from_secs(5)), 10.0);
        assert_eq!(heat(100, 100, Duration::from_secs(5)), 0.0);
        assert_eq!(heat(100, 20, Duration::from_secs(2)), 10.0, "restart");
        assert_eq!(heat(0, 10, Duration::ZERO), 0.0);
    }
}
