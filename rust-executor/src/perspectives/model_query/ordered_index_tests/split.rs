//! Random worlds whose links are split over the shared store and the private store of `mine`
//! (a `Local` link goes to the private store of its author), read by every kind of viewer: the
//! index gives the plain path's rows.

use super::*;

fn local(mut link: LinkExpression) -> LinkExpression {
    link.status = Some(crate::types::LinkStatus::Local);
    link
}

/// A world from `seed` of `members` messages in four channels (times collide), and the callers
/// `mine` and `other`, each with a private store. Each member is one of:
///
/// - shared, under channels by `Local` links only;
/// - private (a `Local` flag), under a shared channel link;
/// - shared, with an earlier `Local` flag of `mine` (the private time is the member's);
/// - flagged in both stores, at times of their own;
/// - split at random: the flag, and each of up to three channel and `has_child` links, is
///   `Shared` or `Local`.
///
/// `other` has `Local` flags and channel links on shared members and members of its own. The
/// index is built after half of the links.
fn split_world(seed: u64, members: usize) -> (World, TestSigner, TestSigner) {
    let world = World::empty();
    let mut rng = StdRng::seed_from_u64(seed);
    let (shared, mine, other) = (
        TestSigner::generate(),
        TestSigner::generate(),
        TestSigner::generate(),
    );
    let mut adds: Vec<LinkExpression> = Vec::new();
    let time = |rng: &mut StdRng| T0 + rng.gen_range(0..members as u64 / 4);
    let channel = |rng: &mut StdRng| world.channels.choose(rng).unwrap().clone();
    for i in 0..members {
        let id = format!("si://m/{:08x}-{i}", rng.gen::<u32>());
        let t = time(&mut rng);
        match i % 6 {
            0 => {
                adds.push(flag_link(&shared, &id, t));
                for _ in 0..rng.gen_range(1..3) {
                    adds.push(local(channel_link(&mine, &channel(&mut rng), &id, t)));
                }
            }
            1 => {
                adds.push(local(flag_link(&mine, &id, t)));
                adds.push(channel_link(&shared, &channel(&mut rng), &id, t));
            }
            2 => {
                adds.push(flag_link(&shared, &id, t + 5));
                adds.push(local(flag_link(&mine, &id, t)));
                adds.push(channel_link(&shared, &channel(&mut rng), &id, t));
            }
            3 => {
                adds.push(flag_link(&shared, &id, t));
                adds.push(local(flag_link(&mine, &id, time(&mut rng))));
                let ch = channel(&mut rng);
                adds.push(channel_link(&shared, &ch, &id, t));
                adds.push(local(channel_link(&mine, &ch, &id, t)));
            }
            _ => {
                let status = |rng: &mut StdRng, link: LinkExpression| {
                    if rng.gen_bool(0.5) {
                        local(link)
                    } else {
                        link
                    }
                };
                for _ in 0..rng.gen_range(1..3) {
                    // The authors differ, so a flag in both stores is two links.
                    let (signer, t) = if rng.gen_bool(0.5) {
                        (&shared, t)
                    } else {
                        (&mine, time(&mut rng))
                    };
                    let flag = flag_link(signer, &id, t);
                    adds.push(if std::ptr::eq(signer, &mine) {
                        local(flag)
                    } else {
                        status(&mut rng, flag)
                    });
                }
                for _ in 0..rng.gen_range(0..4) {
                    let signer = if rng.gen_bool(0.5) { &shared } else { &mine };
                    let ch = channel(&mut rng);
                    let edge = if rng.gen_bool(0.7) {
                        channel_link(signer, &ch, &id, t)
                    } else {
                        signed(signer, &ch, HAS_CHILD, &id, t)
                    };
                    adds.push(if std::ptr::eq(signer, &mine) {
                        local(edge)
                    } else {
                        status(&mut rng, edge)
                    });
                }
            }
        }
        if rng.gen_bool(0.25) {
            // Another caller's private links, on shared members and its own.
            let t = time(&mut rng);
            adds.push(local(flag_link(&other, &id, t)));
            adds.push(local(channel_link(&other, &channel(&mut rng), &id, t)));
        }
    }
    for i in 0..members / 10 {
        let id = format!("si://o/{i}");
        adds.push(local(flag_link(&other, &id, time(&mut rng))));
    }
    adds.shuffle(&mut rng);
    let half = adds.len() / 2;
    for link in &adds[..half] {
        world.add(link);
    }
    world.index();
    for link in &adds[half..] {
        world.add(link);
    }
    (world, mine, other)
}

/// For 25 random worlds, every viewer (the caller with a private store, another caller with one,
/// a caller with none, the shared view, a handle with no viewer) gets from the index the rows
/// the plain path gives, for random pages (order, offsets, limits), counts and link lists. The
/// shapes the index must answer are answered for every viewer, `mine` included.
#[test]
fn the_index_equals_the_plain_path_on_random_split_worlds() {
    let (mut served, mut total, mut mine_served, mut mine_total) = (0, 0, 0, 0);
    for seed in 100..125u64 {
        let (world, mine, other) = split_world(seed, 60 + (seed as usize % 4) * 20);
        let nobody = TestSigner::generate();
        let viewers = [
            ("mine", world.indexed.view_for(&mine.did)),
            ("other", world.indexed.view_for(&other.did)),
            ("nobody", world.indexed.view_for(&nobody.did)),
            ("shared", world.indexed.shared_only()),
            ("no viewer", world.indexed.clone()),
        ];
        let mut rng = StdRng::seed_from_u64(seed * 31);
        for round in 0..6 {
            for (sparql, must_serve) in raw_queries(&mut rng, &world) {
                for (who, view) in &viewers {
                    let (plain, _) = raw(view, &sparql, true);
                    let (fast, used) = raw(view, &sparql, false);
                    assert_eq!(fast, plain, "world {seed}, {who}, round {round}: {sparql}");
                    assert!(
                        used || !must_serve,
                        "world {seed}, {who}, round {round}: the index must answer {sparql}"
                    );
                    assert!(must_serve || !used, "must not be answered: {sparql}");
                    served += used as usize;
                    total += 1;
                    if *who == "mine" {
                        mine_served += used as usize;
                        mine_total += 1;
                    }
                }
            }
        }
    }
    eprintln!("split worlds: the index answered {served} of {total} ({mine_served} of {mine_total} for mine)");
    assert!(served * 2 > total);
    assert!(mine_served * 2 > mine_total, "the private caller is served");
}
