//! Classes without a flag, and classes with more than one constraint: the index orders their
//! members by the `since` of the type index and answers as the SPARQL path does.

use super::*;

const TITLE: &str = "si://title";
const BODY: &str = "si://body";
const NOTE: &str = "si://Note";

fn shape(class: &str, properties: &str) -> Arc<ModelShape> {
    Arc::new(
        parse_shape_from_json(
            &format!(r#"{{"className":"{class}","properties":{{{properties}}},"relations":{{}}}}"#),
            class,
        )
        .unwrap(),
    )
}

/// `Memo`: a title and a body, both required, and no flag.
fn memo_shape() -> Arc<ModelShape> {
    shape(
        "Memo",
        &format!(
            r#""title":{{"predicate":"{TITLE}","required":true}},
               "body":{{"predicate":"{BODY}","required":true}}"#
        ),
    )
}

/// `Note`: a flag and a required body.
fn note_shape() -> Arc<ModelShape> {
    shape(
        "Note",
        &format!(
            r#""type":{{"predicate":"{TYPE}","required":true,"flag":true,"initial":"{NOTE}"}},
               "body":{{"predicate":"{BODY}","required":true}}"#
        ),
    )
}

fn world_of(shape: Arc<ModelShape>) -> World {
    let mut world = World::empty();
    world
        .resolver
        .register_arc(&shape.target_class, shape.clone());
    world.shape = shape;
    world
}

fn newest_first(order: &str) -> ModelQueryInput {
    query(json!({"limit": 20, "count": true, "order": [["timestamp", order]]}))
}

/// A class of required properties only is served by the index. Its members are the subjects
/// that hold every property, they are ordered by the latest of the earliest link of each
/// property, and a later write adds, moves or drops a member.
#[tokio::test]
async fn a_class_without_a_flag_is_served_in_the_order_of_its_since() {
    let world = world_of(memo_shape());
    let s = [TestSigner::generate(), TestSigner::generate()];
    // Written before the index is built.
    world.add(&signed(
        &s[0],
        "si://m/a",
        TITLE,
        "literal:string:t",
        T0 + 1,
    ));
    world.add(&signed(&s[0], "si://m/a", BODY, "literal:string:b", T0 + 8));
    world.add(&signed(
        &s[0],
        "si://m/b",
        TITLE,
        "literal:string:t",
        T0 + 9,
    ));
    world.add(&signed(&s[0], "si://m/b", BODY, "literal:string:b", T0 + 2));
    world.add(&signed(
        &s[0],
        "si://m/c",
        TITLE,
        "literal:string:t",
        T0 + 3,
    ));
    world.index();
    // Written after: d holds both at once; e holds a title by each author, the earlier one by
    // the second.
    world.add(&signed(
        &s[0],
        "si://m/d",
        TITLE,
        "literal:string:t",
        T0 + 4,
    ));
    world.add(&signed(&s[0], "si://m/d", BODY, "literal:string:b", T0 + 4));
    world.add(&signed(
        &s[0],
        "si://m/e",
        TITLE,
        "literal:string:t",
        T0 + 5,
    ));
    world.add(&signed(
        &s[1],
        "si://m/e",
        TITLE,
        "literal:string:u",
        T0 + 1,
    ));
    world.add(&signed(&s[0], "si://m/e", BODY, "literal:string:b", T0 + 6));

    let asc = newest_first("ASC");
    assert!(world.compare(&asc, "ascending").await, "the index answers");
    let page = world.run(&world.indexed, &asc).await;
    assert_eq!(
        ids(&page),
        ["si://m/d", "si://m/e", "si://m/a", "si://m/b"],
        "d at 4, e at 6, a at 8, b at 9; c lacks a body"
    );
    assert_eq!(page.total_count, Some(4));
    assert!(world.compare(&newest_first("DESC"), "descending").await);

    // c gains its body and joins at that time; b loses its title and leaves.
    world.add(&signed(&s[0], "si://m/c", BODY, "literal:string:b", T0 + 7));
    world.remove(&signed(
        &s[0],
        "si://m/b",
        TITLE,
        "literal:string:t",
        T0 + 9,
    ));
    assert!(world.compare(&asc, "after the writes").await);
    let page = world.run(&world.indexed, &asc).await;
    assert_eq!(ids(&page), ["si://m/d", "si://m/e", "si://m/c", "si://m/a"]);
    assert_eq!(page.total_count, Some(4));
}

/// A class with a flag and a required property enters the order when the later of the two
/// arrives, and the flag alone puts nothing in it.
#[tokio::test]
async fn a_flag_and_a_property_are_the_latest_of_their_earliest_links() {
    let world = world_of(note_shape());
    let s = TestSigner::generate();
    world.add(&signed(&s, "si://n/a", TYPE, NOTE, T0 + 5));
    world.add(&signed(&s, "si://n/a", BODY, "literal:string:b", T0 + 2));
    world.add(&signed(&s, "si://n/b", TYPE, NOTE, T0 + 1));
    world.add(&signed(&s, "si://n/b", BODY, "literal:string:b", T0 + 8));
    world.add(&signed(&s, "si://n/c", TYPE, NOTE, T0 + 3));
    world.index();
    let asc = newest_first("ASC");
    assert!(world.compare(&asc, "ascending").await, "the index answers");
    let page = world.run(&world.indexed, &asc).await;
    assert_eq!(ids(&page), ["si://n/a", "si://n/b"], "a at 5, b at 8");
    world.add(&signed(&s, "si://n/c", BODY, "literal:string:b", T0 + 6));
    assert!(world.compare(&asc, "after c's body").await);
    let page = world.run(&world.indexed, &asc).await;
    assert_eq!(ids(&page), ["si://n/a", "si://n/c", "si://n/b"]);
}

/// Random worlds of a flagless class: many equal times, links by two authors, removals, half the
/// links before the index is built. Every random page and count equals the SPARQL path's.
#[tokio::test]
async fn a_flagless_class_equals_the_sparql_path_on_random_worlds() {
    let mut served = 0;
    for seed in 0..6u64 {
        let world = world_of(memo_shape());
        let mut rng = StdRng::seed_from_u64(seed);
        let s = [TestSigner::generate(), TestSigner::generate()];
        let mut written = Vec::new();
        for i in 0..60 {
            let id = format!("si://m/{:08x}-{i}", rng.gen::<u32>());
            for predicate in [TITLE, BODY] {
                for author in &s {
                    if rng.gen_bool(0.6) {
                        let t = T0 + rng.gen_range(0..8);
                        written.push(signed(author, &id, predicate, "literal:string:v", t));
                    }
                }
            }
        }
        let (before, after) = written.split_at(written.len() / 2);
        for link in before {
            world.add(link);
        }
        world.index();
        for link in after {
            world.add(link);
        }
        for link in written.iter().filter(|_| rng.gen_bool(0.1)) {
            world.remove(link);
        }
        for round in 0..40 {
            let offset = [0, 0, 3, 20][rng.gen_range(0..4)];
            let direction = ["ASC", "DESC"][rng.gen_range(0..2)];
            let q = query(json!({
                "limit": rng.gen_range(1..=25),
                "offset": offset,
                "count": true,
                "order": [["timestamp", direction]],
            }));
            served += world
                .compare(&q, &format!("seed {seed}, round {round}"))
                .await as usize;
        }
    }
    assert!(
        served > 150,
        "most pages come from the index: {served} of 240"
    );
}
