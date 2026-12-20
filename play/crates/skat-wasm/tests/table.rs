//! The browser table: whole games through the JSON interface, every bot, human declarer,
//! hidden information, reproducibility and errors.

use league_bot::json::{self, Value};
use skat_wasm::Table;

fn ask(t: &mut Table, req: &str) -> Value {
    let a = t.handle(req);
    json::parse(&a).unwrap_or_else(|e| panic!("answer is not JSON ({e}): {a}"))
}

fn ok(t: &mut Table, req: &str) -> Value {
    let v = ask(t, req);
    assert!(v.get("error").is_none(), "{req} → {v:?}");
    v
}

fn strs(v: &Value) -> Vec<String> {
    v.as_array()
        .unwrap()
        .iter()
        .map(|x| x.as_str().unwrap().to_string())
        .collect()
}

fn int(v: Option<&Value>) -> i64 {
    v.and_then(Value::as_i64).unwrap()
}

fn net_table() -> Table {
    let mut t = Table::new();
    // the bots' repository keeps the weights in league/weights/, the leaderboard repository's
    // play/build.sh caches them in target/; without them stammtisch is left out
    for rel in ["league/weights/stammtisch.bin", "target/stammtisch.bin"] {
        let path = format!("{}/../../{rel}", env!("CARGO_MANIFEST_DIR"));
        if let Ok(bytes) = std::fs::read(path) {
            t.load_net(&bytes).unwrap();
            break;
        }
    }
    t
}

/// Plays the game to the end: bots via `step`, the human always plays the first legal card.
/// Returns the sequence of (seat, card).
fn play_out(t: &mut Table) -> Vec<(i64, String)> {
    let mut log = Vec::new();
    loop {
        let s = ok(t, r#"{"cmd":"state"}"#);
        if s.get("over") == Some(&Value::Bool(true)) {
            assert!(s.get("result").is_some());
            return log;
        }
        let me = int(s.get("human"));
        let mv = if int(s.get("to_move")) == me {
            let legal = strs(s.get("legal").unwrap());
            assert!(!legal.is_empty());
            ok(t, &format!(r#"{{"cmd":"play","card":"{}"}}"#, legal[0]))
        } else {
            assert_eq!(strs(s.get("legal").unwrap()).len(), 0);
            ok(t, r#"{"cmd":"step"}"#)
        };
        log.push((
            int(mv.get("seat")),
            mv.get("card").unwrap().as_str().unwrap().into(),
        ));
    }
}

#[test]
fn whole_games_with_every_bot() {
    let mut t = net_table();
    let bots = ok(&mut t, r#"{"cmd":"bots"}"#);
    let names: Vec<String> = bots
        .get("bots")
        .unwrap()
        .as_array()
        .unwrap()
        .iter()
        .filter(|b| b.get("available") == Some(&Value::Bool(true)))
        .map(|b| b.get("name").unwrap().as_str().unwrap().to_string())
        .collect();
    assert!(names.contains(&"house".to_string()));
    for (i, name) in names.iter().enumerate() {
        for human in 0..3 {
            let seed = 100 + i as i64 * 3 + human;
            let d = ok(
                &mut t,
                &format!(r#"{{"cmd":"new_deal","seed":{seed},"human":{human}}}"#),
            );
            assert_eq!(strs(d.get("hand").unwrap()).len(), 10);
            let proposal = d.get("proposal").unwrap();
            let declarer = int(proposal.get("declarer"));
            let game = proposal.get("game").unwrap().as_str().unwrap().to_string();
            let start = if declarer == human {
                let p = ok(&mut t, &format!(r#"{{"cmd":"pickup","game":"{game}"}}"#));
                let discard = strs(p.get("discard").unwrap());
                format!(
                    r#"{{"cmd":"start","declarer":{declarer},"game":"{game}","discard":["{}","{}"],"bots":["{name}","{name}","{name}"]}}"#,
                    discard[0], discard[1]
                )
            } else {
                format!(
                    r#"{{"cmd":"start","declarer":{declarer},"bots":["{name}","{name}","{name}"]}}"#
                )
            };
            ok(&mut t, &start);
            let log = play_out(&mut t);
            assert_eq!(log.len(), 30, "{name}");
        }
    }
}

#[test]
fn human_declarer_puts_down_two_cards() {
    let mut t = Table::new();
    ok(&mut t, r#"{"cmd":"new_deal","seed":7,"human":1}"#);
    let p = ok(&mut t, r#"{"cmd":"pickup","game":"hearts"}"#);
    let twelve = strs(p.get("cards").unwrap());
    assert_eq!(twelve.len(), 12);
    // put down the last two cards in display order (not necessarily the suggestion)
    let start = format!(
        r#"{{"cmd":"start","declarer":1,"game":"hearts","discard":["{}","{}"],"bots":["house","","faustregel"]}}"#,
        twelve[10], twelve[11]
    );
    let s = ok(&mut t, &start);
    assert_eq!(s.get("hand_game"), Some(&Value::Bool(false)));
    assert_eq!(
        strs(s.get("skat").unwrap()),
        vec![twelve[10].clone(), twelve[11].clone()]
    );
    assert_eq!(strs(s.get("hand").unwrap()), twelve[..10].to_vec());
    play_out(&mut t);
    let s = ok(&mut t, r#"{"cmd":"state"}"#);
    let r = s.get("result").unwrap();
    assert_eq!(int(r.get("declarer")), 1);
    assert_eq!(
        int(r.get("declarer_points")) + int(r.get("defender_points")),
        120
    );
}

#[test]
fn hidden_cards_stay_hidden_until_the_end() {
    let mut t = Table::new();
    let d = ok(&mut t, r#"{"cmd":"new_deal","seed":3,"human":0}"#);
    let declarer = int(d.get("proposal").unwrap().get("declarer"));
    let defender_seat = (declarer + 1) % 3;
    // sit the human as a defender
    let d = ok(
        &mut t,
        &format!(r#"{{"cmd":"new_deal","seed":3,"human":{defender_seat}}}"#),
    );
    assert!(d.get("skat").is_none());
    let s = ok(
        &mut t,
        &format!(r#"{{"cmd":"start","declarer":{declarer},"bots":["random","random","random"]}}"#),
    );
    assert!(s.get("skat").unwrap().is_null());
    assert!(s.get("deal").is_none() && s.get("result").is_none());
    // nobody can pick up the Skat of a game in progress
    assert!(ask(&mut t, r#"{"cmd":"pickup","game":"clubs"}"#)
        .get("error")
        .is_some());
    play_out(&mut t);
    let s = ok(&mut t, r#"{"cmd":"state"}"#);
    let deal = s.get("deal").unwrap();
    let mut all: Vec<String> = deal
        .get("hands")
        .unwrap()
        .as_array()
        .unwrap()
        .iter()
        .flat_map(strs)
        .collect();
    all.extend(strs(deal.get("skat").unwrap()));
    all.sort();
    all.dedup();
    assert_eq!(all.len(), 32);
}

#[test]
fn games_are_reproducible() {
    let run = || {
        let mut t = Table::new();
        ok(&mut t, r#"{"cmd":"new_deal","seed":42,"human":2}"#);
        let d = ok(&mut t, r#"{"cmd":"new_deal","seed":42,"human":2}"#);
        let decl = int(d.get("proposal").unwrap().get("declarer"));
        let decl = if decl == 2 { 0 } else { decl }; // a bot declares
        ok(
            &mut t,
            &format!(r#"{{"cmd":"start","declarer":{decl},"bots":["house","house",""]}}"#),
        );
        play_out(&mut t)
    };
    assert_eq!(run(), run());
}

#[test]
fn errors_leave_the_game_unchanged() {
    let mut t = Table::new();
    assert!(ask(&mut t, r#"{"cmd":"state"}"#).get("error").is_some());
    assert!(ask(&mut t, "not json").get("error").is_some());
    assert!(ask(&mut t, r#"{"cmd":"nope"}"#).get("error").is_some());
    assert!(ask(&mut t, r#"{"cmd":"new_deal","seed":-1,"human":0}"#)
        .get("error")
        .is_some());
    ok(&mut t, r#"{"cmd":"new_deal","seed":5,"human":0}"#);
    // unknown bot, net not loaded, grand not offered, bad discard
    for req in [
        r#"{"cmd":"start","declarer":1,"bots":["","nobody","house"]}"#,
        r#"{"cmd":"start","declarer":1,"bots":["","stammtisch","house"]}"#,
        r#"{"cmd":"start","declarer":0,"game":"grand","discard":["CJ","SJ"],"bots":["","house","house"]}"#,
        r#"{"cmd":"start","declarer":0,"game":"clubs","hand":true,"bots":["","house","house"]}"#,
        r#"{"cmd":"start","declarer":0,"game":"clubs","discard":["CJ"],"bots":["","house","house"]}"#,
    ] {
        assert!(ask(&mut t, req).get("error").is_some(), "{req}");
    }
    let p = ok(&mut t, r#"{"cmd":"pickup","game":"clubs"}"#);
    let discard = strs(p.get("discard").unwrap());
    let s = ok(
        &mut t,
        &format!(
            r#"{{"cmd":"start","declarer":0,"game":"clubs","discard":["{}","{}"],"bots":["","house","house"]}}"#,
            discard[0], discard[1]
        ),
    );
    // Forehand (the human) leads: a bot cannot step, an illegal or foreign card is refused
    assert_eq!(int(s.get("to_move")), 0);
    assert!(ask(&mut t, r#"{"cmd":"step"}"#).get("error").is_some());
    let hand = strs(s.get("hand").unwrap());
    let foreign = ["CJ", "SJ", "HJ", "DJ", "CA", "SA", "HA", "DA"]
        .iter()
        .find(|c| !hand.contains(&c.to_string()))
        .unwrap();
    assert!(
        ask(&mut t, &format!(r#"{{"cmd":"play","card":"{foreign}"}}"#))
            .get("error")
            .is_some()
    );
    let after = ok(&mut t, r#"{"cmd":"state"}"#);
    assert_eq!(strs(after.get("hand").unwrap()), hand);
    let hint = ok(&mut t, r#"{"cmd":"hint","bot":"faustregel"}"#);
    assert!(hand.contains(&hint.get("card").unwrap().as_str().unwrap().to_string()));
}
