//! The protocol adapter against the engine: a `play` request written from a real game must give
//! exactly the engine's observation, and the bot must answer every message as specified.

use league_bot::{json, request, Bot, Brain, Reply};
use skat_core::{heuristic_setup, Agent, Card, Deal, GameState, GameType, RandomAgent, Suit};

fn game_name(state: &GameState) -> &'static str {
    match state.contract().game_type {
        GameType::Suit(Suit::Diamonds) => "diamonds",
        GameType::Suit(Suit::Hearts) => "hearts",
        GameType::Suit(Suit::Spades) => "spades",
        GameType::Suit(Suit::Clubs) => "clubs",
        _ => unreachable!("the setup heuristic only picks suit games"),
    }
}

fn list(cards: impl IntoIterator<Item = Card>) -> String {
    let v: Vec<String> = cards
        .into_iter()
        .map(|c| format!("\"{}\"", c.ascii()))
        .collect();
    format!("[{}]", v.join(", "))
}

/// The request the harness would send to the player to move (protocol.md, "Card play").
fn play_request(state: &GameState, id: u32) -> String {
    let p = state.to_move();
    let tricks: Vec<String> = state
        .tricks()
        .map(|t| {
            format!(
                "{{\"leader\": {}, \"cards\": {}}}",
                t.leader.index(),
                list(t.cards)
            )
        })
        .collect();
    let skat = if p == state.declarer() {
        list(state.skat())
    } else {
        "null".into()
    };
    format!(
        "{{\"type\": \"play\", \"id\": {id}, \"table\": \"t\", \"seat\": {}, \"hand\": {}, \"legal\": {}, \
         \"declarer\": {}, \"game\": \"{}\", \"bid\": 18, \"tricks\": [{}], \
         \"trick\": {{\"leader\": {}, \"cards\": {}}}, \"skat\": {skat}, \"open\": null, \"auction\": [18, 0, 0]}}",
        p.index(),
        list(state.hand(p)),
        list(state.legal_moves()),
        state.declarer().index(),
        game_name(state),
        tricks.join(", "),
        state.current_leader().index(),
        list(state.current_trick().iter().copied()),
    )
}

#[test]
fn requests_give_the_engines_observation() {
    let mut checked = 0;
    for seed in 0..300 {
        let deal = Deal::from_seed(seed);
        let mut state = heuristic_setup(&deal).start(&deal).unwrap();
        let mut agent = RandomAgent::new(seed);
        while !state.is_terminal() {
            let p = state.to_move();
            let msg = json::parse(&play_request(&state, 1)).unwrap();
            let obs = request::observation(&msg).unwrap();
            assert_eq!(obs, state.observation(p), "seed {seed}");
            checked += 1;
            let card = agent.choose(&state.observation(p));
            state.play(card).unwrap();
        }
    }
    assert_eq!(checked, 300 * 30);
}

fn answer(bot: &Bot, line: &str) -> json::Value {
    match bot.handle(line) {
        Reply::Answer(a) => json::parse(&a).unwrap(),
        _ => panic!("no answer to {line}"),
    }
}

#[test]
fn v4_answers_like_the_engine() {
    let bot = Bot {
        name: "test-v4".into(),
        author: None,
        brain: Brain::RulesV4,
        debug_logits: false,
    };
    let hello = answer(&bot, r#"{"type": "hello", "id": 0, "protocol": 1}"#);
    assert_eq!(hello.get("id").unwrap().as_i64(), Some(0));
    assert_eq!(hello.get("name").unwrap().as_str(), Some("test-v4"));
    assert_eq!(
        hello.get("games").unwrap().as_array().unwrap()[0].as_str(),
        Some("suit-plain")
    );
    assert!(matches!(
        bot.handle(r#"{"type": "start", "table": "t", "seat": 0, "hand": [], "seed": 1}"#),
        Reply::Silent
    ));
    assert!(matches!(
        bot.handle(r#"{"type": "mystery"}"#),
        Reply::Silent
    ));
    assert!(matches!(bot.handle("not json"), Reply::Silent));
    let unknown = answer(&bot, r#"{"type": "mystery", "id": 5}"#);
    assert!(unknown.get("error").is_some());

    for seed in 0..100 {
        let deal = Deal::from_seed(seed);
        let mut state = heuristic_setup(&deal).start(&deal).unwrap();
        let mut id = 1;
        while !state.is_terminal() {
            let a = answer(&bot, &play_request(&state, id));
            assert_eq!(a.get("id").unwrap().as_i64(), Some(id as i64));
            let card: Card = a.get("card").unwrap().as_str().unwrap().parse().unwrap();
            let p = state.to_move();
            let want = skat_core::RuleBot::decide_traced_with(
                &state.observation(p),
                skat_core::RuleBotConfig::V4,
            )
            .card;
            assert_eq!(card, want, "seed {seed}");
            state.play(card).unwrap();
            id += 1;
        }
    }
    assert!(matches!(bot.handle(r#"{"type": "bye"}"#), Reply::Bye));
}

#[test]
fn broken_requests_fall_back_to_a_legal_card() {
    let bot = Bot {
        name: "x".into(),
        author: None,
        brain: Brain::RulesV4,
        debug_logits: false,
    };
    // Grand is not ours, and the trick history is missing: still a legal card.
    let a = answer(
        &bot,
        r#"{"type": "play", "id": 9, "seat": 0, "hand": ["CJ", "D7"], "legal": ["D7"], "declarer": 1, "game": "grand"}"#,
    );
    assert_eq!(a.get("card").unwrap().as_str(), Some("D7"));
}
