//! The engine and our bots in the browser: one human against two bots, for the play page of
//! the leaderboard website. Compiled to `wasm32-unknown-unknown` with no dependencies besides
//! our own crates, and driven from a Web Worker (`web/play/worker.js`).
//!
//! The interface is one JSON request in, one JSON answer out ([`Table::handle`]); the wasm
//! exports at the bottom only move bytes. Cards are ASCII (`"CJ"`, `"S10"`), seats are 0/1/2
//! (Forehand, Middlehand, Rearhand), games are `"clubs"`, `"spades"`, `"hearts"`,
//! `"diamonds"`: plain suit games only (no Hand, Grand, Null, Ouvert or announcements), the
//! games our leaderboard bots declare (`suit-plain`). Errors are `{"error": "..."}`.
//!
//! Requests (`cmd`):
//! * `bots`: the bots on offer.
//! * `new_deal {seed, human}`: deals from `seed` (the engine's reproducible deal); the human
//!   sits in seat `human`. Answers the human's hand and the setup heuristic's proposal
//!   (declarer and game). Nothing about the other hands or the Skat leaves the table.
//! * `pickup {game}`: the human declares: their 12 cards (hand + Skat), the Skat and the
//!   suggested discard for `game`.
//! * `start {declarer, game, discard, bots}`: starts the game. A bot declarer plays the
//!   heuristic's game and discard (`game`, `discard` are ignored); a human declarer plays
//!   `game` with `discard` (2 of their 12 cards). `hand: true` is refused.
//!   `bots` names one bot per seat (the human's entry is ignored).
//! * `state`: the human's view: own hand, legal cards, the trick on the table, the last
//!   trick, tricks per seat; after the game also all original hands, the Skat and the result.
//! * `step`: a bot to move plays; `play {card}`: the human plays. Both answer
//!   `{seat, card, trick}` (`trick` = the completed trick or `null`).
//! * `hint {bot}`: the card `bot` would play in the human's place.
//! * `sort {cards, game}`: cards in display order (trumps first).
//!
//! Everything is seeded: a game is reproducible from (seed, human seat, setup, bots).
//! The browser holds the whole engine, so a determined visitor can read the hidden cards
//! out of memory; this is a casual table, not a tournament.

use league_bot::json::{self, quote, Value};
use league_bot::net::{Announced, Net};
use skat_core::setup::{best_discard, heuristic_contract};
use skat_core::{
    Agent, Card, CardSet, Contract, Deal, GameResult, GameState, GameType, HouseAgent, Position,
    RandomAgent, RuleBot, RuleBotConfig, Suit, Trick,
};
use std::cell::RefCell;

/// The bots on offer: (name, needs the network weights).
pub const BOTS: [(&str, bool); 4] = [
    ("house", false),
    ("faustregel", false),
    ("stammtisch", true),
    ("random", false),
];

enum Bot {
    House(HouseAgent),
    Faustregel,
    Stammtisch,
    Random(RandomAgent),
}

struct Game {
    deal: Deal,
    human: Position,
    state: GameState,
    /// One bot per seat; `None` for the human's seat.
    bots: [Option<Bot>; 3],
    names: [String; 3],
}

struct Pending {
    seed: u64,
    deal: Deal,
    human: Position,
}

#[derive(Default)]
pub struct Table {
    net: Option<Net>,
    pending: Option<Pending>,
    game: Option<Game>,
}

type Answer = Result<String, String>;

fn cards_json(cards: impl IntoIterator<Item = Card>) -> String {
    let v: Vec<String> = cards.into_iter().map(|c| quote(&c.ascii())).collect();
    format!("[{}]", v.join(","))
}

fn sorted(game: GameType, cards: CardSet) -> String {
    cards_json(game.sort_for_display(cards))
}

fn parse_game(v: Option<&Value>) -> Result<GameType, String> {
    let s = v.and_then(Value::as_str).ok_or("missing game")?;
    let suit = match s {
        "clubs" => Suit::Clubs,
        "spades" => Suit::Spades,
        "hearts" => Suit::Hearts,
        "diamonds" => Suit::Diamonds,
        other => return Err(format!("unknown or unsupported game {other}")),
    };
    Ok(GameType::Suit(suit))
}

fn game_name(g: GameType) -> &'static str {
    match g {
        GameType::Suit(Suit::Clubs) => "clubs",
        GameType::Suit(Suit::Spades) => "spades",
        GameType::Suit(Suit::Hearts) => "hearts",
        GameType::Suit(Suit::Diamonds) => "diamonds",
        GameType::Grand => "grand",
        GameType::Null => "null",
    }
}

fn parse_card(v: Option<&Value>) -> Result<Card, String> {
    let s = v.and_then(Value::as_str).ok_or("missing card")?;
    s.parse::<Card>().map_err(|e| format!("{s}: {e}"))
}

fn parse_cards(v: Option<&Value>) -> Result<CardSet, String> {
    let a = v.and_then(Value::as_array).ok_or("missing cards")?;
    let mut set = CardSet::EMPTY;
    for x in a {
        let c = parse_card(Some(x))?;
        if set.contains(c) {
            return Err(format!("{} given twice", c.ascii()));
        }
        set.insert(c);
    }
    Ok(set)
}

fn seat(v: Option<&Value>, what: &str) -> Result<Position, String> {
    match v.and_then(Value::as_i64) {
        Some(i @ 0..=2) => Ok(Position::from_index(i as usize)),
        _ => Err(format!("{what} must be a seat 0, 1 or 2")),
    }
}

fn flag(v: Option<&Value>) -> bool {
    matches!(v, Some(Value::Bool(true)))
}

fn trick_json(t: &Trick) -> String {
    let cards: Vec<String> = (0..3)
        .map(|i| {
            format!(
                "[{},{}]",
                t.player_of(i).index(),
                quote(&t.cards[i].ascii())
            )
        })
        .collect();
    format!(
        "{{\"leader\":{},\"cards\":[{}],\"winner\":{}}}",
        t.leader.index(),
        cards.join(","),
        t.winner.index()
    )
}

fn result_json(r: &GameResult) -> String {
    let matadors = match r.matadors {
        Some(m) => format!("{{\"with\":{},\"count\":{}}}", m.with, m.count),
        None => "null".into(),
    };
    format!(
        "{{\"declarer\":{},\"game\":{},\"hand\":{},\"declarer_won\":{},\"declarer_points\":{},\
         \"defender_points\":{},\"declarer_tricks\":{},\"defender_tricks\":{},\"schneider\":{},\
         \"schwarz\":{},\"matadors\":{matadors},\"game_value\":{},\"declarer_score\":{},\
         \"defender_score\":{}}}",
        r.declarer.index(),
        quote(game_name(r.contract.game_type)),
        r.contract.hand,
        r.declarer_won,
        r.declarer_card_points,
        r.defender_card_points,
        r.declarer_tricks,
        r.defender_tricks,
        r.schneider,
        r.schwarz,
        r.game_value,
        r.declarer_score,
        r.defender_score
    )
}

impl Table {
    pub fn new() -> Table {
        Table::default()
    }

    /// Loads the network of `stammtisch` (`league/export_weights.py` format).
    pub fn load_net(&mut self, bytes: &[u8]) -> Result<(), String> {
        self.net = Some(Net::from_bytes(bytes)?);
        Ok(())
    }

    /// One request (a JSON object) → one JSON answer.
    pub fn handle(&mut self, request: &str) -> String {
        let answer = json::parse(request)
            .map_err(|e| format!("bad JSON: {e}"))
            .and_then(|msg| {
                let cmd = msg.get("cmd").and_then(Value::as_str).unwrap_or("");
                match cmd {
                    "bots" => Ok(self.bots()),
                    "new_deal" => self.new_deal(&msg),
                    "pickup" => self.pickup(&msg),
                    "start" => self.start(&msg),
                    "state" => self.state(),
                    "step" => self.step(),
                    "play" => self.play(&msg),
                    "hint" => self.hint(&msg),
                    "sort" => {
                        let g = parse_game(msg.get("game"))?;
                        Ok(format!(
                            "{{\"cards\":{}}}",
                            sorted(g, parse_cards(msg.get("cards"))?)
                        ))
                    }
                    other => Err(format!("unknown cmd {other:?}")),
                }
            });
        match answer {
            Ok(s) => s,
            Err(e) => format!("{{\"error\":{}}}", quote(&e)),
        }
    }

    fn bots(&self) -> String {
        let v: Vec<String> = BOTS
            .iter()
            .map(|&(name, net)| {
                format!(
                    "{{\"name\":{},\"available\":{}}}",
                    quote(name),
                    !net || self.net.is_some()
                )
            })
            .collect();
        format!("{{\"bots\":[{}]}}", v.join(","))
    }

    fn new_deal(&mut self, msg: &Value) -> Answer {
        let seed = msg
            .get("seed")
            .and_then(Value::as_i64)
            .filter(|&s| s >= 0)
            .ok_or("seed must be a non-negative integer")? as u64;
        let human = seat(msg.get("human"), "human")?;
        let deal = Deal::from_seed(seed);
        let setup = skat_core::heuristic_setup(&deal);
        let answer = format!(
            "{{\"seed\":{seed},\"human\":{},\"hand\":{},\"proposal\":{{\"declarer\":{},\"game\":{}}}}}",
            human.index(),
            sorted(GameType::Grand, deal.hand(human)),
            setup.declarer.index(),
            quote(game_name(setup.contract.game_type))
        );
        self.pending = Some(Pending { seed, deal, human });
        self.game = None;
        Ok(answer)
    }

    fn pickup(&self, msg: &Value) -> Answer {
        let p = self.pending.as_ref().ok_or("no deal")?;
        let g = parse_game(msg.get("game"))?;
        let twelve = p.deal.hand(p.human) | p.deal.skat;
        let (discard, _) = best_discard(twelve, g);
        Ok(format!(
            "{{\"cards\":{},\"skat\":{},\"discard\":{}}}",
            sorted(g, twelve),
            sorted(g, p.deal.skat),
            sorted(g, discard)
        ))
    }

    fn make_bot(&self, name: &str, seed: u64) -> Result<Bot, String> {
        Ok(match name {
            "house" => Bot::House(HouseAgent::new(seed)),
            "faustregel" => Bot::Faustregel,
            "stammtisch" if self.net.is_some() => Bot::Stammtisch,
            "stammtisch" => return Err("the network of stammtisch is not loaded".into()),
            "random" => Bot::Random(RandomAgent::new(seed)),
            other => return Err(format!("unknown bot {other:?}")),
        })
    }

    fn start(&mut self, msg: &Value) -> Answer {
        let p = self.pending.as_ref().ok_or("no deal")?;
        let declarer = seat(msg.get("declarer"), "declarer")?;
        let (contract, discard) = if declarer == p.human {
            let g = parse_game(msg.get("game"))?;
            if flag(msg.get("hand")) {
                // the bots (and the rule bot's world sampler) only know plain suit games
                return Err("Hand games are not offered".into());
            }
            (
                Contract::new(g, false),
                Some(parse_cards(msg.get("discard"))?),
            )
        } else {
            let (g, d) = heuristic_contract(p.deal.hand(declarer) | p.deal.skat);
            (Contract::new(g, false), Some(d))
        };
        let state =
            GameState::new(&p.deal, declarer, contract, discard).map_err(|e| e.to_string())?;
        let names_in = msg
            .get("bots")
            .and_then(Value::as_array)
            .ok_or("missing bots")?;
        if names_in.len() != 3 {
            return Err("bots must name one bot per seat".into());
        }
        let mut bots: [Option<Bot>; 3] = [None, None, None];
        let mut names: [String; 3] = Default::default();
        for s in Position::ALL {
            if s == p.human {
                names[s.index()] = "human".into();
                continue;
            }
            let name = names_in[s.index()]
                .as_str()
                .ok_or("bot names must be strings")?;
            // a seed per seat, so that two copies of a bot do not draw the same worlds
            let seed = p.seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) ^ (s.index() as u64 + 1);
            bots[s.index()] = Some(self.make_bot(name, seed)?);
            names[s.index()] = name.to_string();
        }
        let p = self.pending.take().expect("checked above");
        self.game = Some(Game {
            deal: p.deal,
            human: p.human,
            state,
            bots,
            names,
        });
        self.state()
    }

    fn game(&self) -> Result<&Game, String> {
        self.game.as_ref().ok_or_else(|| "no game".to_string())
    }

    fn state(&self) -> Answer {
        let g = self.game()?;
        let st = &g.state;
        let gt = st.contract().game_type;
        let me = g.human;
        let over = st.is_terminal();
        let to_move = if over {
            "null".to_string()
        } else {
            st.to_move().index().to_string()
        };
        let legal = if !over && st.to_move() == me {
            sorted(gt, st.legal_moves())
        } else {
            "[]".into()
        };
        let leader = st.current_leader();
        let trick: Vec<String> = st
            .current_trick()
            .iter()
            .enumerate()
            .map(|(i, c)| format!("[{},{}]", leader.offset(i).index(), quote(&c.ascii())))
            .collect();
        let last = st
            .last_trick()
            .map(|t| trick_json(&t))
            .unwrap_or_else(|| "null".into());
        let mut won = [0u32; 3];
        for t in st.tricks() {
            won[t.winner.index()] += 1;
        }
        // the Skat as the declarer put it down: theirs to see, everyone's after the game
        let skat = if over || st.declarer() == me {
            sorted(gt, st.skat())
        } else {
            "null".into()
        };
        let reveal = if over {
            let hands: Vec<String> = Position::ALL
                .iter()
                .map(|&s| sorted(gt, g.deal.hand(s)))
                .collect();
            format!(
                ",\"deal\":{{\"hands\":[{}],\"skat\":{}}},\"result\":{}",
                hands.join(","),
                sorted(gt, g.deal.skat),
                st.result()
                    .map(|r| result_json(&r))
                    .unwrap_or("null".into())
            )
        } else {
            String::new()
        };
        let names: Vec<String> = g.names.iter().map(|n| quote(n)).collect();
        Ok(format!(
            "{{\"human\":{},\"declarer\":{},\"game\":{},\"hand_game\":{},\"bots\":[{}],\
             \"to_move\":{to_move},\"over\":{over},\"hand\":{},\"legal\":{legal},\
             \"trick\":[{}],\"last_trick\":{last},\"tricks_won\":[{},{},{}],\"skat\":{skat}{reveal}}}",
            me.index(),
            st.declarer().index(),
            quote(game_name(gt)),
            st.contract().hand,
            names.join(","),
            sorted(gt, st.hand(me)),
            trick.join(","),
            won[0],
            won[1],
            won[2],
        ))
    }

    fn bot_card(net: Option<&Net>, bot: &mut Bot, state: &GameState, s: Position) -> Card {
        let obs = state.observation(s);
        let fallback = obs.legal_moves.lowest().expect("a legal card");
        if obs.legal_moves.len() == 1 {
            return fallback;
        }
        let card = match bot {
            Bot::House(h) => h.choose(&obs),
            Bot::Faustregel => RuleBot::decide_traced_with(&obs, RuleBotConfig::V4).card,
            // plain suit games: no announcements
            Bot::Stammtisch => match net.map(|n| n.decide(&obs, Announced::default())) {
                Some(Ok((c, _))) => c,
                _ => fallback,
            },
            Bot::Random(r) => r.choose(&obs),
        };
        // never let a bot bug stop the game
        if obs.legal_moves.contains(card) {
            card
        } else {
            fallback
        }
    }

    fn apply(g: &mut Game, s: Position, card: Card) -> Answer {
        let trick = g.state.play(card).map_err(|e| e.to_string())?;
        Ok(format!(
            "{{\"seat\":{},\"card\":{},\"trick\":{}}}",
            s.index(),
            quote(&card.ascii()),
            trick.map(|t| trick_json(&t)).unwrap_or("null".into())
        ))
    }

    fn step(&mut self) -> Answer {
        let net = self.net.as_ref();
        let g = self.game.as_mut().ok_or("no game")?;
        if g.state.is_terminal() {
            return Err("the game is over".into());
        }
        let s = g.state.to_move();
        let state = g.state;
        let bot = g.bots[s.index()].as_mut().ok_or("the human is to move")?;
        let card = Table::bot_card(net, bot, &state, s);
        Table::apply(g, s, card)
    }

    fn play(&mut self, msg: &Value) -> Answer {
        let card = parse_card(msg.get("card"))?;
        let g = self.game.as_mut().ok_or("no game")?;
        if g.state.is_terminal() || g.state.to_move() != g.human {
            return Err("not your turn".into());
        }
        let s = g.human;
        Table::apply(g, s, card)
    }

    fn hint(&self, msg: &Value) -> Answer {
        let name = msg
            .get("bot")
            .and_then(Value::as_str)
            .ok_or("missing bot")?;
        let g = self.game()?;
        if g.state.is_terminal() || g.state.to_move() != g.human {
            return Err("not your turn".into());
        }
        let seed = g.state.played().len() as u64 * 7919 + 17;
        let mut bot = self.make_bot(name, seed)?;
        let card = Table::bot_card(self.net.as_ref(), &mut bot, &g.state, g.human);
        Ok(format!("{{\"card\":{}}}", quote(&card.ascii())))
    }
}

// ---------------------------------------------------------------- wasm exports

thread_local! {
    static TABLE: RefCell<Table> = RefCell::new(Table::new());
    static OUT: RefCell<Vec<u8>> = const { RefCell::new(Vec::new()) };
}

/// Memory for an input of `len` bytes, to be filled by JavaScript and passed back.
#[no_mangle]
pub extern "C" fn wasm_alloc(len: usize) -> *mut u8 {
    let mut v = Vec::<u8>::with_capacity(len.max(1));
    let p = v.as_mut_ptr();
    std::mem::forget(v);
    p
}

/// Frees memory from [`wasm_alloc`].
///
/// # Safety
/// `ptr` and `len` must come from one call of `wasm_alloc`, freed once.
#[no_mangle]
pub unsafe extern "C" fn wasm_free(ptr: *mut u8, len: usize) {
    drop(Vec::from_raw_parts(ptr, 0, len.max(1)));
}

/// Loads the network weights; 0 on success, 1 on a bad file.
///
/// # Safety
/// `ptr` must point to `len` initialised bytes (from [`wasm_alloc`]).
#[no_mangle]
pub unsafe extern "C" fn load_net(ptr: *const u8, len: usize) -> i32 {
    let bytes = std::slice::from_raw_parts(ptr, len);
    TABLE.with(|t| t.borrow_mut().load_net(bytes).map_or(1, |_| 0))
}

/// Handles one JSON request of `len` UTF-8 bytes at `ptr`; the answer is at the returned
/// pointer, [`answer_len`] bytes long, valid until the next request.
///
/// # Safety
/// `ptr` must point to `len` initialised bytes (from [`wasm_alloc`]).
#[no_mangle]
pub unsafe extern "C" fn request(ptr: *const u8, len: usize) -> *const u8 {
    let bytes = std::slice::from_raw_parts(ptr, len);
    let answer = match std::str::from_utf8(bytes) {
        Ok(s) => TABLE.with(|t| t.borrow_mut().handle(s)),
        Err(_) => "{\"error\":\"request is not UTF-8\"}".to_string(),
    };
    OUT.with(|o| {
        let mut o = o.borrow_mut();
        *o = answer.into_bytes();
        o.as_ptr()
    })
}

/// Length of the last answer of [`request`].
#[no_mangle]
pub extern "C" fn answer_len() -> usize {
    OUT.with(|o| o.borrow().len())
}
