//! Choosing who declares which game. Bidding and Skat handling are out of scope,
//! so a simple deterministic heuristic stands in for them.
//!
//! The heuristic is a placeholder. It only needs to produce plausible games for
//! self-play and evaluation, not strong ones. It only picks suit games (no Grand,
//! Null or Hand games for now).
//! Those can still be set up explicitly with [`Setup`] or [`GameState::new`].

use crate::card::{Card, Rank, Suit};
use crate::cards::CardSet;
use crate::deal::Deal;
use crate::error::SetupError;
use crate::position::Position;
use crate::rules::{Contract, GameType};
use crate::state::GameState;

/// Who declares, what they play, and what they discard (`None` for Hand games).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Setup {
    pub declarer: Position,
    pub contract: Contract,
    pub discard: Option<CardSet>,
}

impl Setup {
    pub fn start(&self, deal: &Deal) -> Result<GameState, SetupError> {
        GameState::new(deal, self.declarer, self.contract, self.discard)
    }
}

/// Games the heuristic chooses from. For now only suit games: the bots focus on
/// them, and Grand and Null are ignored. (The engine itself supports all game types.)
const TRUMP_GAMES: [GameType; 4] = [
    GameType::Suit(Suit::Diamonds),
    GameType::Suit(Suit::Hearts),
    GameType::Suit(Suit::Spades),
    GameType::Suit(Suit::Clubs),
];

/// Rough hand strength for a trump game (higher is better). Null scores very low.
pub fn hand_strength(cards: CardSet, game: GameType) -> i32 {
    match game {
        GameType::Suit(trump) => {
            let num_trumps = (cards & game.trumps()).len() as i32;
            let mut s = 10 * num_trumps;
            s += jack_bonus(cards);
            if cards.contains(Card::new(trump, Rank::Ace)) {
                s += 3;
            }
            if cards.contains(Card::new(trump, Rank::Ten)) {
                s += 2;
            }
            for side in Suit::ALL.into_iter().filter(|&x| x != trump) {
                s += side_suit_score(cards, side, num_trumps);
            }
            s
        }
        GameType::Grand => {
            let mut s = 20 * (cards & CardSet::JACKS).len() as i32 + jack_bonus(cards);
            for suit in Suit::ALL {
                s += grand_suit_score(cards, suit);
            }
            s
        }
        GameType::Null => i32::MIN / 2,
    }
}

fn jack_bonus(cards: CardSet) -> i32 {
    [
        (Suit::Clubs, 4),
        (Suit::Spades, 3),
        (Suit::Hearts, 2),
        (Suit::Diamonds, 1),
    ]
    .into_iter()
    .filter(|&(s, _)| cards.contains(Card::new(s, Rank::Jack)))
    .map(|(_, b)| b)
    .sum()
}

fn plain_suit(cards: CardSet, suit: Suit) -> (CardSet, bool, bool) {
    let c = cards & (CardSet::of_suit(suit) - CardSet::JACKS);
    (
        c,
        c.contains(Card::new(suit, Rank::Ace)),
        c.contains(Card::new(suit, Rank::Ten)),
    )
}

fn side_suit_score(cards: CardSet, suit: Suit, num_trumps: i32) -> i32 {
    let (c, ace, ten) = plain_suit(cards, suit);
    let n = c.len() as i32;
    if n == 0 {
        return if num_trumps >= 4 { 3 } else { 0 };
    }
    let mut s = 0;
    if ace {
        s += 8;
    }
    if ten {
        s += if ace {
            5
        } else if n == 1 {
            -4
        } else {
            0
        };
    }
    let losers = n - ace as i32 - (ace && ten) as i32;
    s - 2 * losers
}

fn grand_suit_score(cards: CardSet, suit: Suit) -> i32 {
    let (c, ace, ten) = plain_suit(cards, suit);
    let n = c.len() as i32;
    let mut s = 0;
    if ace {
        s += 10;
    }
    if ten {
        s += if ace { 7 } else { -3 };
    }
    let small = n - ace as i32 - ten as i32;
    s - small * if ace { 1 } else { 3 }
}

/// The best 2 cards to discard from 12 for `game`: maximises the strength of the
/// remaining hand, plus a little for points put into the Skat (they count for the declarer).
pub fn best_discard(cards12: CardSet, game: GameType) -> (CardSet, i32) {
    let v = cards12.to_vec();
    let mut best = (CardSet::EMPTY, i32::MIN);
    for i in 0..v.len() {
        for j in i + 1..v.len() {
            let d = CardSet::single(v[i]).with(v[j]);
            let score = 2 * hand_strength(cards12 - d, game) + d.points() as i32;
            if score > best.1 {
                best = (d, score);
            }
        }
    }
    best
}

/// Picks the declarer (the strongest 10-card hand; Forehand wins ties), who then
/// picks up the Skat and chooses the trump game and discard with the best score.
/// How strongly the heuristic wants to declare with these 10 cards (best suit game).
pub fn declarer_strength(hand: CardSet) -> i32 {
    TRUMP_GAMES
        .iter()
        .map(|&g| hand_strength(hand, g))
        .max()
        .unwrap()
}

/// The declarer the heuristic picks: the strongest hand; ties go to the earlier seat.
pub fn heuristic_declarer(strengths: [i32; 3]) -> Position {
    let mut declarer = Position::Forehand;
    for p in Position::ALL {
        if strengths[p.index()] > strengths[declarer.index()] {
            declarer = p;
        }
    }
    declarer
}

/// The game and discard the heuristic picks for the declarer's 12 cards (hand + Skat).
pub fn heuristic_contract(cards12: CardSet) -> (GameType, CardSet) {
    let mut best: Option<(GameType, CardSet, i32)> = None;
    for g in TRUMP_GAMES {
        let (d, s) = best_discard(cards12, g);
        if best.is_none_or(|(_, _, bs)| s > bs) {
            best = Some((g, d, s));
        }
    }
    let (game, discard, _) = best.unwrap();
    (game, discard)
}

pub fn heuristic_setup(deal: &Deal) -> Setup {
    let declarer = heuristic_declarer(Position::ALL.map(|p| declarer_strength(deal.hand(p))));
    let (game, discard) = heuristic_contract(deal.hand(declarer) | deal.skat);
    Setup {
        declarer,
        contract: Contract::new(game, false),
        discard: Some(discard),
    }
}
