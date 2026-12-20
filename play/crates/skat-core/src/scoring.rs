//! Matadors, game value and Seeger-Fabian scoring.

use crate::card::{Card, Rank, Suit};
use crate::cards::CardSet;
use crate::position::Position;
use crate::rules::{Contract, GameType};

/// "With N" or "without N" matadors.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Matadors {
    pub with: bool,
    pub count: u32,
}

const JACKS_HIGH_FIRST: [Card; 4] = [
    Card::new(Suit::Clubs, Rank::Jack),
    Card::new(Suit::Spades, Rank::Jack),
    Card::new(Suit::Hearts, Rank::Jack),
    Card::new(Suit::Diamonds, Rank::Jack),
];

const SUIT_RANKS_HIGH_FIRST: [Rank; 7] = [
    Rank::Ace,
    Rank::Ten,
    Rank::King,
    Rank::Queen,
    Rank::Nine,
    Rank::Eight,
    Rank::Seven,
];

/// All trumps from highest to lowest. Empty for Null.
pub fn trump_sequence(game: GameType) -> Vec<Card> {
    match game {
        GameType::Null => Vec::new(),
        GameType::Grand => JACKS_HIGH_FIRST.to_vec(),
        GameType::Suit(s) => JACKS_HIGH_FIRST
            .iter()
            .copied()
            .chain(SUIT_RANKS_HIGH_FIRST.iter().map(|&r| Card::new(s, r)))
            .collect(),
    }
}

/// Matadors for the declarer's cards (the original hand plus the Skat).
/// `None` for Null games.
pub fn matadors(declarer_cards: CardSet, game: GameType) -> Option<Matadors> {
    let seq = trump_sequence(game);
    let first = *seq.first()?;
    let with = declarer_cards.contains(first);
    let count = seq
        .iter()
        .take_while(|&&c| declarer_cards.contains(c) == with)
        .count() as u32;
    Some(Matadors { with, count })
}

/// Outcome of a finished game.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct GameResult {
    pub contract: Contract,
    pub declarer: Position,
    pub declarer_won: bool,
    /// Including the Skat.
    pub declarer_card_points: u32,
    pub defender_card_points: u32,
    pub declarer_tricks: u32,
    pub defender_tricks: u32,
    /// One side has 30 or fewer card points (suit games and Grand only).
    pub schneider: bool,
    /// One side has no tricks (suit games and Grand only).
    pub schwarz: bool,
    pub matadors: Option<Matadors>,
    pub game_value: u32,
    /// Seeger-Fabian: won `value + 50`, lost `-2 * value - 50`.
    pub declarer_score: i32,
    /// Each defender gets 40 when the declarer loses, otherwise 0.
    pub defender_score: i32,
}

impl GameResult {
    pub fn score_for(&self, p: Position) -> i32 {
        if p == self.declarer {
            self.declarer_score
        } else {
            self.defender_score
        }
    }
}

/// Scores a finished game.
///
/// * `declarer_cards`: the declarer's original 10 cards plus the Skat (for matadors).
/// * `declarer_card_points`: card points the declarer took in tricks, plus the Skat.
pub fn evaluate(
    contract: Contract,
    declarer: Position,
    declarer_cards: CardSet,
    declarer_card_points: u32,
    declarer_tricks: u32,
    defender_tricks: u32,
) -> GameResult {
    let defender_card_points = 120 - declarer_card_points;
    let (declarer_won, schneider, schwarz, mats, game_value) = match contract.game_type {
        GameType::Null => (
            declarer_tricks == 0,
            false,
            false,
            None,
            contract.base_value(),
        ),
        game => {
            let m = matadors(declarer_cards, game).expect("trump game has matadors");
            let schneider = declarer_card_points >= 90 || declarer_card_points <= 30;
            let schwarz = declarer_tricks == 0 || defender_tricks == 0;
            let multiplier = m.count + 1 + contract.hand as u32 + schneider as u32 + schwarz as u32;
            (
                declarer_card_points >= 61,
                schneider,
                schwarz,
                Some(m),
                contract.base_value() * multiplier,
            )
        }
    };
    let value = game_value as i32;
    let (declarer_score, defender_score) = if declarer_won {
        (value + 50, 0)
    } else {
        (-2 * value - 50, 40)
    };
    GameResult {
        contract,
        declarer,
        declarer_won,
        declarer_card_points,
        defender_card_points,
        declarer_tricks,
        defender_tricks,
        schneider,
        schwarz,
        matadors: mats,
        game_value,
        declarer_score,
        defender_score,
    }
}
