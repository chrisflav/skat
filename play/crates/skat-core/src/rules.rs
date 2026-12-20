//! Game types, trumps, following suit and trick resolution.

use crate::card::{Card, Suit};
use crate::cards::CardSet;
use std::fmt;

/// The kind of game being played.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum GameType {
    /// Suit game: the four Jacks plus the given suit are trump.
    Suit(Suit),
    /// Only the four Jacks are trump.
    Grand,
    /// No trump. The declarer must not take a single trick.
    Null,
}

/// Rank order of non-Jack cards in suit games and Grand: 7 8 9 Q K 10 A.
/// Indexed by `Rank as usize`. The Jack entry is never used.
const PLAIN_ORDER: [u8; 8] = [0, 1, 2, 5, 0, 3, 4, 6];

impl GameType {
    pub const ALL: [GameType; 6] = [
        GameType::Suit(Suit::Diamonds),
        GameType::Suit(Suit::Hearts),
        GameType::Suit(Suit::Spades),
        GameType::Suit(Suit::Clubs),
        GameType::Grand,
        GameType::Null,
    ];

    #[inline]
    pub const fn is_null(self) -> bool {
        matches!(self, GameType::Null)
    }

    /// All trump cards of this game type.
    #[inline]
    pub const fn trumps(self) -> CardSet {
        match self {
            GameType::Suit(s) => CardSet::JACKS.union(CardSet::of_suit(s)),
            GameType::Grand => CardSet::JACKS,
            GameType::Null => CardSet::EMPTY,
        }
    }

    /// Every card that belongs to the same effective suit as `card`:
    /// all trumps if `card` is trump, otherwise its printed suit minus trumps.
    #[inline]
    pub const fn follow_set(self, card: Card) -> CardSet {
        let trumps = self.trumps();
        if trumps.contains(card) {
            trumps
        } else {
            CardSet::of_suit(card.suit()).difference(trumps)
        }
    }

    /// Legal cards from `hand` when `lead` is the first card of the current trick
    /// (`None` when this player leads).
    #[inline]
    pub const fn legal_moves(self, hand: CardSet, lead: Option<Card>) -> CardSet {
        match lead {
            None => hand,
            Some(lead) => {
                let follow = hand.intersection(self.follow_set(lead));
                if follow.is_empty() {
                    hand
                } else {
                    follow
                }
            }
        }
    }

    /// How strong `card` is in a trick led by `lead`. The highest value wins the trick.
    /// A card that neither follows the led suit nor is trump scores 0.
    #[inline]
    pub const fn strength(self, card: Card, lead: Card) -> u8 {
        match self {
            GameType::Null => {
                if card.suit() as u8 == lead.suit() as u8 {
                    1 + card.rank() as u8
                } else {
                    0
                }
            }
            _ => {
                let trumps = self.trumps();
                if card.is_jack() {
                    40 + card.suit() as u8
                } else if trumps.contains(card) {
                    20 + PLAIN_ORDER[card.rank() as usize]
                } else if !trumps.contains(lead) && card.suit() as u8 == lead.suit() as u8 {
                    1 + PLAIN_ORDER[card.rank() as usize]
                } else {
                    0
                }
            }
        }
    }

    /// Index (0..3, relative to the leader) of the card that wins the trick.
    #[inline]
    pub const fn trick_winner(self, cards: [Card; 3]) -> usize {
        let lead = cards[0];
        let mut best = 0;
        let mut best_strength = self.strength(lead, lead);
        let mut i = 1;
        while i < 3 {
            let s = self.strength(cards[i], lead);
            if s > best_strength {
                best = i;
                best_strength = s;
            }
            i += 1;
        }
        best
    }

    /// The effective suit of `card`: [`EffSuit::Trump`] for trumps, otherwise its printed suit.
    #[inline]
    pub const fn effective_suit(self, card: Card) -> EffSuit {
        if self.trumps().contains(card) {
            EffSuit::Trump
        } else {
            EffSuit::Plain(card.suit())
        }
    }

    /// All cards of an effective suit. `Trump` is empty in Null; a plain suit excludes trumps.
    #[inline]
    pub const fn cards_of(self, suit: EffSuit) -> CardSet {
        match suit {
            EffSuit::Trump => self.trumps(),
            EffSuit::Plain(s) => CardSet::of_suit(s).difference(self.trumps()),
        }
    }

    /// Rank of `card` within its effective suit (higher is stronger).
    /// Only meaningful when comparing cards of the same effective suit.
    #[inline]
    pub const fn rank_in_suit(self, card: Card) -> u8 {
        self.strength(card, card)
    }

    /// Cards of the same effective suit that beat `card`.
    pub fn stronger_in_suit(self, card: Card) -> CardSet {
        let r = self.rank_in_suit(card);
        self.follow_set(card)
            .iter()
            .filter(|&x| self.rank_in_suit(x) > r)
            .collect()
    }

    /// Cards of the same effective suit that `card` beats.
    pub fn weaker_in_suit(self, card: Card) -> CardSet {
        let r = self.rank_in_suit(card);
        self.follow_set(card)
            .iter()
            .filter(|&x| self.rank_in_suit(x) < r)
            .collect()
    }

    /// The strongest card of `cards` within one effective suit (`None` if empty).
    pub fn highest(self, cards: CardSet) -> Option<Card> {
        cards.iter().max_by_key(|&c| self.rank_in_suit(c))
    }

    /// The weakest card of `cards` within one effective suit (`None` if empty).
    pub fn lowest(self, cards: CardSet) -> Option<Card> {
        cards.iter().min_by_key(|&c| self.rank_in_suit(c))
    }

    /// Sort key for showing cards: trumps first, then ♣ ♠ ♥ ♦; strongest first within each.
    pub fn display_key(self, card: Card) -> (u8, u8) {
        let group = match self.effective_suit(card) {
            EffSuit::Trump => 0,
            EffSuit::Plain(s) => 4 - s as u8,
        };
        (group, u8::MAX - self.rank_in_suit(card))
    }

    /// `cards` in display order (see [`display_key`](Self::display_key)).
    pub fn sort_for_display(self, cards: CardSet) -> Vec<Card> {
        let mut v = cards.to_vec();
        v.sort_by_key(|&c| self.display_key(c));
        v
    }

    /// The non-empty effective suits of this game: trump first (unless Null), then
    /// the plain suits ♣ ♠ ♥ ♦ (without the trump suit in suit games).
    pub fn effective_suits(self) -> Vec<EffSuit> {
        let mut v = Vec::with_capacity(5);
        if !self.is_null() {
            v.push(EffSuit::Trump);
        }
        for s in [Suit::Clubs, Suit::Spades, Suit::Hearts, Suit::Diamonds] {
            if self != GameType::Suit(s) {
                v.push(EffSuit::Plain(s));
            }
        }
        v
    }
}

/// A suit as it matters for following: either the trump group (all Jacks plus the
/// trump suit) or one of the plain suits minus any trumps.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum EffSuit {
    Trump,
    Plain(Suit),
}

impl EffSuit {
    /// 0..4 for the plain suits (♦ ♥ ♠ ♣), 4 for trump.
    #[inline]
    pub const fn index(self) -> usize {
        match self {
            EffSuit::Plain(s) => s as usize,
            EffSuit::Trump => 4,
        }
    }

    pub const fn from_index(i: usize) -> EffSuit {
        if i == 4 {
            EffSuit::Trump
        } else {
            EffSuit::Plain(Suit::from_index(i))
        }
    }
}

impl fmt::Display for EffSuit {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            EffSuit::Trump => f.write_str("Trump"),
            EffSuit::Plain(s) => write!(f, "{} {}", s.symbol(), s.name()),
        }
    }
}

impl fmt::Display for GameType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            GameType::Suit(s) => write!(f, "{} {}", s.symbol(), s.name()),
            GameType::Grand => f.write_str("Grand"),
            GameType::Null => f.write_str("Null"),
        }
    }
}

/// The game the declarer plays: game type plus whether it is a Hand game
/// (played without picking up the Skat). Announcements and Ouvert are not supported yet.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct Contract {
    pub game_type: GameType,
    pub hand: bool,
}

impl Contract {
    pub const fn new(game_type: GameType, hand: bool) -> Contract {
        Contract { game_type, hand }
    }

    /// Base value: ♦ 9, ♥ 10, ♠ 11, ♣ 12, Grand 24. Null and Null Hand
    /// have fixed values (23 and 35).
    pub const fn base_value(self) -> u32 {
        match self.game_type {
            GameType::Suit(s) => s.base_value(),
            GameType::Grand => 24,
            GameType::Null => {
                if self.hand {
                    35
                } else {
                    23
                }
            }
        }
    }
}

impl fmt::Display for Contract {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.game_type)?;
        if self.hand {
            f.write_str(" Hand")?;
        }
        Ok(())
    }
}
