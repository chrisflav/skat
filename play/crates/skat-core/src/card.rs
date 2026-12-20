//! Suits, ranks and single cards.
//!
//! A card is stored as an index `0..32`: `suit * 8 + rank`, where suits go
//! ♦=0, ♥=1, ♠=2, ♣=3 and ranks go 7, 8, 9, 10, J, Q, K, A (0..8).
//! That index is also the card's bit in a [`CardSet`](crate::CardSet).

use std::fmt;
use std::str::FromStr;

/// The four suits, ordered by Skat rank (Diamonds lowest, Clubs highest).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
#[repr(u8)]
pub enum Suit {
    Diamonds = 0,
    Hearts = 1,
    Spades = 2,
    Clubs = 3,
}

impl Suit {
    pub const ALL: [Suit; 4] = [Suit::Diamonds, Suit::Hearts, Suit::Spades, Suit::Clubs];

    #[inline]
    pub const fn index(self) -> usize {
        self as usize
    }

    #[inline]
    pub const fn from_index(i: usize) -> Suit {
        Self::ALL[i]
    }

    /// Base value of a suit game with this trump suit (♦ 9, ♥ 10, ♠ 11, ♣ 12).
    pub const fn base_value(self) -> u32 {
        9 + self as u32
    }

    pub const fn symbol(self) -> char {
        match self {
            Suit::Diamonds => '♦',
            Suit::Hearts => '♥',
            Suit::Spades => '♠',
            Suit::Clubs => '♣',
        }
    }

    /// ASCII letter used in the text notation (D, H, S, C).
    pub const fn letter(self) -> char {
        match self {
            Suit::Diamonds => 'D',
            Suit::Hearts => 'H',
            Suit::Spades => 'S',
            Suit::Clubs => 'C',
        }
    }

    pub const fn name(self) -> &'static str {
        match self {
            Suit::Diamonds => "Diamonds",
            Suit::Hearts => "Hearts",
            Suit::Spades => "Spades",
            Suit::Clubs => "Clubs",
        }
    }
}

impl fmt::Display for Suit {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.name())
    }
}

/// Card ranks in natural order (this is also the Null-game order).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
#[repr(u8)]
pub enum Rank {
    Seven = 0,
    Eight = 1,
    Nine = 2,
    Ten = 3,
    Jack = 4,
    Queen = 5,
    King = 6,
    Ace = 7,
}

impl Rank {
    pub const ALL: [Rank; 8] = [
        Rank::Seven,
        Rank::Eight,
        Rank::Nine,
        Rank::Ten,
        Rank::Jack,
        Rank::Queen,
        Rank::King,
        Rank::Ace,
    ];

    #[inline]
    pub const fn index(self) -> usize {
        self as usize
    }

    #[inline]
    pub const fn from_index(i: usize) -> Rank {
        Self::ALL[i]
    }

    /// Card points: A=11, 10=10, K=4, Q=3, J=2, others 0.
    pub const fn points(self) -> u32 {
        match self {
            Rank::Ace => 11,
            Rank::Ten => 10,
            Rank::King => 4,
            Rank::Queen => 3,
            Rank::Jack => 2,
            _ => 0,
        }
    }

    pub const fn label(self) -> &'static str {
        match self {
            Rank::Seven => "7",
            Rank::Eight => "8",
            Rank::Nine => "9",
            Rank::Ten => "10",
            Rank::Jack => "J",
            Rank::Queen => "Q",
            Rank::King => "K",
            Rank::Ace => "A",
        }
    }
}

/// A single card, stored as its index `0..32`.
#[derive(Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct Card(u8);

impl Card {
    #[inline]
    pub const fn new(suit: Suit, rank: Rank) -> Card {
        Card(suit as u8 * 8 + rank as u8)
    }

    /// Panics if `index >= 32`.
    #[inline]
    pub const fn from_index(index: u8) -> Card {
        assert!(index < 32, "card index out of range");
        Card(index)
    }

    #[inline]
    pub const fn index(self) -> u8 {
        self.0
    }

    #[inline]
    pub const fn suit(self) -> Suit {
        Suit::from_index((self.0 >> 3) as usize)
    }

    #[inline]
    pub const fn rank(self) -> Rank {
        Rank::from_index((self.0 & 7) as usize)
    }

    #[inline]
    pub const fn points(self) -> u32 {
        self.rank().points()
    }

    #[inline]
    pub const fn is_jack(self) -> bool {
        self.0 & 7 == Rank::Jack as u8
    }

    #[inline]
    pub const fn bit(self) -> u32 {
        1u32 << self.0
    }

    /// ASCII notation, e.g. `CJ`, `S10`, `HA`, `D7`.
    pub fn ascii(self) -> String {
        format!("{}{}", self.suit().letter(), self.rank().label())
    }
}

impl fmt::Display for Card {
    /// Symbol notation, e.g. `♣J`.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}{}", self.suit().symbol(), self.rank().label())
    }
}

impl fmt::Debug for Card {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.ascii())
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ParseCardError(pub String);

impl fmt::Display for ParseCardError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{} (expected cards like CJ, S10, HA, D7)", self.0)
    }
}

impl std::error::Error for ParseCardError {}

impl FromStr for Card {
    type Err = ParseCardError;

    /// Parses `<suit><rank>`, case-insensitive. Suit: C/S/H/D or ♣♠♥♦.
    /// Rank: 7 8 9 10 (or T) J Q K A.
    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let err = || ParseCardError(format!("invalid card {s:?}"));
        let t = s.trim();
        let mut chars = t.chars();
        let suit = match chars.next().ok_or_else(err)?.to_ascii_uppercase() {
            'D' | '♦' => Suit::Diamonds,
            'H' | '♥' => Suit::Hearts,
            'S' | '♠' => Suit::Spades,
            'C' | '♣' => Suit::Clubs,
            _ => return Err(err()),
        };
        let rank = match chars.as_str().to_ascii_uppercase().as_str() {
            "7" => Rank::Seven,
            "8" => Rank::Eight,
            "9" => Rank::Nine,
            "10" | "T" => Rank::Ten,
            "J" => Rank::Jack,
            "Q" => Rank::Queen,
            "K" => Rank::King,
            "A" => Rank::Ace,
            _ => return Err(err()),
        };
        Ok(Card::new(suit, rank))
    }
}
