//! [`CardSet`]: a set of cards stored as a 32-bit bitboard.

use crate::card::{Card, ParseCardError, Rank, Suit};
use std::fmt;
use std::ops::{BitAnd, BitAndAssign, BitOr, BitOrAssign, Not, Sub, SubAssign};
use std::str::FromStr;

/// A set of cards. Bit `i` is set when the card with index `i` is in the set.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Default)]
pub struct CardSet(u32);

impl CardSet {
    pub const EMPTY: CardSet = CardSet(0);
    pub const ALL: CardSet = CardSet(u32::MAX);
    pub const JACKS: CardSet = CardSet::of_rank(Rank::Jack);

    #[inline]
    pub const fn from_bits(bits: u32) -> CardSet {
        CardSet(bits)
    }

    #[inline]
    pub const fn bits(self) -> u32 {
        self.0
    }

    /// All 8 cards printed with `suit` (including its Jack).
    #[inline]
    pub const fn of_suit(suit: Suit) -> CardSet {
        CardSet(0xFF << (suit as u32 * 8))
    }

    /// All 4 cards of `rank`.
    #[inline]
    pub const fn of_rank(rank: Rank) -> CardSet {
        CardSet(0x0101_0101 << rank as u32)
    }

    #[inline]
    pub const fn single(card: Card) -> CardSet {
        CardSet(card.bit())
    }

    #[inline]
    pub const fn contains(self, card: Card) -> bool {
        self.0 & card.bit() != 0
    }

    #[inline]
    pub const fn len(self) -> u32 {
        self.0.count_ones()
    }

    #[inline]
    pub const fn is_empty(self) -> bool {
        self.0 == 0
    }

    #[inline]
    pub fn insert(&mut self, card: Card) {
        self.0 |= card.bit();
    }

    #[inline]
    pub fn remove(&mut self, card: Card) {
        self.0 &= !card.bit();
    }

    #[inline]
    pub const fn with(self, card: Card) -> CardSet {
        CardSet(self.0 | card.bit())
    }

    #[inline]
    pub const fn without(self, card: Card) -> CardSet {
        CardSet(self.0 & !card.bit())
    }

    #[inline]
    pub const fn union(self, other: CardSet) -> CardSet {
        CardSet(self.0 | other.0)
    }

    #[inline]
    pub const fn intersection(self, other: CardSet) -> CardSet {
        CardSet(self.0 & other.0)
    }

    #[inline]
    pub const fn difference(self, other: CardSet) -> CardSet {
        CardSet(self.0 & !other.0)
    }

    #[inline]
    pub const fn is_subset(self, other: CardSet) -> bool {
        self.0 & !other.0 == 0
    }

    #[inline]
    pub const fn is_disjoint(self, other: CardSet) -> bool {
        self.0 & other.0 == 0
    }

    /// The card with the lowest index, if any.
    #[inline]
    pub const fn lowest(self) -> Option<Card> {
        if self.0 == 0 {
            None
        } else {
            Some(Card::from_index(self.0.trailing_zeros() as u8))
        }
    }

    /// The `n`-th card in index order (0-based), if any.
    pub fn nth(self, n: u32) -> Option<Card> {
        self.iter().nth(n as usize)
    }

    /// Sum of card points in the set.
    #[inline]
    pub const fn points(self) -> u32 {
        let b = self.0;
        11 * (b & Self::of_rank(Rank::Ace).0).count_ones()
            + 10 * (b & Self::of_rank(Rank::Ten).0).count_ones()
            + 4 * (b & Self::of_rank(Rank::King).0).count_ones()
            + 3 * (b & Self::of_rank(Rank::Queen).0).count_ones()
            + 2 * (b & Self::of_rank(Rank::Jack).0).count_ones()
    }

    /// Iterates cards in ascending index order.
    #[inline]
    pub fn iter(self) -> Iter {
        Iter(self.0)
    }

    pub fn to_vec(self) -> Vec<Card> {
        self.iter().collect()
    }
}

/// Iterator over the cards of a [`CardSet`], in ascending index order.
#[derive(Clone)]
pub struct Iter(u32);

impl Iterator for Iter {
    type Item = Card;

    #[inline]
    fn next(&mut self) -> Option<Card> {
        if self.0 == 0 {
            return None;
        }
        let idx = self.0.trailing_zeros() as u8;
        self.0 &= self.0 - 1;
        Some(Card::from_index(idx))
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        let n = self.0.count_ones() as usize;
        (n, Some(n))
    }
}

impl ExactSizeIterator for Iter {}

impl IntoIterator for CardSet {
    type Item = Card;
    type IntoIter = Iter;
    fn into_iter(self) -> Iter {
        self.iter()
    }
}

impl FromIterator<Card> for CardSet {
    fn from_iter<I: IntoIterator<Item = Card>>(iter: I) -> Self {
        let mut s = CardSet::EMPTY;
        for c in iter {
            s.insert(c);
        }
        s
    }
}

impl Extend<Card> for CardSet {
    fn extend<I: IntoIterator<Item = Card>>(&mut self, iter: I) {
        for c in iter {
            self.insert(c);
        }
    }
}

impl BitOr for CardSet {
    type Output = CardSet;
    #[inline]
    fn bitor(self, rhs: CardSet) -> CardSet {
        self.union(rhs)
    }
}

impl BitAnd for CardSet {
    type Output = CardSet;
    #[inline]
    fn bitand(self, rhs: CardSet) -> CardSet {
        self.intersection(rhs)
    }
}

impl Sub for CardSet {
    type Output = CardSet;
    #[inline]
    fn sub(self, rhs: CardSet) -> CardSet {
        self.difference(rhs)
    }
}

impl Not for CardSet {
    type Output = CardSet;
    #[inline]
    fn not(self) -> CardSet {
        CardSet(!self.0)
    }
}

impl BitOrAssign for CardSet {
    #[inline]
    fn bitor_assign(&mut self, rhs: CardSet) {
        self.0 |= rhs.0;
    }
}

impl BitAndAssign for CardSet {
    #[inline]
    fn bitand_assign(&mut self, rhs: CardSet) {
        self.0 &= rhs.0;
    }
}

impl SubAssign for CardSet {
    #[inline]
    fn sub_assign(&mut self, rhs: CardSet) {
        self.0 &= !rhs.0;
    }
}

impl From<Card> for CardSet {
    fn from(card: Card) -> Self {
        CardSet::single(card)
    }
}

impl fmt::Display for CardSet {
    /// Symbol notation, highest suit and rank first, e.g. `♣A ♣J ♠10`. Empty: `–`.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.is_empty() {
            return f.write_str("–");
        }
        let mut cards = self.to_vec();
        cards.reverse();
        let parts: Vec<String> = cards.iter().map(|c| c.to_string()).collect();
        f.write_str(&parts.join(" "))
    }
}

impl fmt::Debug for CardSet {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut cards = self.to_vec();
        cards.reverse();
        let parts: Vec<String> = cards.iter().map(|c| c.ascii()).collect();
        write!(f, "[{}]", parts.join(" "))
    }
}

impl FromStr for CardSet {
    type Err = ParseCardError;

    /// Parses cards separated by whitespace and/or commas, e.g. `"CJ S10, HA"`.
    /// Duplicate cards are an error.
    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let mut set = CardSet::EMPTY;
        for tok in s.split(|ch: char| ch.is_whitespace() || ch == ',') {
            if tok.is_empty() {
                continue;
            }
            let card: Card = tok.parse()?;
            if set.contains(card) {
                return Err(ParseCardError(format!("duplicate card {tok:?}")));
            }
            set.insert(card);
        }
        Ok(set)
    }
}
