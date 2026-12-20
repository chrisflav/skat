//! Dealing cards.

use crate::card::Card;
use crate::cards::CardSet;
use crate::error::SetupError;
use crate::position::Position;
use crate::rng::Rng;

/// The cards as dealt: 10 per player and 2 in the Skat.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct Deal {
    /// Indexed by [`Position::index`].
    pub hands: [CardSet; 3],
    pub skat: CardSet,
}

impl Deal {
    /// A uniformly random deal.
    pub fn random(rng: &mut Rng) -> Deal {
        let mut deck: Vec<Card> = CardSet::ALL.to_vec();
        rng.shuffle(&mut deck);
        let set = |r: std::ops::Range<usize>| deck[r].iter().copied().collect::<CardSet>();
        Deal {
            hands: [set(0..10), set(10..20), set(20..30)],
            skat: set(30..32),
        }
    }

    /// The deal for a given seed (same seed → same deal, on every platform).
    pub fn from_seed(seed: u64) -> Deal {
        Deal::random(&mut Rng::new(seed))
    }

    pub fn hand(&self, p: Position) -> CardSet {
        self.hands[p.index()]
    }

    /// Checks 10/10/10/2 cards, no card twice, all 32 cards present.
    pub fn validate(&self) -> Result<(), SetupError> {
        for p in Position::ALL {
            let n = self.hands[p.index()].len();
            if n != 10 {
                return Err(SetupError::InvalidDeal(format!(
                    "{p} has {n} cards, expected 10"
                )));
            }
        }
        if self.skat.len() != 2 {
            return Err(SetupError::InvalidDeal(format!(
                "Skat has {} cards, expected 2",
                self.skat.len()
            )));
        }
        let union = self.hands[0] | self.hands[1] | self.hands[2] | self.skat;
        if union != CardSet::ALL {
            return Err(SetupError::InvalidDeal(
                "cards are duplicated or missing".into(),
            ));
        }
        Ok(())
    }
}
