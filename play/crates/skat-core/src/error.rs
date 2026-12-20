//! Error types.

use crate::card::Card;
use crate::cards::CardSet;
use crate::position::Position;
use std::fmt;

/// The game could not be set up.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SetupError {
    InvalidDeal(String),
    /// A Hand game is played without picking up the Skat, so there is nothing to discard.
    DiscardInHandGame,
    /// A non-Hand game needs the 2 discarded cards.
    MissingDiscard,
    /// The discard must be exactly 2 cards from the declarer's hand plus the Skat.
    InvalidDiscard(CardSet),
}

impl fmt::Display for SetupError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            SetupError::InvalidDeal(msg) => write!(f, "invalid deal: {msg}"),
            SetupError::DiscardInHandGame => f.write_str("a Hand game has no discard"),
            SetupError::MissingDiscard => f.write_str("a non-Hand game needs 2 discarded cards"),
            SetupError::InvalidDiscard(d) => write!(
                f,
                "invalid discard {d}: must be 2 cards from the declarer's hand and the Skat"
            ),
        }
    }
}

impl std::error::Error for SetupError {}

/// A card could not be played.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PlayError {
    GameOver,
    /// The player to move does not hold this card.
    NotInHand {
        player: Position,
        card: Card,
    },
    /// The player holds the card but must follow the led suit.
    MustFollowSuit {
        player: Position,
        card: Card,
    },
}

impl fmt::Display for PlayError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            PlayError::GameOver => f.write_str("the game is over"),
            PlayError::NotInHand { player, card } => write!(f, "{player} does not hold {card}"),
            PlayError::MustFollowSuit { player, card } => {
                write!(f, "{player} cannot play {card}: must follow suit")
            }
        }
    }
}

impl std::error::Error for PlayError {}
