//! The card-play phase: [`GameState`] (the referee's full view) and
//! [`Observation`] (what one player is allowed to know).

use crate::card::Card;
use crate::cards::CardSet;
use crate::deal::Deal;
use crate::error::{PlayError, SetupError};
use crate::position::Position;
use crate::rules::Contract;
use crate::scoring::{evaluate, GameResult};

/// A completed trick.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Trick {
    pub leader: Position,
    /// In play order: `cards[0]` was led.
    pub cards: [Card; 3],
    pub winner: Position,
}

impl Trick {
    pub fn points(&self) -> u32 {
        self.cards.iter().map(|c| c.points()).sum()
    }

    /// Who played `cards[i]`.
    pub fn player_of(&self, i: usize) -> Position {
        self.leader.offset(i)
    }
}

/// Full game state during card play. It sees every card, so give agents an
/// [`Observation`], not this.
///
/// The struct is `Copy` and has no heap allocations, so search can clone it cheaply.
///
/// Its fields are private. It can only be created through [`GameState::new`] (which
/// validates the deal and discard) and changed through [`GameState::play`] (which
/// rejects every illegal card), so every reachable state is a legal Skat position.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct GameState {
    contract: Contract,
    declarer: Position,
    hands: [CardSet; 3],
    /// The 2 cards in the Skat during play (the discard, or the original Skat in Hand games).
    skat: CardSet,
    /// The declarer's original hand plus the original Skat (12 cards), used for matadors.
    declarer_cards: CardSet,
    history: [Card; 30],
    num_played: u8,
    leaders: [Position; 10],
    winners: [Position; 10],
    played: CardSet,
    to_move: Position,
    /// Card points from tricks only. The Skat is added when the game is scored.
    declarer_trick_points: u32,
    declarer_tricks: u8,
    defender_tricks: u8,
}

impl GameState {
    /// Starts card play.
    ///
    /// * Hand game (`contract.hand`): `discard` must be `None`, and the original Skat stays.
    /// * Otherwise: the declarer picks up the Skat and `discard` names the 2 cards put back.
    pub fn new(
        deal: &Deal,
        declarer: Position,
        contract: Contract,
        discard: Option<CardSet>,
    ) -> Result<GameState, SetupError> {
        deal.validate()?;
        let d = declarer.index();
        let declarer_cards = deal.hands[d] | deal.skat;
        let mut hands = deal.hands;
        let skat = match (contract.hand, discard) {
            (true, None) => deal.skat,
            (true, Some(_)) => return Err(SetupError::DiscardInHandGame),
            (false, None) => return Err(SetupError::MissingDiscard),
            (false, Some(dis)) => {
                if dis.len() != 2 || !dis.is_subset(declarer_cards) {
                    return Err(SetupError::InvalidDiscard(dis));
                }
                hands[d] = declarer_cards - dis;
                dis
            }
        };
        Ok(GameState {
            contract,
            declarer,
            hands,
            skat,
            declarer_cards,
            history: [Card::from_index(0); 30],
            num_played: 0,
            leaders: [Position::Forehand; 10],
            winners: [Position::Forehand; 10],
            played: CardSet::EMPTY,
            to_move: Position::Forehand,
            declarer_trick_points: 0,
            declarer_tricks: 0,
            defender_tricks: 0,
        })
    }

    pub fn contract(&self) -> Contract {
        self.contract
    }

    pub fn declarer(&self) -> Position {
        self.declarer
    }

    pub fn is_declarer_side(&self, p: Position) -> bool {
        p == self.declarer
    }

    pub fn hand(&self, p: Position) -> CardSet {
        self.hands[p.index()]
    }

    pub fn skat(&self) -> CardSet {
        self.skat
    }

    /// The declarer's original hand plus the original Skat.
    pub fn declarer_cards(&self) -> CardSet {
        self.declarer_cards
    }

    /// All cards played so far.
    pub fn played(&self) -> CardSet {
        self.played
    }

    /// The player to move. Not meaningful once the game is over.
    pub fn to_move(&self) -> Position {
        self.to_move
    }

    /// Number of completed tricks.
    pub fn tricks_completed(&self) -> usize {
        self.num_played as usize / 3
    }

    pub fn declarer_tricks(&self) -> u32 {
        self.declarer_tricks as u32
    }

    pub fn defender_tricks(&self) -> u32 {
        self.defender_tricks as u32
    }

    /// Card points the declarer has taken in tricks so far (not counting the Skat).
    pub fn declarer_trick_points(&self) -> u32 {
        self.declarer_trick_points
    }

    /// Card points the defenders have taken in tricks so far.
    pub fn defender_trick_points(&self) -> u32 {
        self.played.points() - self.current_trick_set().points() - self.declarer_trick_points
    }

    /// Cards in the trick being played, in play order.
    pub fn current_trick(&self) -> &[Card] {
        let n = self.num_played as usize;
        &self.history[n - n % 3..n]
    }

    fn current_trick_set(&self) -> CardSet {
        self.current_trick().iter().copied().collect()
    }

    /// The player who led (or will lead) the current trick.
    pub fn current_leader(&self) -> Position {
        let t = self.tricks_completed();
        if t < 10 {
            self.leaders[t]
        } else {
            self.winners[9]
        }
    }

    /// Completed tricks, in order.
    pub fn tricks(&self) -> impl Iterator<Item = Trick> + '_ {
        (0..self.tricks_completed()).map(move |t| self.trick(t))
    }

    pub fn last_trick(&self) -> Option<Trick> {
        self.tricks_completed()
            .checked_sub(1)
            .map(|t| self.trick(t))
    }

    fn trick(&self, t: usize) -> Trick {
        Trick {
            leader: self.leaders[t],
            cards: [
                self.history[3 * t],
                self.history[3 * t + 1],
                self.history[3 * t + 2],
            ],
            winner: self.winners[t],
        }
    }

    /// Every card played, with the player who played it, in order.
    pub fn plays(&self) -> Vec<(Position, Card)> {
        (0..self.num_played as usize)
            .map(|i| (self.leaders[i / 3].offset(i % 3), self.history[i]))
            .collect()
    }

    /// The game ends after 10 tricks. A Null game also ends as soon as the declarer takes a trick.
    #[inline]
    pub fn is_terminal(&self) -> bool {
        self.num_played == 30 || (self.contract.game_type.is_null() && self.declarer_tricks > 0)
    }

    /// Legal cards for the player to move. Empty once the game is over.
    #[inline]
    pub fn legal_moves(&self) -> CardSet {
        if self.is_terminal() {
            return CardSet::EMPTY;
        }
        let n = self.num_played as usize;
        let lead = if n % 3 == 0 {
            None
        } else {
            Some(self.history[n - n % 3])
        };
        self.contract
            .game_type
            .legal_moves(self.hands[self.to_move.index()], lead)
    }

    /// Plays `card` for the player to move. Returns the trick if this card completed it.
    pub fn play(&mut self, card: Card) -> Result<Option<Trick>, PlayError> {
        if self.is_terminal() {
            return Err(PlayError::GameOver);
        }
        let player = self.to_move;
        if !self.hands[player.index()].contains(card) {
            return Err(PlayError::NotInHand { player, card });
        }
        if !self.legal_moves().contains(card) {
            return Err(PlayError::MustFollowSuit { player, card });
        }
        Ok(self.apply(card))
    }

    /// Applies a card that [`play`](Self::play) has already checked. Private on purpose:
    /// `play` is the only way to change the game, so it can never reach an illegal state.
    #[inline]
    fn apply(&mut self, card: Card) -> Option<Trick> {
        self.hands[self.to_move.index()].remove(card);
        self.played.insert(card);
        self.history[self.num_played as usize] = card;
        self.num_played += 1;

        if self.num_played % 3 != 0 {
            self.to_move = self.to_move.next();
            return None;
        }

        let t = self.num_played as usize / 3 - 1;
        let cards = [
            self.history[3 * t],
            self.history[3 * t + 1],
            self.history[3 * t + 2],
        ];
        let leader = self.leaders[t];
        let winner = leader.offset(self.contract.game_type.trick_winner(cards));
        self.winners[t] = winner;
        if winner == self.declarer {
            self.declarer_trick_points += cards.iter().map(|c| c.points()).sum::<u32>();
            self.declarer_tricks += 1;
        } else {
            self.defender_tricks += 1;
        }
        if t + 1 < 10 {
            self.leaders[t + 1] = winner;
        }
        self.to_move = winner;
        Some(Trick {
            leader,
            cards,
            winner,
        })
    }

    /// The result, once the game is over.
    pub fn result(&self) -> Option<GameResult> {
        if !self.is_terminal() {
            return None;
        }
        Some(evaluate(
            self.contract,
            self.declarer,
            self.declarer_cards,
            self.declarer_trick_points + self.skat.points(),
            self.declarer_tricks as u32,
            self.defender_tricks as u32,
        ))
    }

    /// What `player` is allowed to see: their own hand, the public setup and
    /// the play so far. The declarer also sees the Skat, unless it is a Hand game.
    pub fn observation(&self, player: Position) -> Observation {
        let skat = if player == self.declarer && !self.contract.hand {
            Some(self.skat)
        } else {
            None
        };
        let terminal = self.is_terminal();
        let n = self.num_played as usize;
        let plays = self.plays();
        Observation {
            player,
            declarer: self.declarer,
            contract: self.contract,
            hand: self.hands[player.index()],
            skat,
            current_trick: plays[n - n % 3..].to_vec(),
            plays,
            completed_tricks: self.tricks().collect(),
            to_move: if terminal { None } else { Some(self.to_move) },
            legal_moves: if !terminal && self.to_move == player {
                self.legal_moves()
            } else {
                CardSet::EMPTY
            },
        }
    }
}

/// One player's information state: everything they know, nothing they don't.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Observation {
    pub player: Position,
    pub declarer: Position,
    pub contract: Contract,
    pub hand: CardSet,
    /// Known only to the declarer, and only when they picked up the Skat.
    pub skat: Option<CardSet>,
    /// Every card played so far, with who played it.
    pub plays: Vec<(Position, Card)>,
    pub completed_tricks: Vec<Trick>,
    /// Cards in the trick being played, with who played them.
    pub current_trick: Vec<(Position, Card)>,
    /// `None` once the game is over.
    pub to_move: Option<Position>,
    /// Empty unless it is this player's turn.
    pub legal_moves: CardSet,
}
