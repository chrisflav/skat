//! What one player can work out from what they have seen.
//!
//! * **Shown voids**: a player who did not follow the led (effective) suit has none
//!   of it left. This is public: every player knows it.
//! * **Possible cards**: for every other player, and for the Skat, the set of
//!   unplayed cards they could still hold. It combines my hand, the known Skat,
//!   shown voids and hand sizes. (If a holder's possible cards are exactly as many
//!   as its cards left, it holds exactly those, so they can be ruled out elsewhere.)
//! * **Top cards**: cards that no other player can beat within their effective suit.
//!
//! Every deduction is sound: it only uses this player's information state, and
//! the tests check it against the true hands.

use crate::card::Card;
use crate::cards::CardSet;
use crate::position::Position;
use crate::rules::{EffSuit, GameType};
use crate::state::{GameState, Observation};
use std::fmt;

/// Slots 0..3 are players (by [`Position::index`]), slot 3 is the Skat.
const SKAT: usize = 3;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Knowledge {
    game_type: GameType,
    me: Position,
    declarer: Position,
    played: CardSet,
    played_by: [CardSet; 3],
    /// Bit `EffSuit::index` is set when the player failed to follow that suit.
    shown_void: [u8; 3],
    /// Cards each slot could hold (players, then the Skat).
    possible: [CardSet; 4],
    /// Number of cards each slot holds right now.
    sizes: [u32; 4],
    declarer_points: u32,
    defender_points: u32,
    current_trick: Vec<(Position, Card)>,
}

impl Knowledge {
    /// Builds the knowledge of player `me`.
    ///
    /// * `hand`: my current cards.
    /// * `known_skat`: the Skat, if I know it (declarer who picked it up).
    /// * `plays`: every card played so far in order, with who played it.
    ///
    /// Crate-private: build it from a [`GameState`] or [`Observation`], so the
    /// history is always one the engine accepted.
    pub(crate) fn new(
        game_type: GameType,
        me: Position,
        declarer: Position,
        hand: CardSet,
        known_skat: Option<CardSet>,
        plays: &[(Position, Card)],
    ) -> Knowledge {
        let mut played = CardSet::EMPTY;
        let mut played_by = [CardSet::EMPTY; 3];
        let mut shown_void = [0u8; 3];
        let mut declarer_points = 0;
        let mut defender_points = 0;

        for trick in plays.chunks(3) {
            let (_, lead) = trick[0];
            let lead_suit = game_type.effective_suit(lead);
            for &(p, card) in trick {
                played.insert(card);
                played_by[p.index()].insert(card);
                if game_type.effective_suit(card) != lead_suit {
                    shown_void[p.index()] |= 1 << lead_suit.index();
                }
            }
            if let [(leader, a), (_, b), (_, c)] = *trick {
                let winner = leader.offset(game_type.trick_winner([a, b, c]));
                let pts = a.points() + b.points() + c.points();
                if winner == declarer {
                    declarer_points += pts;
                } else {
                    defender_points += pts;
                }
            }
        }
        let current_trick = match plays.len() % 3 {
            0 => Vec::new(),
            n => plays[plays.len() - n..].to_vec(),
        };

        let unplayed = CardSet::ALL - played;
        let mut possible = [unplayed; 4];
        let mut sizes = [0u32; 4];
        for p in Position::ALL {
            let i = p.index();
            sizes[i] = 10 - played_by[i].len();
            if p == me {
                possible[i] = hand;
            } else {
                possible[i] = unplayed - hand;
                for suit in game_type.effective_suits() {
                    if shown_void[i] & (1 << suit.index()) != 0 {
                        possible[i] -= game_type.cards_of(suit);
                    }
                }
            }
        }
        sizes[SKAT] = 2;
        possible[SKAT] = known_skat.unwrap_or(unplayed - hand);
        if let Some(skat) = known_skat {
            for (i, set) in possible.iter_mut().enumerate().take(3) {
                if i != me.index() {
                    *set -= skat;
                }
            }
        }
        propagate(&mut possible, &sizes);

        Knowledge {
            game_type,
            me,
            declarer,
            played,
            played_by,
            shown_void,
            possible,
            sizes,
            declarer_points,
            defender_points,
            current_trick,
        }
    }

    pub fn from_observation(obs: &Observation) -> Knowledge {
        Knowledge::new(
            obs.contract.game_type,
            obs.player,
            obs.declarer,
            obs.hand,
            obs.skat,
            &obs.plays,
        )
    }

    pub fn game_type(&self) -> GameType {
        self.game_type
    }

    pub fn me(&self) -> Position {
        self.me
    }

    pub fn declarer(&self) -> Position {
        self.declarer
    }

    pub fn is_declarer(&self) -> bool {
        self.me == self.declarer
    }

    /// My fellow defender, or `None` if I am the declarer.
    pub fn partner(&self) -> Option<Position> {
        if self.is_declarer() {
            None
        } else {
            Position::ALL
                .into_iter()
                .find(|&p| p != self.me && p != self.declarer)
        }
    }

    /// The two other players.
    pub fn others(&self) -> [Position; 2] {
        [self.me.offset(1), self.me.offset(2)]
    }

    pub fn hand(&self) -> CardSet {
        self.possible[self.me.index()]
    }

    /// All cards played so far.
    pub fn played(&self) -> CardSet {
        self.played
    }

    pub fn played_by(&self, p: Position) -> CardSet {
        self.played_by[p.index()]
    }

    /// Cards `p` holds right now.
    pub fn cards_left(&self, p: Position) -> u32 {
        self.sizes[p.index()]
    }

    /// Unplayed cards whose location I don't know: the other hands plus an unknown Skat.
    pub fn unseen(&self) -> CardSet {
        let mut s = CardSet::ALL - self.played - self.hand();
        if self.skat_known() {
            s -= self.possible[SKAT];
        }
        s
    }

    /// Unseen cards of an effective suit.
    pub fn unseen_in(&self, suit: EffSuit) -> CardSet {
        self.unseen() & self.game_type.cards_of(suit)
    }

    /// Whether I know both Skat cards (always true for a declarer who picked it up;
    /// sometimes deducible late in the game).
    pub fn skat_known(&self) -> bool {
        self.possible[SKAT].len() == 2
    }

    /// Cards that could be in the Skat.
    pub fn possible_skat(&self) -> CardSet {
        self.possible[SKAT]
    }

    /// Cards `p` could hold right now. For me, that is my hand.
    pub fn possible(&self, p: Position) -> CardSet {
        self.possible[p.index()]
    }

    /// Cards `p` certainly holds. For me, that is my hand.
    pub fn known_cards(&self, p: Position) -> CardSet {
        let i = p.index();
        let elsewhere = (0..4)
            .filter(|&j| j != i)
            .fold(CardSet::EMPTY, |acc, j| acc | self.possible[j]);
        self.possible[i] - elsewhere
    }

    /// Public knowledge: `p` failed to follow `suit` earlier in the game.
    pub fn shown_void(&self, p: Position, suit: EffSuit) -> bool {
        self.shown_void[p.index()] & (1 << suit.index()) != 0
    }

    /// I can be sure `p` holds no card of `suit` (shown void, or all such cards are accounted for).
    pub fn is_void(&self, p: Position, suit: EffSuit) -> bool {
        (self.possible(p) & self.game_type.cards_of(suit)).is_empty()
    }

    /// Cards of `suit` that are still in play: not played, and not in the Skat as far as I know.
    pub fn remaining(&self, suit: EffSuit) -> CardSet {
        let mut s = self.game_type.cards_of(suit) - self.played;
        if self.skat_known() {
            s -= self.possible[SKAT];
        }
        s
    }

    /// The strongest card of `suit` that hasn't been played (it may be in the Skat if
    /// I don't know the Skat).
    pub fn highest_remaining(&self, suit: EffSuit) -> Option<Card> {
        self.game_type.highest(self.remaining(suit))
    }

    /// `card` cannot be beaten within its effective suit by any other player:
    /// every stronger card is played, in my hand, or in the Skat as far as I can tell.
    /// (A top card can still be trumped by a player who is void in its suit.)
    pub fn is_top(&self, card: Card) -> bool {
        let [a, b] = self.others();
        let stronger = self.game_type.stronger_in_suit(card);
        (stronger & (self.possible(a) | self.possible(b))).is_empty()
    }

    /// My cards that are top cards.
    pub fn top_cards(&self) -> CardSet {
        self.hand().iter().filter(|&c| self.is_top(c)).collect()
    }

    /// Card points taken in completed tricks (not counting the Skat).
    pub fn declarer_points(&self) -> u32 {
        self.declarer_points
    }

    pub fn defender_points(&self) -> u32 {
        self.defender_points
    }

    /// Cards in the current trick, with who played them.
    pub fn current_trick(&self) -> &[(Position, Card)] {
        &self.current_trick
    }

    /// The effective suit led in the current trick.
    pub fn lead_suit(&self) -> Option<EffSuit> {
        self.current_trick
            .first()
            .map(|&(_, c)| self.game_type.effective_suit(c))
    }

    /// Who is currently winning the trick, and with which card.
    pub fn current_winner(&self) -> Option<(Position, Card)> {
        let &(_, lead) = self.current_trick.first()?;
        self.current_trick
            .iter()
            .copied()
            .max_by_key(|&(_, c)| self.game_type.strength(c, lead))
    }

    /// Points in the current trick so far.
    pub fn current_trick_points(&self) -> u32 {
        self.current_trick.iter().map(|&(_, c)| c.points()).sum()
    }
}

/// Narrows the possible cards of each slot using slot sizes, until nothing changes:
/// * a slot with exactly as many possible cards as its size holds exactly those;
/// * a slot whose cards can't be anywhere else holds them for sure, and if that fills it,
///   nothing else can be in it.
fn propagate(possible: &mut [CardSet; 4], sizes: &[u32; 4]) {
    loop {
        let before = *possible;
        for i in 0..4 {
            let elsewhere = (0..4)
                .filter(|&j| j != i)
                .fold(CardSet::EMPTY, |acc, j| acc | possible[j]);
            let forced = possible[i] - elsewhere;
            if forced.len() == sizes[i] {
                possible[i] = forced;
            }
            if possible[i].len() == sizes[i] {
                let fixed = possible[i];
                for (j, set) in possible.iter_mut().enumerate() {
                    if j != i {
                        *set -= fixed;
                    }
                }
            }
        }
        if *possible == before {
            break;
        }
    }
}

impl GameState {
    /// What `player` can work out at this point.
    pub fn knowledge(&self, player: Position) -> Knowledge {
        Knowledge::from_observation(&self.observation(player))
    }
}

impl Observation {
    pub fn knowledge(&self) -> Knowledge {
        Knowledge::from_observation(self)
    }
}

impl fmt::Display for Knowledge {
    /// A readable summary, e.g. for debugging bots in the terminal.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let role = |p: Position| {
            if p == self.declarer {
                "declarer"
            } else {
                "defender"
            }
        };
        writeln!(
            f,
            "{} ({}), game: {}",
            self.me,
            role(self.me),
            self.game_type
        )?;
        writeln!(f, "  hand:     {}", self.hand())?;
        writeln!(f, "  top:      {}", self.top_cards())?;
        writeln!(f, "  unseen:   {}", self.unseen())?;
        for p in self.others() {
            let voids: Vec<String> = self
                .game_type
                .effective_suits()
                .into_iter()
                .filter(|&s| self.is_void(p, s))
                .map(|s| s.to_string())
                .collect();
            writeln!(
                f,
                "  {} ({}): {} cards, void in [{}], known: {}",
                p,
                role(p),
                self.cards_left(p),
                voids.join(", "),
                self.known_cards(p)
            )?;
        }
        writeln!(
            f,
            "  points:   declarer {} / defenders {} (completed tricks)",
            self.declarer_points, self.defender_points
        )
    }
}
