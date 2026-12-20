//! Players: the [`Agent`] trait, a random baseline, and a helper to play a game out.

use crate::card::Card;
use crate::error::PlayError;
use crate::position::Position;
use crate::rng::Rng;
use crate::state::{GameState, Observation};

/// A card-playing bot. It only ever sees an [`Observation`]: its own information state.
pub trait Agent {
    fn name(&self) -> String;

    /// Picks a card from `obs.legal_moves` (it is only called when it's this player's turn).
    fn choose(&mut self, obs: &Observation) -> Card;
}

/// Plays a uniformly random legal card. Seeded, so games are reproducible.
#[derive(Clone, Debug)]
pub struct RandomAgent {
    rng: Rng,
}

impl RandomAgent {
    pub fn new(seed: u64) -> RandomAgent {
        RandomAgent {
            rng: Rng::new(seed),
        }
    }
}

impl Agent for RandomAgent {
    fn name(&self) -> String {
        "random".into()
    }

    fn choose(&mut self, obs: &Observation) -> Card {
        self.rng
            .choose(obs.legal_moves)
            .expect("asked to move without legal cards")
    }
}

/// Plays `game` to the end. `choose(player, observation)` picks each card.
/// Returns an error if a card is illegal: the engine never accepts one.
pub fn play_out<F>(mut game: GameState, mut choose: F) -> Result<GameState, (Position, PlayError)>
where
    F: FnMut(Position, &Observation) -> Card,
{
    while !game.is_terminal() {
        let p = game.to_move();
        let obs = game.observation(p);
        let card = choose(p, &obs);
        game.play(card).map_err(|e| (p, e))?;
    }
    Ok(game)
}

/// Plays `game` with one agent for the declarer and one for both defenders.
pub fn play_roles(
    game: GameState,
    declarer: &mut dyn Agent,
    defenders: &mut dyn Agent,
) -> Result<GameState, (Position, PlayError)> {
    let d = game.declarer();
    play_out(game, |p, obs| {
        if p == d {
            declarer.choose(obs)
        } else {
            defenders.choose(obs)
        }
    })
}
