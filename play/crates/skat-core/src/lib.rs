//! Skat card-play engine.
//!
//! * [`Card`], [`CardSet`]: cards and 32-bit card sets.
//! * [`GameType`], [`Contract`]: trumps, following suit, trick resolution.
//! * [`Deal`], [`Setup`], [`heuristic_setup`]: dealing and choosing the game (no bidding).
//! * [`GameState`]: the card-play phase. [`Observation`] is one player's view of it.
//! * [`Knowledge`]: what a player can deduce: shown voids, possible cards per player, top cards.
//! * [`Agent`], [`RandomAgent`], [`RuleBot`]: players. [`play_out`] / [`play_roles`] run a game.
//! * [`GameResult`]: matadors, game value and Seeger-Fabian score.
//!
//! ```
//! use skat_core::*;
//!
//! let deal = Deal::from_seed(1);
//! let mut game = heuristic_setup(&deal).start(&deal).unwrap();
//! while !game.is_terminal() {
//!     let card = game.legal_moves().lowest().unwrap();
//!     game.play(card).unwrap();
//! }
//! let result = game.result().unwrap();
//! assert_eq!(result.declarer_card_points + result.defender_card_points, 120);
//! ```

pub mod agent;
pub mod card;
pub mod cards;
pub mod deal;
pub mod error;
pub mod house;
pub mod knowledge;
pub mod position;
pub mod rng;
pub mod rule_bot;
pub mod rules;
pub mod sampler;
pub mod scoring;
pub mod setup;
pub mod solver;
pub mod state;

pub use agent::{play_out, play_roles, Agent, RandomAgent};
pub use card::{Card, ParseCardError, Rank, Suit};
pub use cards::CardSet;
pub use deal::Deal;
pub use error::{PlayError, SetupError};
pub use house::{HouseAgent, PimcConfig, HOUSE_PIMC};
pub use knowledge::Knowledge;
pub use position::Position;
pub use rng::Rng;
pub use rule_bot::{Decision, RuleBot, RuleBotConfig, Step, TreeNode, DECISION_TREE};
pub use rules::{Contract, EffSuit, GameType};
pub use sampler::{sample_worlds, trick_win_share, unbeaten_share, SetupPrior, World};
pub use scoring::{evaluate, matadors, trump_sequence, GameResult, Matadors};
pub use setup::{heuristic_setup, Setup};
pub use state::{GameState, Observation, Trick};
