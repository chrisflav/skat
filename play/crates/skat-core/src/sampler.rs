//! Sampling "worlds": complete card distributions that fit one player's information state.
//!
//! A world gives every player's current hand and the Skat (the cards the declarer put
//! away). Every world respects what the player knows ([`Knowledge`]: their hand, the
//! played cards, shown and deduced voids, a known Skat).
//!
//! With [`SetupPrior::Heuristic`] the world must also explain the *setup*: on the
//! reconstructed deal, the setup heuristic must choose the same declarer, the same game
//! and (as far as the player can tell) the same discard. This is exact Bayesian
//! conditioning on the fact that the setup came from the heuristic. The defenders then
//! "expect" the declarer to hold many trumps, because only such deals lead to this setup.
//! It does not use how the cards were played beyond legality (no model of the other
//! players' strategies).
//!
//! # How a world is drawn
//! The player can't see two "holders": as declarer, the two defenders; as defender, the
//! partner and the declarer's cards together with the Skat. Unseen cards that only one
//! holder can take go there; the rest are split uniformly at random. A defender's world
//! then needs the discard: with the heuristic prior, the heuristic's discard of the
//! declarer's 12 cards; otherwise a uniform choice among the possible pairs. Worlds that
//! contradict a known void or the setup are rejected. Finally the declarer choice: which
//! 2 of the declarer's 12 cards were in the original Skat is unknown, so the world is
//! accepted with probability (pairs for which the heuristic picks this declarer) / 66.
//!
//! Hand games (Skat not picked up) are not supported.

use crate::card::Card;
use crate::cards::CardSet;
use crate::knowledge::Knowledge;
use crate::position::Position;
use crate::rng::Rng;
use crate::rules::GameType;
use crate::setup::{declarer_strength, heuristic_contract, heuristic_declarer};
use crate::state::Observation;

/// Where the setup (declarer, game, discard) came from.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SetupPrior {
    /// Unknown: every deal that fits the play is equally likely.
    Uniform,
    /// The deterministic setup heuristic ([`crate::heuristic_setup`]) chose it.
    Heuristic,
}

/// One possible distribution of the cards: current hands and the Skat.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct World {
    pub hands: [CardSet; 3],
    pub skat: CardSet,
}

/// Up to `n` worlds for `obs`, trying at most `max_tries` draws (rejected draws count).
/// Deterministic for a given `rng` state.
pub fn sample_worlds(
    obs: &Observation,
    n: usize,
    prior: SetupPrior,
    rng: &mut Rng,
    max_tries: usize,
) -> Vec<World> {
    assert!(
        !obs.contract.hand,
        "Hand games are not supported by the sampler"
    );
    let s = Setting::new(obs);
    let mut out = Vec::with_capacity(n);
    for _ in 0..max_tries {
        if out.len() == n {
            break;
        }
        if let Some(w) = s.draw(prior, rng) {
            out.push(w);
        }
    }
    out
}

struct Setting {
    k: Knowledge,
    gt: GameType,
    me: Position,
    decl: Position,
    my_hand: CardSet,
    known_skat: Option<CardSet>,
    /// The two hidden holders: (position, cards it can take, number of cards).
    /// For a defender, holder 1 is the declarer together with the Skat.
    holders: [(Position, CardSet, u32); 2],
    /// Cards whose holder I can't see (includes a Skat I don't know).
    hidden: CardSet,
}

impl Setting {
    fn new(obs: &Observation) -> Setting {
        let k = obs.knowledge();
        let me = obs.player;
        let decl = obs.declarer;
        let hidden = CardSet::ALL - k.played() - obs.hand - obs.skat.unwrap_or_default();
        let holders = if me == decl {
            let [a, b] = k.others();
            [
                (a, k.possible(a), k.cards_left(a)),
                (b, k.possible(b), k.cards_left(b)),
            ]
        } else {
            let partner = k.partner().unwrap();
            [
                (partner, k.possible(partner), k.cards_left(partner)),
                (
                    decl,
                    k.possible(decl) | k.possible_skat(),
                    k.cards_left(decl) + 2,
                ),
            ]
        };
        Setting {
            gt: obs.contract.game_type,
            me,
            decl,
            my_hand: obs.hand,
            known_skat: obs.skat,
            holders,
            hidden,
            k,
        }
    }

    /// Splits the hidden cards between the two holders (uniform among valid splits).
    fn split(&self, rng: &mut Rng) -> Option<(CardSet, CardSet)> {
        let [(_, can0, n0), (_, can1, _)] = self.holders;
        let only0 = self.hidden - can1;
        let only1 = self.hidden - can0;
        if !(only0 & only1).is_empty() {
            return None;
        }
        let mut free = (self.hidden - only0 - only1).to_vec();
        let need0 = n0.checked_sub(only0.len())? as usize;
        if need0 > free.len() {
            return None;
        }
        rng.shuffle(&mut free);
        let to0: CardSet = free[..need0].iter().copied().collect();
        let set0 = only0 | to0;
        Some((set0, self.hidden - set0))
    }

    fn draw(&self, prior: SetupPrior, rng: &mut Rng) -> Option<World> {
        let (set0, set1) = self.split(rng)?;
        let mut hands = [CardSet::EMPTY; 3];
        hands[self.me.index()] = self.my_hand;
        let skat = if self.me == self.decl {
            hands[self.holders[0].0.index()] = set0;
            hands[self.holders[1].0.index()] = set1;
            self.known_skat.unwrap()
        } else {
            // set1 = declarer's current hand + Skat: find the discard.
            hands[self.holders[0].0.index()] = set0;
            let decl_can = self.k.possible(self.decl);
            let discard = match prior {
                SetupPrior::Heuristic => {
                    let twelve = set1 | self.k.played_by(self.decl);
                    let (game, discard) = heuristic_contract(twelve);
                    if game != self.gt || !discard.is_subset(set1) {
                        return None;
                    }
                    discard
                }
                SetupPrior::Uniform => {
                    // Uniform among the pairs that leave the declarer a possible hand.
                    let pairs: Vec<CardSet> = pairs(set1)
                        .filter(|&d| {
                            (set1 - d).is_subset(decl_can) && d.is_subset(self.k.possible_skat())
                        })
                        .collect();
                    if pairs.is_empty() {
                        return None;
                    }
                    pairs[rng.below(pairs.len() as u64) as usize]
                }
            };
            if !(set1 - discard).is_subset(decl_can) || !discard.is_subset(self.k.possible_skat()) {
                return None;
            }
            hands[self.decl.index()] = set1 - discard;
            discard
        };
        let world = World { hands, skat };
        if prior == SetupPrior::Heuristic && !self.accept_declarer(&world, rng) {
            return None;
        }
        Some(world)
    }

    /// Accepts with probability: share of original-Skat pairs for which the heuristic
    /// would pick this declarer.
    fn accept_declarer(&self, w: &World, rng: &mut Rng) -> bool {
        let original = |p: Position| w.hands[p.index()] | self.k.played_by(p);
        let mut strengths = [0i32; 3];
        for p in Position::ALL {
            if p != self.decl {
                strengths[p.index()] = declarer_strength(original(p));
            }
        }
        let twelve = original(self.decl) | w.skat;
        let mut hits = 0u64;
        let mut total = 0u64;
        for pair in pairs(twelve) {
            strengths[self.decl.index()] = declarer_strength(twelve - pair);
            hits += (heuristic_declarer(strengths) == self.decl) as u64;
            total += 1;
        }
        rng.below(total) < hits
    }
}

/// All 2-card subsets of `set`.
fn pairs(set: CardSet) -> impl Iterator<Item = CardSet> {
    let v: Vec<Card> = set.to_vec();
    let n = v.len();
    (0..n).flat_map(move |i| {
        let v = v.clone();
        (i + 1..n).map(move |j| CardSet::single(v[i]).with(v[j]))
    })
}

/// Share of `worlds` in which no opponent still to play in the current trick can beat
/// `card`, if `obs.player` plays it now (or `card` already lies in the trick).
/// Opponents play any legal reply; the partner is not counted as a threat.
pub fn unbeaten_share(obs: &Observation, worlds: &[World], card: Card) -> f64 {
    if worlds.is_empty() {
        return 0.0;
    }
    let gt = obs.contract.game_type;
    let me = obs.player;
    let lead = obs.current_trick.first().map_or(card, |&(_, c)| c);
    let still_to_play = 2 - obs.current_trick.len().min(2);
    let opponents: Vec<Position> = (1..=still_to_play)
        .map(|i| me.offset(i))
        .filter(|&q| (q == obs.declarer) != (me == obs.declarer))
        .collect();
    let mine = gt.strength(card, lead);
    let ok = worlds
        .iter()
        .filter(|w| {
            opponents.iter().all(|q| {
                gt.legal_moves(w.hands[q.index()], Some(lead))
                    .iter()
                    .all(|r| gt.strength(r, lead) <= mine)
            })
        })
        .count();
    ok as f64 / worlds.len() as f64
}

/// Chance that `card`, played now by `obs.player`, takes the trick: 0 if it does not beat
/// the cards already in the trick, else [`unbeaten_share`].
pub fn trick_win_share(obs: &Observation, worlds: &[World], card: Card) -> f64 {
    let gt = obs.contract.game_type;
    if let Some(&(_, lead)) = obs.current_trick.first() {
        let best = obs
            .current_trick
            .iter()
            .map(|&(_, c)| gt.strength(c, lead))
            .max()
            .unwrap();
        if gt.strength(card, lead) <= best {
            return 0.0;
        }
    }
    unbeaten_share(obs, worlds, card)
}
