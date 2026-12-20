//! The house agent of the engine leaderboard: Perfect Information Monte Carlo card play
//! with 8 sampled worlds per decision, each solved with the open-hand [`solver`](crate::solver).
//!
//! **Port.** A 1:1 port of the card-play parts of `Skat/AI/House.lean`, `Skat/AI/Pimc.lean`
//! and `Skat/Knowledge.lean` (`PlayView`, `Sampler`, `worldWeight`, `handStrength`,
//! `bidCapacity`) from <https://github.com/chrisflav/skat> (Lean 4), Copyright (c) 2019,
//! BSD-3-Clause; the licence text is in `crates/skat-core/LICENSE-chrisflav-skat`.
//! Differences: our [`Rng`] instead of theirs (same seed ⇒ same play here, but not the
//! same worlds as the Lean original); worlds are solved in one thread unless
//! [`PimcConfig::tasks`] > 1 (the result does not depend on it); the learned location
//! models of the original are not ported. Bidding is out of our scope: the inference's
//! auction term uses the play league's auction ([`play_league_auction`]).
//!
//! Per decision: draw `worlds × oversample` worlds uniformly among those consistent with
//! what the player has seen (hand sizes, shown voids, known Skat), resample `worlds` of
//! them by the hand-written likelihood [`world_weight`], solve every candidate card in
//! every world (one card per run of equivalent cards) and play the card with the best
//! average Seeger-Fabian score (with the defenders' 40 points) for the player's side.

use crate::agent::Agent;
use crate::card::{Card, Rank};
use crate::cards::CardSet;
use crate::position::Position;
use crate::rng::Rng;
use crate::rules::{Contract, GameType};
use crate::scoring::matadors as our_matadors;
use crate::solver::{group_order, lean_index, outcome, Outcome, SolverPosition, Table};
use crate::state::Observation;

/// A complete guess of the hidden cards (seats 0-2 and the Skat).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct HouseWorld {
    pub hands: [CardSet; 3],
    pub skat: CardSet,
}

/// The auction of a play-league game: the declarer bid 18, nobody else bid.
pub fn play_league_auction(declarer: Position) -> [u32; 3] {
    let mut a = [0; 3];
    a[declarer.index()] = 18;
    a
}

// ---------------------------------------------------------------- the player's view

/// What one seat knows (`PlayView`), built from our [`Observation`] plus the auction.
pub struct View<'a> {
    pub obs: &'a Observation,
    /// Highest value each seat bid or held (0 if it never did).
    pub auction: [u32; 3],
}

impl View<'_> {
    fn seat(&self) -> usize {
        self.obs.player.index()
    }

    fn declarer(&self) -> usize {
        self.obs.declarer.index()
    }

    fn gt(&self) -> GameType {
        self.obs.contract.game_type
    }

    /// Cards played so far by each seat (including the current trick).
    pub fn played_by(&self) -> [CardSet; 3] {
        let mut res = [CardSet::EMPTY; 3];
        for &(p, c) in &self.obs.plays {
            res[p.index()].insert(c);
        }
        res
    }

    /// Cards each seat cannot hold, because it did not follow suit.
    pub fn shown_out(&self) -> [CardSet; 3] {
        let gt = self.gt();
        let mut res = [CardSet::EMPTY; 3];
        let tricks = self
            .obs
            .completed_tricks
            .iter()
            .map(|t| {
                (0..3)
                    .map(|i| (t.player_of(i), t.cards[i]))
                    .collect::<Vec<_>>()
            })
            .chain(std::iter::once(self.obs.current_trick.clone()));
        for t in tricks {
            let Some(&(_, lead)) = t.first() else {
                continue;
            };
            let follow = gt.follow_set(lead);
            for &(p, c) in &t[1..] {
                if !follow.contains(c) {
                    res[p.index()] |= follow;
                }
            }
        }
        res
    }

    /// Card points and tricks the declarer has won so far (without the Skat).
    fn declarer_score(&self) -> (u32, u32, u32) {
        let (mut pts, mut dt, mut ft) = (0, 0, 0);
        for t in &self.obs.completed_tricks {
            if t.winner == self.obs.declarer {
                pts += t.points();
                dt += 1;
            } else {
                ft += 1;
            }
        }
        (pts, dt, ft)
    }

    fn leader(&self) -> usize {
        match self.obs.current_trick.first() {
            Some(&(p, _)) => p.index(),
            None => self.obs.to_move.expect("game over").index(),
        }
    }
}

// ---------------------------------------------------------------- sampling worlds

/// A place hidden cards can be in.
#[derive(Clone, Debug)]
struct Place {
    /// Seat 0-2, or 3 for the Skat.
    target: usize,
    capacity: usize,
    forbidden: CardSet,
}

/// One way of splitting every card group among the places, with its weight.
#[derive(Clone, Debug)]
struct Split {
    weight: f64,
    /// For every group, how many cards go to each place.
    counts: Vec<Vec<usize>>,
}

/// Draws card distributions consistent with a player's knowledge, exactly uniformly:
/// cards are grouped by the set of places that may hold them, all ways of splitting the
/// group sizes among the places are enumerated with their multinomial weights, and a split
/// is drawn before shuffling within each group.
pub struct Sampler {
    places: Vec<Place>,
    base: HouseWorld,
    /// Hidden cards grouped by the set of places (bit mask) that may hold them.
    groups: Vec<(usize, Vec<Card>)>,
    splits: Vec<Split>,
    total_weight: f64,
}

fn binomial(n: usize, k: usize) -> f64 {
    let mut r = 1.0;
    for i in 0..k {
        r = r * (n - i) as f64 / (i + 1) as f64;
    }
    r
}

/// All splits of the groups `gs[i..]` given the remaining place capacities.
fn enumerate(
    places: usize,
    gs: &[(usize, usize)],
    i: usize,
    caps: &[usize],
) -> Vec<(f64, Vec<Vec<usize>>)> {
    if i >= gs.len() {
        return if caps.iter().all(|&c| c == 0) {
            vec![(1.0, Vec::new())]
        } else {
            Vec::new()
        };
    }
    let (mask, n) = gs[i];
    let mut out = Vec::new();
    // distribute n cards among the places in mask
    #[allow(clippy::too_many_arguments)]
    fn go(
        places: usize,
        gs: &[(usize, usize)],
        i: usize,
        mask: usize,
        p: usize,
        left: usize,
        caps: &mut Vec<usize>,
        row: &mut Vec<usize>,
        w: f64,
        out: &mut Vec<(f64, Vec<Vec<usize>>)>,
    ) {
        let rest = |caps: &Vec<usize>, row: &Vec<usize>, out: &mut Vec<(f64, Vec<Vec<usize>>)>| {
            for (w2, rows) in enumerate(places, gs, i + 1, caps) {
                let mut all = vec![row.clone()];
                all.extend(rows);
                out.push((w * w2, all));
            }
        };
        if p + 1 >= places {
            // the last place takes the rest
            if left == 0 {
                rest(caps, row, out);
            } else if (mask >> p) & 1 == 1 && left <= caps[p] {
                caps[p] -= left;
                row[p] = left;
                rest(caps, row, out);
                row[p] = 0;
                caps[p] += left;
            }
        } else if (mask >> p) & 1 == 0 {
            go(places, gs, i, mask, p + 1, left, caps, row, w, out);
        } else {
            for k in 0..=left.min(caps[p]) {
                caps[p] -= k;
                row[p] = k;
                go(
                    places,
                    gs,
                    i,
                    mask,
                    p + 1,
                    left - k,
                    caps,
                    row,
                    w * binomial(left, k),
                    out,
                );
                row[p] = 0;
                caps[p] += k;
            }
        }
    }
    let mut caps = caps.to_vec();
    let mut row = vec![0; places];
    go(
        places, gs, i, mask, 0, n, &mut caps, &mut row, 1.0, &mut out,
    );
    out
}

/// A float in [0, 1) from 53 random bits (`Rng.unit`).
fn unit(g: &mut Rng) -> f64 {
    (g.next_u64() >> 11) as f64 / 9007199254740992.0
}

impl Sampler {
    fn create(places: Vec<Place>, base: HouseWorld, hidden: CardSet) -> Sampler {
        let np = places.len();
        let mut by_mask: Vec<Vec<Card>> = vec![Vec::new(); 1 << np];
        // the original's card order, so that group contents match it
        let mut cards = hidden.to_vec();
        cards.sort_by_key(|&c| lean_index(c));
        for c in cards {
            let mut mask = 0;
            for (p, place) in places.iter().enumerate() {
                if !place.forbidden.contains(c) {
                    mask |= 1 << p;
                }
            }
            // inconsistent knowledge should not happen; fall back to "anywhere"
            if mask == 0 {
                mask = (1 << np) - 1;
            }
            by_mask[mask].push(c);
        }
        let groups: Vec<(usize, Vec<Card>)> = by_mask
            .into_iter()
            .enumerate()
            .filter(|(_, cs)| !cs.is_empty())
            .collect();
        let caps: Vec<usize> = places.iter().map(|p| p.capacity).collect();
        let sizes: Vec<(usize, usize)> = groups.iter().map(|(m, cs)| (*m, cs.len())).collect();
        let splits: Vec<Split> = enumerate(np, &sizes, 0, &caps)
            .into_iter()
            .map(|(weight, counts)| Split { weight, counts })
            .collect();
        let total_weight = splits.iter().map(|s| s.weight).sum();
        Sampler {
            places,
            base,
            groups,
            splits,
            total_weight,
        }
    }

    /// Is there any world consistent with the knowledge?
    pub fn consistent(&self) -> bool {
        !self.splits.is_empty()
    }

    /// Draw a uniformly random consistent world.
    pub fn sample(&self, g: &mut Rng) -> HouseWorld {
        // pick a split proportional to its weight
        let mut target = unit(g) * self.total_weight;
        let mut chosen = &self.splits[0];
        for sp in &self.splits {
            chosen = sp;
            if target < sp.weight {
                break;
            }
            target -= sp.weight;
        }
        let mut world = self.base.clone();
        for (gi, (_, cards)) in self.groups.iter().enumerate() {
            let mut deck = cards.clone();
            g.shuffle(&mut deck);
            let mut pos = 0;
            for (p, place) in self.places.iter().enumerate() {
                let k = chosen.counts[gi][p];
                let set: CardSet = deck[pos..pos + k].iter().copied().collect();
                pos += k;
                if place.target == 3 {
                    world.skat |= set;
                } else {
                    world.hands[place.target] |= set;
                }
            }
        }
        world
    }

    /// The sampler for a player's view of the card play.
    pub fn of_view(v: &View) -> Sampler {
        let played_by = v.played_by();
        let shown_out = v.shown_out();
        let played = played_by[0] | played_by[1] | played_by[2];
        let mut base = HouseWorld {
            hands: [CardSet::EMPTY; 3],
            skat: CardSet::EMPTY,
        };
        base.hands[v.seat()] = v.obs.hand;
        let mut known = v.obs.hand | played;
        if let Some(skat) = v.obs.skat {
            base.skat = skat;
            known |= skat;
        }
        let mut places = Vec::new();
        for k in 1..3 {
            let s = (v.seat() + k) % 3;
            if base.hands[s].is_empty() {
                places.push(Place {
                    target: s,
                    capacity: 10 - played_by[s].len() as usize,
                    forbidden: shown_out[s],
                });
            }
        }
        if v.obs.skat.is_none() {
            places.push(Place {
                target: 3,
                capacity: 2,
                forbidden: CardSet::EMPTY,
            });
        }
        Sampler::create(places, base, CardSet::ALL - known)
    }
}

// ---------------------------------------------------------------- inference

/// Trumps, Jacks and Aces of a ten or twelve card hand for a game type (`handStrength`).
pub fn hand_strength(gt: GameType, cards: CardSet) -> f64 {
    let jacks = (cards & CardSet::JACKS).len() as f64;
    let aces = (cards & CardSet::of_rank(Rank::Ace)).len() as f64;
    let tens = (cards & CardSet::of_rank(Rank::Ten)).len() as f64;
    match gt {
        GameType::Suit(_) => (cards & gt.trumps()).len() as f64 + 0.5 * jacks + 0.5 * aces,
        GameType::Grand => 1.5 * jacks + aces + 0.5 * tens,
        GameType::Null => {
            // many low cards: count cards a player can get rid of safely
            let low = cards
                & (CardSet::of_rank(Rank::Seven)
                    | CardSet::of_rank(Rank::Eight)
                    | CardSet::of_rank(Rank::Nine));
            low.len() as f64 - 0.5 * aces
        }
    }
}

fn logistic(x: f64) -> f64 {
    1.0 / (1.0 + (-x).exp())
}

/// Matadors ("with" or "without") of a hand; 0 for Null.
fn matadors(gt: GameType, cards: CardSet) -> u32 {
    our_matadors(cards, gt).map_or(0, |m| m.count)
}

/// Value of a plain (not Hand) game of type `gt` with these cards (`biddableValue`).
fn biddable_value(gt: GameType, cards: CardSet) -> u32 {
    let c = Contract::new(gt, false);
    match gt {
        GameType::Null => c.base_value(),
        _ => c.base_value() * (matadors(gt, cards) + 1),
    }
}

/// Rough upper estimate of what a ten card hand can bid (`bidCapacity`).
pub fn bid_capacity(hand: CardSet) -> u32 {
    let mut best = 0;
    for gt in GameType::ALL {
        let st = hand_strength(gt, hand);
        let playable = if gt.is_null() { st >= 7.0 } else { st >= 6.0 };
        if playable {
            best = best.max(biddable_value(gt, hand));
        }
    }
    best
}

/// Likelihood of a world given what the observer has seen (`worldWeight`).
pub fn world_weight(v: &View, w: &HouseWorld) -> f64 {
    let played_by = v.played_by();
    let original = |s: usize| w.hands[s] | played_by[s];
    let gt = v.gt();
    let mut weight = 1.0;
    // the declarer's game choice
    if v.seat() != v.declarer() {
        let twelve = original(v.declarer()) | w.skat;
        let st = hand_strength(gt, twelve);
        let center = match gt {
            GameType::Suit(_) => 7.0,
            GameType::Grand => 6.0,
            GameType::Null => 6.0,
        };
        weight *= logistic(1.5 * (st - center));
        // the declarer rarely puts trumps or jacks away
        if !v.obs.contract.hand {
            weight *= 0.3f64.powi((w.skat & gt.trumps()).len() as i32);
        }
    }
    // the other seats' auction behaviour
    for s in 0..3 {
        if s == v.seat() || s == v.declarer() {
            continue;
        }
        let said = v.auction[s];
        let cap = bid_capacity(original(s));
        if said > cap {
            weight *= (-((said - cap) as f64) / 12.0).exp();
        } else if said == 0 && cap >= 30 {
            weight *= 0.5;
        }
    }
    weight
}

// ---------------------------------------------------------------- PIMC

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct PimcConfig {
    /// Worlds evaluated per decision.
    pub worlds: usize,
    /// With inference, draw this many candidates per evaluated world and resample by weight.
    pub oversample: usize,
    pub inference: bool,
    /// Threads per decision (the original's parallel tasks; does not change the result).
    pub tasks: usize,
}

/// The house agent's configuration (the original runs 4 tasks; here 1 by default).
pub const HOUSE_PIMC: PimcConfig = PimcConfig {
    worlds: 8,
    oversample: 4,
    inference: true,
    tasks: 1,
};

/// Seeger-Fabian score of a game outcome for the declarer. A loss also counts the 40
/// points one defender gains, which the declarer's opponents get relative to him.
pub fn outcome_score(c: Contract, mats: u32, o: Outcome) -> f64 {
    let base = c.base_value();
    match c.game_type {
        GameType::Null => {
            let v = base as f64;
            if matches!(o, Outcome::Won | Outcome::WonSchneider) {
                v + 50.0
            } else {
                -(2.0 * v + 90.0)
            }
        }
        _ => {
            let declared_level = 1 + c.hand as u32; // no announcements, no Ouvert
            let v = (base * (mats + declared_level)) as f64;
            let b = base as f64;
            match o {
                Outcome::Won => v + 50.0,
                Outcome::WonSchneider => v + b + 50.0,
                Outcome::Lost => -(2.0 * v + 90.0),
                Outcome::LostSchneider => -(2.0 * (v + b) + 90.0),
            }
        }
    }
}

/// One card of every run of cards that are equivalent for all hidden distributions.
fn representatives(gt: GameType, legal: CardSet, relevant: CardSet) -> Vec<Card> {
    let is_null = gt.is_null();
    let mut reps = Vec::new();
    for group in group_order(gt) {
        if group.iter().all(|&c| !legal.contains(c)) {
            continue;
        }
        let (mut prev_mine, mut prev_pts) = (false, 0);
        for card in group {
            if relevant.contains(card) {
                if legal.contains(card) {
                    if !(prev_mine && (is_null || card.points() == prev_pts)) {
                        reps.push(card);
                    }
                    prev_mine = true;
                    prev_pts = card.points();
                } else {
                    prev_mine = false;
                }
            }
        }
    }
    reps
}

/// The solver position of a world.
fn position_of(v: &View, w: &HouseWorld) -> SolverPosition {
    let (pts, dt, ft) = v.declarer_score();
    let skat_pts = if v.gt().is_null() { 0 } else { w.skat.points() };
    SolverPosition {
        hands: w.hands,
        leader: v.leader(),
        table: v.obs.current_trick.iter().map(|&(_, c)| c).collect(),
        declarer: v.declarer(),
        contract: v.obs.contract,
        declarer_points: pts + skat_pts,
        declarer_tricks: dt,
        defender_tricks: ft,
    }
}

/// Score of each move in each world, from the declarer's point of view; one table reused
/// across the worlds.
fn eval_worlds(v: &View, moves: &[Card], worlds: &[HouseWorld]) -> Vec<Vec<f64>> {
    let cards = v.obs.hand.len() as usize * 3 + v.obs.current_trick.len();
    let mut tt = Table::new(cards);
    let played_by = v.played_by();
    let d = v.declarer();
    worlds
        .iter()
        .map(|w| {
            tt.reuse();
            let pos = position_of(v, w);
            let mats = matadors(v.gt(), w.hands[d] | played_by[d] | w.skat);
            moves
                .iter()
                .map(|&m| outcome_score(v.obs.contract, mats, outcome(&pos.play(m), &mut tt)))
                .collect()
        })
        .collect()
}

/// Draw worlds for a decision, resampled by inference weight if enabled.
pub fn draw_worlds(cfg: &PimcConfig, v: &View, g: &mut Rng) -> Vec<HouseWorld> {
    let sampler = Sampler::of_view(v);
    if !sampler.consistent() {
        return Vec::new();
    }
    let n = if cfg.inference {
        cfg.worlds * cfg.oversample
    } else {
        cfg.worlds
    };
    let cands: Vec<HouseWorld> = (0..n).map(|_| sampler.sample(g)).collect();
    if !cfg.inference {
        return cands;
    }
    // systematic resampling by weight
    let weights: Vec<f64> = cands.iter().map(|w| world_weight(v, w)).collect();
    let total: f64 = weights.iter().sum();
    if total <= 0.0 {
        return cands.into_iter().take(cfg.worlds).collect();
    }
    let step = total / cfg.worlds as f64;
    let mut target = unit(g) * step;
    let mut acc = 0.0;
    let mut out = Vec::new();
    for (i, w) in weights.iter().enumerate() {
        acc += w;
        while out.len() < cfg.worlds && target < acc {
            out.push(cands[i].clone());
            target += step;
        }
    }
    out
}

/// Choose a card by PIMC. Also returns the average score of each evaluated card for the
/// player's side.
pub fn pimc_choose(cfg: &PimcConfig, v: &View, g: &mut Rng) -> (Card, Vec<(Card, f64)>) {
    let legal = v.obs.legal_moves;
    let lowest = || {
        legal
            .iter()
            .min_by_key(|&c| lean_index(c))
            .expect("no legal card")
    };
    if legal.len() == 1 {
        return (lowest(), Vec::new());
    }
    let done: CardSet = v
        .obs
        .completed_tricks
        .iter()
        .flat_map(|t| t.cards)
        .collect();
    let moves = representatives(v.gt(), legal, CardSet::ALL - done);
    if moves.len() == 1 {
        return (moves[0], Vec::new());
    }
    let worlds = draw_worlds(cfg, v, g);
    if worlds.is_empty() {
        return (lowest(), Vec::new());
    }
    let rows: Vec<Vec<f64>> = if cfg.tasks <= 1 {
        eval_worlds(v, &moves, &worlds)
    } else {
        let chunk = worlds.len().div_ceil(cfg.tasks);
        std::thread::scope(|s| {
            let handles: Vec<_> = worlds
                .chunks(chunk)
                .map(|part| s.spawn(|| eval_worlds(v, &moves, part)))
                .collect();
            handles
                .into_iter()
                .flat_map(|h| h.join().unwrap())
                .collect()
        })
    };
    let sign = if v.seat() == v.declarer() { 1.0 } else { -1.0 };
    let n = rows.len() as f64;
    let avg: Vec<f64> = (0..moves.len())
        .map(|i| sign * rows.iter().map(|r| r[i]).sum::<f64>() / n)
        .collect();
    let mut best = 0;
    for i in 1..moves.len() {
        if avg[i] > avg[best] {
            best = i;
        }
    }
    (moves[best], moves.into_iter().zip(avg).collect())
}

/// The house agent's card play: PIMC with 8 worlds per decision and the hand-written
/// inference, the worlds drawn from the agent's seeded generator.
#[derive(Clone, Debug)]
pub struct HouseAgent {
    rng: Rng,
    pub config: PimcConfig,
    /// The auction the inference assumes; `None` = the play league's ([`play_league_auction`]).
    pub auction: Option<[u32; 3]>,
}

impl HouseAgent {
    pub fn new(seed: u64) -> HouseAgent {
        // the original seeds its play generator with `seed + 1`
        HouseAgent {
            rng: Rng::new(seed.wrapping_add(1)),
            config: HOUSE_PIMC,
            auction: None,
        }
    }

    pub fn with_config(seed: u64, config: PimcConfig) -> HouseAgent {
        HouseAgent {
            config,
            ..HouseAgent::new(seed)
        }
    }

    /// The card for this observation, with the average score of each evaluated card.
    pub fn decide(&mut self, obs: &Observation) -> (Card, Vec<(Card, f64)>) {
        let auction = self
            .auction
            .unwrap_or_else(|| play_league_auction(obs.declarer));
        let view = View { obs, auction };
        // a fresh generator per decision (`Rng.split`)
        let mut g = Rng::new(self.rng.next_u64() ^ 0x6A09E667F3BCC909);
        pimc_choose(&self.config, &view, &mut g)
    }
}

impl Agent for HouseAgent {
    fn name(&self) -> String {
        "house".into()
    }

    fn choose(&mut self, obs: &Observation) -> Card {
        self.decide(obs).0
    }
}
